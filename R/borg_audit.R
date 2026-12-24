# ===========================================================================
# BORG Audit Functions
# ===========================================================================

#' Audit Predictions for Data Leakage
#'
#' Validates that predictions were generated correctly without data leakage.
#' Checks that predictions correspond to test data only and that the
#' prediction process did not use information from the test set.
#'
#' @param predictions Vector of predictions (numeric or factor).
#' @param train_idx Integer vector of training indices.
#' @param test_idx Integer vector of test indices.
#' @param actual Optional vector of actual values for comparison.
#' @param data Optional data frame containing the original data.
#' @param model Optional fitted model object for additional checks.
#'
#' @return A BorgRisk object with audit results.
#'
#' @examples
#' # Create data and split
#' set.seed(42)
#' data <- data.frame(y = rnorm(100), x = rnorm(100))
#' train_idx <- 1:70
#' test_idx <- 71:100
#'
#' # Fit model and predict
#' model <- lm(y ~ x, data = data[train_idx, ])
#' predictions <- predict(model, newdata = data[test_idx, ])
#'
#' # Audit predictions
#' result <- audit_predictions(predictions, train_idx, test_idx)
#'
#' @export
audit_predictions <- function(predictions, train_idx, test_idx,
                               actual = NULL, data = NULL, model = NULL) {

  risks <- list()

  # ===========================================================================
  # Basic validation
  # ===========================================================================

  if (is.null(predictions) || length(predictions) == 0) {
    stop("'predictions' must be a non-empty vector")
  }

  n_pred <- length(predictions)
  n_test <- length(test_idx)

  # Check 1: Prediction count matches test set
  if (n_pred != n_test) {
    risks <- c(risks, list(.new_risk(
      type = "prediction_count_mismatch",
      severity = "hard_violation",
      description = sprintf(
        "Number of predictions (%d) does not match test set size (%d)",
        n_pred, n_test
      ),
      affected_indices = test_idx,
      source_object = "predictions"
    )))
  }

  # ===========================================================================
  # Perfect prediction check (potential target leak)
  # ===========================================================================

  if (!is.null(actual) && length(actual) == n_pred) {
    if (is.numeric(predictions) && is.numeric(actual)) {
      # Check for suspiciously perfect correlation
      if (n_pred >= 3) {
        cor_val <- tryCatch(
          suppressWarnings(cor(predictions, actual, use = "pairwise.complete.obs")),
          error = function(e) NA
        )

        if (!is.na(cor_val) && abs(cor_val) > 0.999) {
          risks <- c(risks, list(.new_risk(
            type = "perfect_prediction",
            severity = "hard_violation",
            description = sprintf(
              "Predictions have near-perfect correlation with actual values (r = %.4f). Likely target leakage.",
              cor_val
            ),
            affected_indices = test_idx,
            source_object = "predictions"
          )))
        }
      }

      # Check for exact matches (suspicious for continuous data)
      exact_matches <- sum(abs(predictions - actual) < 1e-10, na.rm = TRUE)
      if (exact_matches == n_pred && n_pred > 5) {
        risks <- c(risks, list(.new_risk(
          type = "exact_predictions",
          severity = "hard_violation",
          description = sprintf(
            "All %d predictions exactly match actual values. Almost certainly target leakage.",
            n_pred
          ),
          affected_indices = test_idx,
          source_object = "predictions"
        )))
      }
    } else if (is.factor(predictions) || is.factor(actual) ||
               is.character(predictions) || is.character(actual)) {
      # Classification: check for perfect accuracy
      pred_char <- as.character(predictions)
      actual_char <- as.character(actual)

      accuracy <- mean(pred_char == actual_char, na.rm = TRUE)
      if (isTRUE(accuracy > 0.99) && n_pred > 20) {
        risks <- c(risks, list(.new_risk(
          type = "suspiciously_high_accuracy",
          severity = "soft_inflation",
          description = sprintf(
            "Classification accuracy is %.1f%% on %d test samples. Verify no target leakage.",
            100 * accuracy, n_pred
          ),
          affected_indices = test_idx,
          source_object = "predictions"
        )))
      }
    }
  }

  # ===========================================================================
  # Model-based checks
  # ===========================================================================

  if (!is.null(model)) {
    # Check if model was trained on correct data
    model_risks <- borg_inspect(model, train_idx, test_idx, data = data)

    if (model_risks@n_hard > 0) {
      risks <- c(risks, list(.new_risk(
        type = "model_leakage",
        severity = "hard_violation",
        description = sprintf(
          "Model used for predictions has %d hard violations",
          model_risks@n_hard
        ),
        affected_indices = test_idx,
        source_object = class(model)[1]
      )))
    }
  }

  # ===========================================================================
  # Data-based checks
  # ===========================================================================

  if (!is.null(data)) {
    # Check that we're not predicting on training data
    # This would indicate predictions were made on wrong subset
    n_total <- nrow(data)

    # If predictions match training size instead of test size
    if (n_pred == length(train_idx) && n_pred != n_test) {
      risks <- c(risks, list(.new_risk(
        type = "wrong_prediction_set",
        severity = "hard_violation",
        description = sprintf(
          "Prediction count (%d) matches training set size, not test set. Predictions may be on wrong data.",
          n_pred
        ),
        affected_indices = train_idx,
        source_object = "predictions"
      )))
    }

    # If predictions match full data size
    if (n_pred == n_total && n_pred != n_test) {
      risks <- c(risks, list(.new_risk(
        type = "full_data_prediction",
        severity = "hard_violation",
        description = sprintf(
          "Prediction count (%d) matches full dataset size. Predictions include training data.",
          n_pred
        ),
        affected_indices = train_idx,
        source_object = "predictions"
      )))
    }
  }

  # ===========================================================================
  # Build result
  # ===========================================================================

  .make_borg_risk(risks, train_idx, test_idx, call = match.call())
}


#' Generate CV Leakage Report
#'
#' Generates a detailed report of cross-validation leakage issues.
#'
#' @param cv_object A cross-validation object: a \code{borg_cv} object, an
#'   rsample \code{rset} (e.g. from \code{vfold_cv()}), or a caret
#'   \code{trainControl} with \code{index} set. Other classes give a warning
#'   and an empty report.
#' @param train_idx Integer vector of training indices.
#' @param test_idx Integer vector of test indices.
#'
#' @return A list with detailed CV leakage information.
#'
#' @examples
#' # Using caret trainControl
#' if (requireNamespace("caret", quietly = TRUE)) {
#'   folds <- list(Fold1 = 1:10, Fold2 = 11:20, Fold3 = 21:25)
#'   ctrl <- caret::trainControl(method = "cv", index = folds)
#'   report <- cv_leakage_report(ctrl, train_idx = 1:25, test_idx = 26:32)
#'   print(report)
#' }
#'
#' @export
cv_leakage_report <- function(cv_object, train_idx, test_idx) {

  report <- list(
    summary = list(
      n_train = length(train_idx),
      n_test = length(test_idx),
      overlap = intersect(train_idx, test_idx)
    ),
    folds = list(),
    issues = list()
  )

  folds <- .cv_report_folds(cv_object)
  ids <- make.unique(vapply(folds, function(f) f$id, character(1)))

  for (i in seq_along(folds)) {
    fold_id <- ids[i]
    analysis_idx <- folds[[i]]$analysis
    leaked_test <- intersect(analysis_idx, test_idx)
    non_train <- setdiff(analysis_idx, train_idx)

    report$folds[[fold_id]] <- list(
      fold_id = fold_id,
      n_analysis = length(analysis_idx),
      n_assessment = folds[[i]]$n_assessment,
      leaked_test_indices = leaked_test,
      n_leaked_test = length(leaked_test),
      non_train_indices = non_train,
      n_non_train = length(non_train)
    )

    if (length(leaked_test) > 0) {
      report$issues <- c(report$issues, list(list(
        fold = fold_id,
        type = "test_in_analysis",
        severity = "hard_violation",
        description = sprintf("%s: %d test indices in analysis set", fold_id, length(leaked_test)),
        indices = leaked_test
      )))
    }

    if (length(non_train) > 0) {
      report$issues <- c(report$issues, list(list(
        fold = fold_id,
        type = "non_train_in_analysis",
        severity = "hard_violation",
        description = sprintf("%s: %d non-training indices in analysis set", fold_id, length(non_train)),
        indices = non_train
      )))
    }
  }

  # Summary statistics
  report$summary$n_folds <- length(report$folds)
  report$summary$n_issues <- length(report$issues)
  report$summary$has_leakage <- report$summary$n_issues > 0

  class(report) <- c("borg_cv_report", "list")
  report
}


#' Folds of a CV object in the form cv_leakage_report() checks
#'
#' @return List with one element per fold: \code{id}, \code{analysis} (row
#'   indices the model is fitted on) and \code{n_assessment}.
#' @noRd
.cv_report_folds <- function(cv_object) {
  if (inherits(cv_object, "borg_cv")) {
    return(lapply(seq_along(cv_object$folds), function(i) {
      fold <- cv_object$folds[[i]]
      list(id = paste0("Fold", i), analysis = fold$train,
           n_assessment = length(fold$test))
    }))
  }

  if (inherits(cv_object, "rset") && "splits" %in% names(cv_object)) {
    # Repeated CV has the repeat in `id` and the fold in `id2`
    id_cols <- grep("^id[0-9]*$", names(cv_object), value = TRUE)
    ids <- if (length(id_cols) > 0) {
      do.call(paste, unclass(cv_object)[id_cols])
    } else {
      paste0("Fold", seq_along(cv_object$splits))
    }
    return(lapply(seq_along(cv_object$splits), function(i) {
      split <- cv_object$splits[[i]]
      # rsample stores out_id = NA when the assessment set is the complement
      n_assessment <- if (is.null(split$out_id) || anyNA(split$out_id)) {
        nrow(split$data) - length(unique(split$in_id))
      } else {
        length(split$out_id)
      }
      list(id = ids[i], analysis = split$in_id, n_assessment = n_assessment)
    }))
  }

  if (.is_trainControl(cv_object)) {
    index <- cv_object$index
    return(lapply(seq_along(index), function(i) {
      list(id = names(index)[i] %||% paste0("Fold", i), analysis = index[[i]],
           n_assessment = if (is.null(cv_object$indexOut)) {
             NA_integer_
           } else {
             length(cv_object$indexOut[[i]])
           })
    }))
  }

  warning(sprintf("cv_leakage_report() cannot read folds from class '%s'",
                  class(cv_object)[1]))
  list()
}


#' Audit Feature Importance Calculations
#'
#' Detects when feature importance (SHAP, permutation importance, etc.) is
#' computed using test data, which can lead to biased feature selection and
#' data leakage.
#'
#' @param importance A vector, matrix, or data frame of importance values.
#' @param data The data used to compute importance.
#' @param train_idx Integer vector of training indices.
#' @param test_idx Integer vector of test indices.
#' @param method Character indicating the importance method. One of
#'   "shap", "permutation", "gain", "impurity", or "auto" (default).
#' @param model Optional fitted model object for additional validation.
#'
#' @return A BorgRisk object with audit results.
#'
#' @details
#' Feature importance computed on test data is a form of data leakage because:
#' \itemize{
#'   \item SHAP values computed on test data reveal test set structure
#'   \item Permutation importance on test data uses test labels
#'   \item Feature selection based on test importance leads to overfit models
#' }
#'
#' This function checks if the data used for importance calculation includes
#' test indices and flags potential violations.
#'
#' @examples
#' set.seed(42)
#' data <- data.frame(y = rnorm(100), x1 = rnorm(100), x2 = rnorm(100))
#' train_idx <- 1:70
#' test_idx <- 71:100
#'
#' # Simulate importance values
#' importance <- c(x1 = 0.6, x2 = 0.4)
#'
#' # Good: importance computed on training data
#' result <- audit_importance(importance, data[train_idx, ], train_idx, test_idx)
#'
#' # Bad: importance computed on full data (includes test)
#' result_bad <- audit_importance(importance, data, train_idx, test_idx)
#'
#' @export
audit_importance <- function(importance, data, train_idx, test_idx,
                              method = "auto", model = NULL) {

  risks <- list()

  # ===========================================================================
  # Input validation
  # ===========================================================================

  if (is.null(importance)) {
    stop("'importance' must be provided")
  }

  if (is.null(data)) {
    stop("'data' must be provided to check for test data usage")
  }

  n_data <- if (is.data.frame(data) || is.matrix(data)) nrow(data) else length(data)
  n_train <- length(train_idx)
  n_test <- length(test_idx)
  n_total <- max(c(train_idx, test_idx))

  # ===========================================================================
  # Check 1: Data size indicates test data was used
  # ===========================================================================

  # If data size matches full dataset (train + test), likely includes test
  if (n_data == n_total || n_data == (n_train + n_test)) {
    risks <- c(risks, list(.new_risk(
      type = "importance_on_full_data",
      severity = "hard_violation",
      description = sprintf(
        "Feature importance computed on %d observations (full dataset). Should use only training data (%d observations).",
        n_data, n_train
      ),
      affected_indices = test_idx,
      source_object = "importance"
    )))
  }

  # If data size is larger than train but not full, something is off
  if (n_data > n_train && n_data < n_total) {
    risks <- c(risks, list(.new_risk(
      type = "importance_data_size_mismatch",
      severity = "soft_inflation",
      description = sprintf(
        "Feature importance data has %d observations. Expected %d (train) or %d (full). Verify correct data was used.",
        n_data, n_train, n_total
      ),
      affected_indices = integer(0),
      source_object = "importance"
    )))
  }

  # With equally large training and test sets the size does not tell which one
  # was used; the row names do when they were kept.
  on_test_data <- n_data == n_test &&
    (n_test != n_train || .rows_are(data, test_idx))

  # ===========================================================================
  # Check 2: Method-specific checks
  # ===========================================================================

  method <- tolower(method)

  if (method %in% c("shap", "auto")) {
    # SHAP values should be computed on training data only for model explanation
    # If computing on test data, it's using test information for feature selection
    if (on_test_data) {
      risks <- c(risks, list(.new_risk(
        type = "shap_on_test_data",
        severity = "hard_violation",
        description = sprintf(
          "SHAP values computed on %d observations (matches test set size). SHAP should be computed on training data for feature selection.",
          n_data
        ),
        affected_indices = test_idx,
        source_object = "importance"
      )))
    }
  }

  if (method %in% c("permutation", "auto")) {
    # Permutation importance requires labels - using test labels is leakage
    if (on_test_data) {
      risks <- c(risks, list(.new_risk(
        type = "permutation_on_test_data",
        severity = "hard_violation",
        description = "Permutation importance computed on test data uses test labels, causing information leakage.",
        affected_indices = test_idx,
        source_object = "importance"
      )))
    }
  }

  # ===========================================================================
  # Check 3: Model-based checks
  # ===========================================================================

  if (!is.null(model)) {
    # Validate model was trained correctly
    model_risk <- borg_inspect(model, train_idx, test_idx)
    if (model_risk@n_hard > 0) {
      risks <- c(risks, list(.new_risk(
        type = "importance_from_leaked_model",
        severity = "hard_violation",
        description = sprintf(
          "Model used for feature importance has %d hard violations. Importance values are unreliable.",
          model_risk@n_hard
        ),
        affected_indices = test_idx,
        source_object = class(model)[1]
      )))
    }
  }

  # ===========================================================================
  # Check 4: Importance value sanity checks
  # ===========================================================================

  # Extract numeric importance values
  imp_vals <- if (is.data.frame(importance)) {
    unlist(importance[sapply(importance, is.numeric)])
  } else if (is.matrix(importance)) {
    as.numeric(importance)
  } else {
    as.numeric(importance)
  }

  imp_vals <- imp_vals[!is.na(imp_vals)]

  if (length(imp_vals) > 0) {
    # Check for suspiciously uniform importance (might indicate random/meaningless)
    if (length(imp_vals) > 2) {
      imp_mean <- abs(mean(imp_vals))

      # Coefficient of variation: spread relative to the typical importance
      if (imp_mean > 0 && sd(imp_vals) / imp_mean < 0.05) {
        risks <- c(risks, list(.new_risk(
          type = "uniform_importance",
          severity = "soft_inflation",
          description = "Feature importance values are nearly uniform. May indicate incorrect calculation or uninformative features.",
          affected_indices = integer(0),
          source_object = "importance"
        )))
      }
    }

    # Check for negative importance (valid for some methods, suspicious for others)
    if (any(imp_vals < 0) && method %in% c("gain", "impurity")) {
      risks <- c(risks, list(.new_risk(
        type = "negative_importance",
        severity = "soft_inflation",
        description = "Negative importance values detected for gain/impurity method. This is unusual.",
        affected_indices = integer(0),
        source_object = "importance"
      )))
    }
  }

  # ===========================================================================
  # Build result
  # ===========================================================================

  .make_borg_risk(risks, train_idx, test_idx, call = match.call())
}


#' Do the row names of a data subset name exactly these row positions?
#' @noRd
.rows_are <- function(data, idx) {
  names <- if (length(dim(data)) == 2) rownames(data) else names(data)
  !is.null(names) && setequal(names, as.character(idx))
}


#' Print CV Leakage Report
#' @param x A borg_cv_report object.
#' @param ... Additional arguments (ignored).
#' @return The \code{borg_cv_report} object \code{x}, returned invisibly.
#'   Called for the side effect of printing a human-readable leakage summary
#'   to the console.
#' @export
print.borg_cv_report <- function(x, ...) {
  cat("BORG CV Leakage Report\n")
  cat("======================\n\n")

  cat(sprintf("Training set: %d indices\n", x$summary$n_train))
  cat(sprintf("Test set: %d indices\n", x$summary$n_test))

  if (length(x$summary$overlap) > 0) {
    cat(sprintf("Index overlap: %d (train/test share indices!)\n",
                length(x$summary$overlap)))
  }

  cat(sprintf("CV folds analyzed: %d\n", x$summary$n_folds))
  cat("\n")

  if (x$summary$n_folds == 0) {
    cat("No fold indices found in the object; nothing was checked.\n")
  } else if (x$summary$has_leakage) {
    cat("--- ISSUES DETECTED ---\n\n")
    for (issue in x$issues) {
      cat(sprintf("[%s] %s\n", issue$severity, issue$description))
      if (length(issue$indices) <= 10) {
        cat(sprintf("  Affected indices: %s\n", paste(issue$indices, collapse = ", ")))
      } else {
        cat(sprintf("  Affected indices: %s, ... (%d more)\n",
                    paste(head(issue$indices, 5), collapse = ", "),
                    length(issue$indices) - 5))
      }
      cat("\n")
    }
  } else {
    cat("No CV leakage detected.\n")
  }

  invisible(x)
}
