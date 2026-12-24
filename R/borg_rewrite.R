#' Assimilate Leaky Evaluation Pipelines
#'
#' `borg_assimilate()` attempts to automatically fix detected evaluation risks
#' by restructuring the pipeline to eliminate information leakage.
#'
#' @param workflow A list containing the evaluation workflow (same structure
#'   as \code{\link{borg_validate}}).
#' @param risks Optional \code{\link{BorgRisk}} object from a previous
#'   inspection. If NULL, `borg_validate()` is called first.
#' @param fix Character vector specifying which risk types to attempt to fix.
#'   Default: \code{"all"} attempts all rewritable violations.
#'   Other options: \code{"preprocessing"} (centering, scaling, imputation,
#'   PCA), \code{"feature_engineering"} (encodings), \code{"thresholds"}, or
#'   the \code{type} of a risk, e.g. \code{"preprocessing_leak"}.
#'
#' @return A list containing:
#'   \describe{
#'     \item{workflow}{The rewritten workflow (modified in place where possible)}
#'     \item{fixed}{Character vector of risk types that were successfully fixed}
#'     \item{unfixable}{Character vector of risk types that could not be fixed:
#'       failed rewrites and hard violations for which there is no rewrite}
#'     \item{report}{\code{BorgRisk} object from post-rewrite validation}
#'   }
#'
#' @details
#' `borg_assimilate()` can automatically fix certain types of leakage:
#'
#' \describe{
#'   \item{Preprocessing on full data}{Refits preprocessing objects using
#'     only training indices}
#'   \item{Feature engineering leaks}{Refits encodings held in a recipe or a
#'     caret \code{preProcess} object using train-only data}
#'   \item{Threshold optimization}{Moves threshold selection to training/validation
#'     data}
#' }
#'
#' Some violations cannot be automatically fixed:
#' \itemize{
#'   \item Train-test index overlap (requires new split)
#'   \item Target leakage in original features (requires domain intervention)
#'   \item Temporal look-ahead in features (requires feature re-engineering)
#'   \item Derived features already stored as columns of \code{data} (the
#'     computation behind them is not known)
#' }
#'
#' @seealso
#' \code{\link{borg_validate}} for validation without assimilation,
#' \code{\link{borg}} for proactive enforcement.
#'
#' @examples
#' \donttest{
#' # Attempt to fix a leaky workflow
#' workflow <- list(
#'   data = data.frame(x = rnorm(100), y = rnorm(100)),
#'   train_idx = 1:70,
#'   test_idx = 71:100
#' )
#' result <- borg_assimilate(workflow)
#'
#' if (length(result$unfixable) > 0) {
#'   message("Some risks require manual intervention:")
#'   print(result$unfixable)
#' }
#' }
#'
#' @export
borg_assimilate <- function(
 workflow,
 risks = NULL,
 fix = "all"
) {

 # ===========================================================================
 # Input validation
 # ===========================================================================

 if (!is.list(workflow)) {
   stop("'workflow' must be a list")
 }

 # Validate if no risks provided
 if (is.null(risks)) {
   risks <- borg_validate(workflow, strict = FALSE)
 }

 if (!inherits(risks, "BorgRisk")) {
   stop("'risks' must be a BorgRisk object")
 }

 # ===========================================================================
 # Categorize risks by fixability
 # ===========================================================================

 rewriters <- .risk_rewriters()
 selected <- .risk_types_to_fix(fix, names(rewriters))

 fixed <- character(0)
 unfixable <- character(0)

 # ===========================================================================
 # Attempt fixes
 # ===========================================================================

 workflow_modified <- workflow

 for (risk in risks@risks) {
   risk_type <- risk$type
   rewrite <- rewriters[[risk_type]]

   if (is.null(rewrite)) {
     if (identical(risk$severity, "hard_violation")) {
       unfixable <- c(unfixable, risk_type)
     }
     next
   }
   if (!risk_type %in% selected) next

   fix_result <- rewrite(workflow_modified, risk)
   workflow_modified <- fix_result$workflow
   if (fix_result$success) {
     fixed <- c(fixed, risk_type)
   } else {
     unfixable <- c(unfixable, risk_type)
   }
 }

 # ===========================================================================
 # Re-validate after rewriting
 # ===========================================================================

 post_risks <- borg_validate(workflow_modified, strict = FALSE)

 list(
   workflow = workflow_modified,
   fixed = unique(fixed),
   unfixable = unique(unfixable),
   report = post_risks
 )
}


# ===========================================================================
# Type-specific rewriters
# ===========================================================================

#' Rewriter of each fixable risk type
#'
#' Each takes \code{(workflow, risk)} and returns a list with the
#' \code{workflow} and \code{success}.
#' @noRd
.risk_rewriters <- function() {
  list(
    preprocessing_leak = .rewrite_preprocessing,
    normalization_leak = .rewrite_preprocessing,
    imputation_leak = .rewrite_preprocessing,
    pca_leak = .rewrite_preprocessing,
    encoding_leak = .rewrite_preprocessing,
    threshold_leak = .rewrite_threshold
  )
}

#' Risk types selected by the \code{fix} argument of borg_assimilate()
#' @noRd
.risk_types_to_fix <- function(fix, rewritable) {
  if ("all" %in% fix) return(rewritable)

  categories <- list(
    preprocessing = c("preprocessing_leak", "normalization_leak",
                      "imputation_leak", "pca_leak"),
    feature_engineering = "encoding_leak",
    thresholds = "threshold_leak"
  )
  unlist(lapply(fix, function(f) categories[[f]] %||% f))
}

#' Extract train-only data from workflow
#' @noRd
.get_train_data <- function(workflow) {
  data <- workflow$data
  train_idx <- workflow$train_idx
  if (is.null(data) || is.null(train_idx)) return(NULL)
  data[train_idx, , drop = FALSE]
}

#' Refit every preprocessing object of a workflow on the training rows
#'
#' \code{workflow$preprocess} is one object or a plain list of them. Without
#' any, data that were themselves standardised with \code{scale()} are
#' standardised again with the training statistics.
#' @noRd
.rewrite_preprocessing <- function(workflow, risk) {
  failed <- list(workflow = workflow, success = FALSE)

  train_data <- .get_train_data(workflow)
  if (is.null(train_data)) return(failed)

  pp <- workflow$preprocess
  if (is.null(pp)) {
    rescaled <- .refit_scale(workflow$data, workflow$train_idx)
    if (is.null(rescaled)) return(failed)
    workflow$data <- rescaled
    return(list(workflow = workflow, success = TRUE))
  }

  is_list <- identical(class(pp), "list")
  refitted <- lapply(if (is_list) pp else list(pp), .refit_on_train,
                     train_data = train_data, train_idx = workflow$train_idx)
  if (length(refitted) == 0 || any(vapply(refitted, is.null, logical(1)))) {
    return(failed)
  }

  workflow$preprocess <- if (is_list) refitted else refitted[[1]]
  list(workflow = workflow, success = TRUE)
}

#' Refit one preprocessing object on training rows with its own settings
#' @return The refitted object, or \code{NULL} when that is not possible.
#' @noRd
.refit_on_train <- function(object, train_data, train_idx) {
  tryCatch(
    if (inherits(object, "preProcess")) {
      .refit_caret(object, train_data)
    } else if (inherits(object, "recipe")) {
      if (requireNamespace("recipes", quietly = TRUE)) {
        recipes::prep(object, training = train_data, fresh = TRUE)
      }
    } else if (inherits(object, "prcomp")) {
      .refit_prcomp(object, train_data)
    } else if (.has_scale_attrs(object)) {
      .refit_scale(object, train_idx)
    },
    error = function(e) NULL
  )
}

#' @noRd
.refit_caret <- function(object, train_data) {
  if (!requireNamespace("caret", quietly = TRUE)) return(NULL)

  # $method maps each method to its columns; "ignore" lists untouched columns
  # and is no method caret accepts
  method <- object$method
  method <- method[names(method) != "ignore"]
  cols <- intersect(names(train_data), unlist(method))
  if (length(cols) == 0) return(NULL)

  settings <- list(thresh = object$thresh, pcaComp = object$pcaComp,
                   k = object$k, knnSummary = object$knnSummary,
                   rangeBounds = object$rangeBounds)
  settings <- settings[!vapply(settings, is.null, logical(1))]
  do.call(caret::preProcess, c(
    list(as.data.frame(train_data)[, cols, drop = FALSE], method = method),
    settings
  ))
}

#' @noRd
.refit_prcomp <- function(object, train_data) {
  cols <- rownames(object$rotation)
  if (is.null(cols) || !all(cols %in% colnames(train_data))) return(NULL)

  # prcomp() stores FALSE for a centre or scale that was not applied
  stats::prcomp(train_data[, cols, drop = FALSE],
                center = !isFALSE(object$center),
                scale. = !isFALSE(object$scale),
                rank. = ncol(object$rotation))
}

#' Standardise scale() output again with the statistics of the training rows
#'
#' The unscaled values come from the attributes of the matrix. A column that
#' was only centred or only scaled is treated the same way again.
#' @noRd
.refit_scale <- function(x, train_idx) {
  if (is.data.frame(x) || !.has_scale_attrs(x)) return(NULL)
  sa <- .scale_attributes(x)
  if (nrow(sa$raw) < max(train_idx)) return(NULL)

  center <- !is.null(attr(x, "scaled:center"))
  scaled <- !is.null(attr(x, "scaled:scale"))
  fit <- scale(sa$raw[train_idx, , drop = FALSE], center = center, scale = scaled)
  scales <- attr(fit, "scaled:scale")
  # Constant columns have no spread to divide by
  if (scaled) scales[is.na(scales) | scales == 0] <- 1

  out <- scale(sa$raw,
               center = if (center) attr(fit, "scaled:center") else FALSE,
               scale = if (scaled) scales else FALSE)
  dimnames(out) <- dimnames(x)
  out
}


#' @noRd
.rewrite_threshold <- function(workflow, risk) {
  # Move threshold optimization to training/validation data
  train_data <- .get_train_data(workflow)
  if (is.null(train_data)) {
    return(list(workflow = workflow, success = FALSE))
  }

  thresholds <- workflow$thresholds
  if (is.null(thresholds) || !is.list(thresholds)) {
    return(list(workflow = workflow, success = FALSE))
  }

  # If model and target are available, re-optimize threshold on train predictions
  model <- workflow$model
  target_col <- workflow$target_col

  if (!is.null(model) && !is.null(target_col) && target_col %in% names(train_data)) {
    train_preds <- tryCatch(
      predict(model, newdata = train_data, type = "response"),
      error = function(e) {
        tryCatch(predict(model, newdata = train_data),
                 error = function(e2) NULL)
      }
    )

    if (!is.null(train_preds) && is.numeric(train_preds)) {
      train_actual <- train_data[[target_col]]

      # Re-optimize threshold on training predictions
      if (is.factor(train_actual) || is.logical(train_actual) ||
          length(unique(train_actual)) == 2) {
        train_actual_num <- as.numeric(as.factor(train_actual)) - 1

        # Simple threshold optimization: maximize Youden's J
        thresholds_to_try <- sort(unique(train_preds))
        if (length(thresholds_to_try) > 100) {
          thresholds_to_try <- quantile(train_preds,
                                        probs = seq(0, 1, length.out = 101),
                                        na.rm = TRUE)
        }

        best_j <- -Inf
        best_thresh <- 0.5

        for (thresh in thresholds_to_try) {
          pred_class <- as.integer(train_preds >= thresh)
          tp <- sum(pred_class == 1 & train_actual_num == 1, na.rm = TRUE)
          tn <- sum(pred_class == 0 & train_actual_num == 0, na.rm = TRUE)
          fp <- sum(pred_class == 1 & train_actual_num == 0, na.rm = TRUE)
          fn <- sum(pred_class == 0 & train_actual_num == 1, na.rm = TRUE)

          sens <- if ((tp + fn) > 0) tp / (tp + fn) else 0
          spec <- if ((tn + fp) > 0) tn / (tn + fp) else 0
          j <- sens + spec - 1

          if (j > best_j) {
            best_j <- j
            best_thresh <- thresh
          }
        }

        workflow$thresholds$value <- best_thresh
        workflow$thresholds$optimized_on <- "train"
        workflow$thresholds$used_test_predictions <- FALSE
        workflow$thresholds$adjusted_after_test <- FALSE

        return(list(workflow = workflow, success = TRUE))
      }
    }
  }

  # Fallback: just mark threshold as needing train-only optimization
  list(workflow = workflow, success = FALSE)
}
