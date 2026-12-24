# ===========================================================================
# Classification metrics for spatial CV evaluation
# ===========================================================================

#' Positive Class of a Binary Label Vector (Internal)
#'
#' One coding rule for every binary metric. Logical labels: \code{TRUE}.
#' Numeric labels holding only 0 and 1: 1. A two-level factor: its second
#' level. Anything else: the larger of the two distinct observed values
#' (the later level for a factor). Returns \code{NULL} when the labels do
#' not identify two classes.
#' @noRd
.positive_label <- function(labels) {
  labels <- labels[!is.na(labels)]
  if (is.logical(labels)) return(TRUE)
  if (is.factor(labels)) {
    lv <- levels(labels)
    if (length(lv) != 2) lv <- lv[lv %in% labels]
  } else if (is.numeric(labels) && all(labels %in% c(0, 1))) {
    return(1)
  } else {
    lv <- sort(unique(labels))
  }
  if (length(lv) == 2) lv[2] else NULL
}

#' Which Labels Belong to the Positive Class (Internal)
#'
#' @return Logical vector, or \code{NULL} when \code{labels} do not identify
#'   two classes.
#' @noRd
.binary_positive <- function(labels, positive = .positive_label(labels)) {
  if (is.null(positive)) return(NULL)
  if (is.factor(labels)) labels <- as.character(labels)
  labels == positive
}

#' Confusion Matrix Counts for Binary Predictions (Internal)
#'
#' \code{predicted} is a class-1 score thresholded at \code{threshold}, a
#' logical vector, or predicted class labels in the coding of \code{actual}.
#' Inputs must be free of missing values.
#'
#' @return Named numeric vector \code{c(tp, tn, fp, fn)}, or \code{NULL} when
#'   \code{actual} does not identify two classes.
#' @noRd
.confusion_counts <- function(actual, predicted, threshold = 0.5) {
  positive <- .positive_label(actual)
  if (is.null(positive)) return(NULL)
  truth <- .binary_positive(actual, positive)
  pred <- if (is.logical(predicted)) {
    predicted
  } else if (is.numeric(predicted)) {
    predicted >= threshold
  } else {
    .binary_positive(predicted, positive)
  }
  c(tp = sum(pred & truth), tn = sum(!pred & !truth),
    fp = sum(pred & !truth), fn = sum(!pred & truth))
}

#' Score a Binary Confusion Matrix (Internal)
#' @noRd
.confusion_metric <- function(counts, metric) {
  if (is.null(counts)) return(NA_real_)
  tp <- counts[["tp"]]; tn <- counts[["tn"]]
  fp <- counts[["fp"]]; fn <- counts[["fn"]]
  n <- tp + tn + fp + fn
  if (n == 0) return(NA_real_)

  switch(metric,
    "tss" = {
      sens <- if ((tp + fn) > 0) tp / (tp + fn) else 0
      spec <- if ((tn + fp) > 0) tn / (tn + fp) else 0
      sens + spec - 1
    },
    "kappa" = {
      po <- (tp + tn) / n
      pe <- ((tp + fp) * (tp + fn) + (tn + fp) * (tn + fn)) / n^2
      if (pe >= 1) 0 else (po - pe) / (1 - pe)
    },
    "sensitivity" = if ((tp + fn) > 0) tp / (tp + fn) else NA_real_,
    "specificity" = if ((tn + fp) > 0) tn / (tn + fp) else NA_real_,
    "accuracy" = (tp + tn) / n
  )
}

#' Compute a Model Evaluation Metric (Internal)
#'
#' Single metric dispatcher for the package: rmse, mae, rsq, auc, tss,
#' kappa, sensitivity, specificity, and accuracy. Used by every CV
#' comparison and inspection function that scores predictions
#' (\code{borg_compare_cv}, \code{borg_compare_models},
#' \code{borg_fold_performance}, \code{borg_workflow},
#' \code{borg_transferability}, \code{borg_fairness}, \code{borg_importance}).
#'
#' Every metric is computed on the observations where both \code{actual} and
#' \code{predicted} are present.
#'
#' For the classification metrics \code{actual} may use any two-class coding
#' (0/1, logical, a two-level factor, two distinct values); the positive
#' class is chosen by \code{.positive_label}. \code{predicted} is normally a
#' class-1 probability, thresholded at \code{threshold}; a logical vector or
#' a vector of predicted class labels is used as given. The classification
#' metrics return \code{NA} when \code{actual} is not binary, except that
#' \code{"accuracy"} with predicted class labels is the share of exact
#' matches and so also covers more than two classes.
#' @noRd
.classify_metric <- function(actual, predicted, metric, threshold = 0.5) {
  complete <- !is.na(actual) & !is.na(predicted)
  actual <- actual[complete]
  predicted <- predicted[complete]

  if (metric == "accuracy" && !is.numeric(predicted) && !is.logical(predicted)) {
    if (length(actual) == 0) return(NA_real_)
    return(mean(as.character(predicted) == as.character(actual)))
  }

  switch(metric,
    "auc" = .compute_auc(actual, predicted),
    "tss" = ,
    "kappa" = ,
    "sensitivity" = ,
    "specificity" = ,
    "accuracy" = .confusion_metric(
      .confusion_counts(actual, predicted, threshold), metric
    ),
    "rmse" = sqrt(mean((actual - predicted)^2)),
    "mae" = mean(abs(actual - predicted)),
    "rsq" = {
      ss <- sum((actual - predicted)^2)
      st <- sum((actual - mean(actual))^2)
      if (st == 0) NA_real_ else 1 - ss / st
    },
    stop(sprintf("Unknown metric: %s", metric))
  )
}



#' Available Classification Metrics
#'
#' Returns the valid classification metric names.
#'
#' @return Character vector of available classification metrics.
#'
#' @examples
#' borg_metrics()
#'
#' @export
borg_metrics <- function() {
  c(
    # Classification
    "auc", "tss", "kappa", "sensitivity", "specificity", "accuracy",
    # Regression
    "rmse", "mae", "rsq"
  )
}
