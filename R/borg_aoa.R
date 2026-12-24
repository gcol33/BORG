# ===========================================================================
# borg_di() — Dissimilarity Index
# borg_aoa() — Area of Applicability (Meyer & Pebesma 2021)
# ===========================================================================

# Outlier-adjusted maximum of a DI distribution: the AOA threshold of
# Meyer & Pebesma (2021). The threshold is the largest value that is not an
# upper outlier under the standard boxplot rule (Q75 + 1.5 * IQR).
#' @noRd
.aoa_threshold <- function(di) {
  di <- di[is.finite(di)]
  if (length(di) == 0) return(NA_real_)
  qs <- stats::quantile(di, probs = c(0.25, 0.75), names = FALSE)
  fence <- qs[2] + 1.5 * (qs[2] - qs[1])
  inliers <- di[di <= fence]
  if (length(inliers) == 0) max(di) else max(inliers)
}

# Feature space in which the dissimilarity index is measured: predictors
# standardized with the training means and standard deviations, multiplied by
# the square root of the normalized importance weights, plus the mean pairwise
# training distance d_bar that Meyer & Pebesma (2021) divide by so the DI is
# dimensionless and comparable across datasets.
#' @noRd
.di_feature_space <- function(train_data, new, predictors, weights) {
  train_mat <- as.matrix(train_data[, predictors, drop = FALSE])
  train_means <- colMeans(train_mat, na.rm = TRUE)
  train_sds <- apply(train_mat, 2, stats::sd, na.rm = TRUE)
  train_sds[train_sds == 0] <- 1  # avoid division by zero

  if (is.null(weights)) {
    w <- rep(1, length(predictors))
  } else {
    if (length(weights) != length(predictors)) {
      stop(sprintf("weights length (%d) must match predictors (%d)",
                   length(weights), length(predictors)))
    }
    w <- weights / sum(weights) * length(weights)
  }

  to_space <- function(mat) {
    scaled <- scale(mat, center = train_means, scale = train_sds)
    sweep(scaled, 2, sqrt(w), "*")
  }

  train_scaled <- to_space(train_mat)
  d_bar <- mean(stats::dist(train_scaled), na.rm = TRUE)
  if (!is.finite(d_bar) || d_bar == 0) d_bar <- 1

  list(
    train_scaled = train_scaled,
    new_scaled = if (is.null(new)) NULL
                 else to_space(as.matrix(new[, predictors, drop = FALSE])),
    d_bar = d_bar
  )
}

# Distance from each row of `query` to its nearest training point in the DI
# feature space. With `loo = TRUE`, `query` is the training set itself and
# row i is compared with every training row except row i, so a point that
# has an exact duplicate in the training set gets distance 0.
#' @noRd
.nearest_train_dist <- function(query, train_scaled, loo = FALSE) {
  train_t <- t(train_scaled)
  vapply(seq_len(nrow(query)), function(i) {
    dists <- sqrt(colSums((train_t - query[i, ])^2))
    if (loo) dists[i] <- NA_real_
    dists <- dists[!is.na(dists)]
    if (length(dists) == 0) Inf else min(dists)
  }, numeric(1))
}

#' Dissimilarity Index
#'
#' Computes the dissimilarity index of Meyer & Pebesma (2021): the weighted
#' Euclidean distance in feature space from each point to its nearest training
#' observation, divided by the mean of all pairwise distances among training
#' points. Points with high DI are dissimilar to the training data and
#' predictions may be unreliable.
#'
#' @param train Data frame of training predictors (or full data with
#'   \code{train_idx}).
#' @param new Data frame of new/prediction locations with the same
#'   predictor columns. If \code{NULL}, computes DI for training data
#'   (leave-one-out: each training point against all other training rows, so
#'   a point with an exact duplicate in the training data has DI 0).
#' @param train_idx Integer vector. If provided, \code{train} is the full
#'   dataset and \code{train_idx} selects training rows.
#' @param predictors Character vector. Predictor column names. If \code{NULL},
#'   uses all shared numeric columns.
#' @param weights Numeric vector. Variable importance weights (length =
#'   number of predictors). If \code{NULL}, all variables weighted equally.
#'   Typically from \code{\link{borg_importance}()}.
#'
#' @return A numeric vector of DI values (one per row of \code{new}, or
#'   per training row if \code{new} is NULL). Has class
#'   \code{"borg_di"} and attribute \code{"threshold"} (the outlier-adjusted
#'   maximum of the training DI under the boxplot rule Q75 + 1.5 * IQR, used
#'   as the default AOA cutoff).
#'
#' @references
#' Meyer, H., & Pebesma, E. (2021). Predicting into unknown space?
#' Estimating the area of applicability of spatial prediction models.
#' \emph{Methods in Ecology and Evolution}, 12(9), 1620-1633.
#' \doi{10.1111/2041-210X.13650}
#'
#' @examples
#' set.seed(42)
#' train <- data.frame(a = rnorm(80), b = rnorm(80))
#' new <- data.frame(a = rnorm(20, mean = 3), b = rnorm(20))
#' di <- borg_di(train, new)
#' summary(di)
#'
#' @export
borg_di <- function(train, new = NULL, train_idx = NULL,
                      predictors = NULL, weights = NULL) {

  # Extract training data
  if (!is.null(train_idx)) {
    train_data <- train[train_idx, , drop = FALSE]
    if (is.null(new)) new <- train[-train_idx, , drop = FALSE]
  } else {
    train_data <- train
  }

  # Determine predictors
  if (is.null(predictors)) {
    if (!is.null(new)) {
      shared <- intersect(names(train_data), names(new))
    } else {
      shared <- names(train_data)
    }
    predictors <- shared[vapply(train_data[shared], is.numeric, logical(1))]
  }

  if (length(predictors) == 0) {
    stop("No numeric predictor columns found")
  }

  space <- .di_feature_space(train_data, new, predictors, weights)
  train_scaled <- space$train_scaled
  new_scaled <- space$new_scaled
  d_bar <- space$d_bar

  # Training DI: each training point against all the others (leave-one-out)
  train_di <- .nearest_train_dist(train_scaled, train_scaled, loo = TRUE) / d_bar

  di_values <- if (is.null(new)) {
    train_di
  } else {
    .nearest_train_dist(new_scaled, train_scaled) / d_bar
  }

  threshold <- .aoa_threshold(train_di)

  class(di_values) <- c("borg_di", "numeric")
  attr(di_values, "threshold") <- threshold
  attr(di_values, "train_di_mean") <- mean(train_di)
  attr(di_values, "train_di_sd") <- stats::sd(train_di)
  attr(di_values, "d_bar") <- d_bar
  attr(di_values, "predictors") <- predictors

  di_values
}


#' Area of Applicability
#'
#' Determines where a spatial prediction model can be trusted, following
#' Meyer & Pebesma (2021). Combines the dissimilarity index (DI) with
#' a threshold derived from cross-validated DI values to produce a
#' binary applicability mask.
#'
#' @param train Data frame of training data.
#' @param new Data frame of prediction locations (same predictor columns).
#' @param predictors Character vector. Predictor column names.
#' @param coords Character vector of length 2. Coordinate columns in
#'   \code{new} for spatial mapping. Optional.
#' @param weights Numeric vector. Variable importance weights.
#' @param folds Optional \code{borg_cv} object or fold list. If provided,
#'   the threshold is derived from cross-validated DI (more robust).
#' @param threshold Numeric. Manual DI threshold override. If \code{NULL},
#'   computed as the outlier-adjusted maximum (Q75 + 1.5 * IQR rule) of the
#'   LOO training DI, or of the cross-validated DI when \code{folds} is given.
#' @param normalize Logical. If \code{TRUE}, add a \code{di_norm} column
#'   holding the dissimilarity index rescaled by the AOA threshold, so that
#'   \code{di_norm = 1} marks the applicability boundary and values above 1
#'   lie outside the AOA. Makes DI comparable across models and thresholds.
#'   Default: \code{FALSE}.
#'
#' @return A data frame with class \code{"borg_aoa"} containing:
#'   \describe{
#'     \item{di}{Dissimilarity index for each prediction point}
#'     \item{aoa}{Logical. TRUE if inside AOA (DI <= threshold)}
#'     \item{di_norm}{DI divided by the threshold (only when
#'       \code{normalize = TRUE}); the AOA boundary sits at 1}
#'     \item{x, y}{Coordinates (if \code{coords} provided)}
#'   }
#'   Has \code{autoplot()} method showing the AOA map.
#'
#' @references
#' Meyer, H., & Pebesma, E. (2021). Predicting into unknown space?
#' Estimating the area of applicability of spatial prediction models.
#' \emph{Methods in Ecology and Evolution}, 12(9), 1620-1633.
#' \doi{10.1111/2041-210X.13650}
#'
#' @examples
#' set.seed(42)
#' train <- data.frame(x = runif(80, 0, 50), y = runif(80, 0, 50),
#'                      a = rnorm(80), b = rnorm(80))
#' pred <- data.frame(x = runif(200, 0, 100), y = runif(200, 0, 100),
#'                     a = rnorm(200), b = rnorm(200))
#' aoa <- borg_aoa(train, pred, predictors = c("a", "b"), coords = c("x", "y"))
#' table(aoa$aoa)
#'
#' @export
borg_aoa <- function(train, new, predictors = NULL, coords = NULL,
                       weights = NULL, folds = NULL, threshold = NULL,
                       normalize = FALSE) {

  # Compute DI
  di_vals <- borg_di(train, new, predictors = predictors, weights = weights)

  # Determine threshold
  if (is.null(threshold)) {
    if (!is.null(folds)) {
      # Cross-validated threshold: compute DI on test sets using train-only scaling
      fold_list <- if (inherits(folds, "borg_cv")) folds$folds else folds
      cv_di <- numeric(0)

      if (is.null(predictors)) {
        shared <- intersect(names(train), names(new))
        predictors <- shared[vapply(train[shared], is.numeric, logical(1))]
      }

      for (fold in fold_list) {
        fold_di <- borg_di(train[fold$train, , drop = FALSE],
                            train[fold$test, , drop = FALSE],
                            predictors = predictors, weights = weights)
        cv_di <- c(cv_di, as.numeric(fold_di))
      }
      threshold <- .aoa_threshold(cv_di)
    } else {
      threshold <- attr(di_vals, "threshold")
    }
  }

  # Compute Local Point Density (LPD)
  # Number of training points within the AOA threshold in feature space
  if (is.null(predictors)) {
    shared <- intersect(names(train), names(new))
    predictors <- shared[vapply(train[shared], is.numeric, logical(1))]
  }
  # Distances are measured as for the DI (same scaling, weights and
  # normalization), so that they are comparable with the DI threshold.
  space <- .di_feature_space(train, new, predictors, weights)

  lpd <- apply(space$new_scaled, 1, function(row) {
    dists <- sqrt(colSums((t(space$train_scaled) - row)^2)) / space$d_bar
    sum(dists <= threshold, na.rm = TRUE)
  })

  # Build result
  result <- data.frame(
    di = as.numeric(di_vals),
    lpd = lpd,
    aoa = as.numeric(di_vals) <= threshold,
    stringsAsFactors = FALSE
  )

  if (normalize) {
    result$di_norm <- as.numeric(di_vals) / threshold
  }

  if (!is.null(coords) && all(coords %in% names(new))) {
    result$x <- new[[coords[1]]]
    result$y <- new[[coords[2]]]
  }

  attr(result, "threshold") <- threshold
  attr(result, "predictors") <- attr(di_vals, "predictors")
  attr(result, "coord_names") <- coords
  class(result) <- c("borg_aoa", "data.frame")

  result
}


#' @export
print.borg_aoa <- function(x, ...) {
  n <- nrow(x)
  n_inside <- sum(x$aoa)
  cat("BORG Area of Applicability\n")
  cat(sprintf("  %d / %d points inside AOA (%.1f%%)\n",
              n_inside, n, 100 * n_inside / n))
  cat(sprintf("  DI threshold: %.3f\n", attr(x, "threshold")))
  cat(sprintf("  DI range: [%.3f, %.3f]\n", min(x$di), max(x$di)))
  if (!is.null(x$di_norm)) {
    cat(sprintf("  Normalized DI range: [%.3f, %.3f] (boundary at 1)\n",
                min(x$di_norm), max(x$di_norm)))
  }
  invisible(x)
}


#' @exportS3Method ggplot2::autoplot
autoplot.borg_aoa <- function(object, ...) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' required")
  }

  has_coords <- "x" %in% names(object)
  coord_names <- attr(object, "coord_names") %||% c("x", "y")
  threshold <- attr(object, "threshold")

  if (has_coords) {
    ggplot2::ggplot(object, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_point(
        ggplot2::aes(color = .data$di, shape = .data$aoa),
        size = 1.5, alpha = 0.8
      ) +
      ggplot2::scale_color_viridis_c(option = "magma", direction = -1) +
      ggplot2::scale_shape_manual(
        values = c("TRUE" = 16, "FALSE" = 4),
        labels = c("TRUE" = "Inside AOA", "FALSE" = "Outside AOA")
      ) +
      ggplot2::coord_equal() +
      ggplot2::labs(
        title = "Area of Applicability",
        subtitle = sprintf("%.1f%% inside AOA | DI threshold = %.3f",
                            100 * mean(object$aoa), threshold),
        x = coord_names[1], y = coord_names[2],
        color = "DI", shape = NULL
      ) +
      borg_theme()
  } else {
    ggplot2::ggplot(object, ggplot2::aes(x = .data$di)) +
      ggplot2::geom_histogram(
        ggplot2::aes(fill = .data$aoa),
        bins = 30, alpha = 0.7, color = "white", linewidth = 0.2
      ) +
      ggplot2::geom_vline(xintercept = threshold, linetype = "dashed",
                           color = "#C0392B", linewidth = 0.8) +
      ggplot2::annotate("text", x = threshold, y = Inf,
                         label = sprintf("threshold = %.3f", threshold),
                         hjust = -0.1, vjust = 2, size = 3, color = "#C0392B") +
      ggplot2::scale_fill_manual(
        values = c("TRUE" = "#27AE60", "FALSE" = "#E74C3C"),
        labels = c("TRUE" = "Inside AOA", "FALSE" = "Outside")
      ) +
      ggplot2::labs(
        title = "Dissimilarity Index Distribution",
        subtitle = sprintf("%.1f%% inside AOA", 100 * mean(object$aoa)),
        x = "Dissimilarity Index", y = "Count", fill = NULL
      ) +
      borg_theme()
  }
}
