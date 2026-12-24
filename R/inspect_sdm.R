# ===========================================================================
# SDM framework integration (ENMeval, biomod2)
# ===========================================================================


#' Convert BORG Folds to ENMeval Partition Format
#'
#' Converts BORG CV folds to the partition format expected by ENMeval's
#' \code{ENMevaluate()} function (a vector of fold assignments).
#'
#' @param borg_cv A \code{borg_cv} object.
#'
#' @return A named list with:
#'   \describe{
#'     \item{occs.grp}{Integer vector of fold assignments for occurrence points}
#'     \item{bg.grp}{Integer vector for background points (all assigned to fold 0)}
#'   }
#'
#' @details
#' ENMeval trains each model on all points outside the withheld group. Folds
#' in which some points are in neither set (spatial buffers, embargoes,
#' temporal designs) cannot be written as a group vector; the function then
#' warns, because ENMeval would train on the excluded points. Points that are
#' in no test set are put into group 1.
#'
#' @examples
#' set.seed(42)
#' d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
#' cv <- borg_cv(d, coords = c("x", "y"), target = "z")
#' parts <- borg_to_enmeval(cv)
#' table(parts$occs.grp)
#'
#' @export
borg_to_enmeval <- function(borg_cv) {
  if (!inherits(borg_cv, "borg_cv")) {
    stop("borg_cv must be a borg_cv object")
  }

  folds <- borg_cv$folds
  n <- borg_cv$params$n

  if (length(.excluded_folds(folds, n)) > 0) {
    warning("Some folds exclude points from both training and test set. ",
            "ENMeval partitions cannot express this: excluded points will be ",
            "used for training.")
  }

  # Build fold assignment vector
  fold_vec <- rep(NA_integer_, n)
  for (i in seq_along(folds)) {
    fold_vec[folds[[i]]$test] <- i
  }
  # Points not in any test set get assigned to fold 1
  fold_vec[is.na(fold_vec)] <- 1L

  list(
    occs.grp = fold_vec,
    bg.grp = rep(0L, n)  # placeholder for background
  )
}


#' Convert BORG Folds to biomod2 Format
#'
#' Converts BORG CV folds to the data split table format expected by
#' biomod2's \code{BIOMOD_Modeling()} function.
#'
#' @param borg_cv A \code{borg_cv} object.
#'
#' @return A matrix where each column is a CV run and each row is an
#'   observation. Values are \code{TRUE} (calibration) or \code{FALSE}
#'   (validation). Columns are named \code{_allData_RUN1},
#'   \code{_allData_RUN2}, ..., as biomod2 expects for the
#'   \code{CV.user.table} argument (with \code{CV.strategy = "user.defined"}).
#'
#' @details
#' Only the training rows of a fold are marked for calibration. biomod2 has no
#' third state, so points that a fold excludes from both sets (spatial
#' buffers, embargoes, temporal designs) are marked for validation, with a
#' warning: the calibrated models are those of the BORG folds, while biomod2's
#' validation scores include the excluded points.
#'
#' @examples
#' set.seed(42)
#' d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
#' cv <- borg_cv(d, coords = c("x", "y"), target = "z")
#' split_table <- borg_to_biomod2(cv)
#' dim(split_table)
#'
#' @export
borg_to_biomod2 <- function(borg_cv) {
  if (!inherits(borg_cv, "borg_cv")) {
    stop("borg_cv must be a borg_cv object")
  }

  folds <- borg_cv$folds
  n <- borg_cv$params$n

  if (length(.excluded_folds(folds, n)) > 0) {
    warning("Some folds exclude points from both training and test set. ",
            "They are kept out of calibration but count in biomod2's ",
            "validation scores.")
  }

  split_table <- matrix(FALSE, nrow = n, ncol = length(folds))
  colnames(split_table) <- paste0("_allData_RUN", seq_along(folds))

  for (i in seq_along(folds)) {
    split_table[folds[[i]]$train, i] <- TRUE
  }

  split_table
}


#' Folds in which some observation is in neither training nor test set
#' @noRd
.excluded_folds <- function(folds, n) {
  which(vapply(folds, function(f) {
    length(union(f$train, f$test)) < n
  }, logical(1)))
}
