# ===========================================================================
# BORG Framework Wrappers: Guarded versions of common CV functions
# ===========================================================================

#' BORG-Guarded Cross-Validation Functions
#'
#' @description
#' These functions wrap common cross-validation functions from popular ML
#' frameworks, adding automatic BORG validation. They block random CV when
#' data dependencies are detected.
#'
#' @details
#' BORG provides guarded versions of:
#' \itemize{
#'   \item \code{borg_vfold_cv()}: Wraps \code{rsample::vfold_cv()}
#'   \item \code{borg_group_vfold_cv()}: Wraps \code{rsample::group_vfold_cv()}
#'   \item \code{borg_initial_split()}: Wraps \code{rsample::initial_split()}
#' }
#'
#' When dependencies are detected, these functions either:
#' \enumerate{
#'   \item Block the operation and suggest \code{borg_cv()} instead
#'   \item Automatically switch to an appropriate blocked CV strategy
#' }
#'
#' @return No return value. This page documents the family of guarded CV
#'   wrapper functions; see individual functions for their return values.
#'
#' @name borg-wrappers
NULL


#' BORG-Guarded vfold_cv
#'
#' A guarded version of \code{rsample::vfold_cv()} that checks for data
#' dependencies before creating folds. If spatial, temporal, or clustered
#' dependencies are detected, random CV is blocked.
#'
#' @param data A data frame.
#' @param v Integer. Number of folds. Default: 10.
#' @param repeats Integer. Number of repeats. Default: 1.
#' @param strata Character. Column name for stratification.
#' @param coords Character vector of length 2. Coordinate columns for spatial check.
#' @param time Character. Time column for temporal check.
#' @param groups Character. Group column for clustered check.
#' @param target Character. Target variable for dependency detection.
#' @param allow_override Logical. If TRUE, allow random CV with explicit confirmation.
#'   Default: FALSE.
#' @param auto_block Logical. If TRUE, automatically switch to blocked CV when
#'   dependencies detected. If FALSE, throw error. Default: FALSE.
#' @param ... Additional arguments passed to \code{rsample::vfold_cv()}.
#'
#' @return If no dependencies detected or \code{allow_override = TRUE}, returns
#'   an \code{rset} object from rsample. If dependencies detected and
#'   \code{auto_block = TRUE}, returns BORG-generated blocked CV folds.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rsample", quietly = TRUE)) {
#'   # Safe: no dependencies
#'   data <- data.frame(x = rnorm(100), y = rnorm(100))
#'   folds <- borg_vfold_cv(data, v = 5)
#'
#'   # Use auto_block to automatically switch to spatial CV:
#'   spatial_data <- data.frame(
#'     lon = runif(100, -10, 10),
#'     lat = runif(100, -10, 10),
#'     response = rnorm(100)
#'   )
#'   folds <- borg_vfold_cv(spatial_data, coords = c("lon", "lat"),
#'                          target = "response", auto_block = TRUE)
#' }
#' }
#'
#' @seealso \code{\link{borg_cv}} for direct blocked CV generation.
#'
#' @export
borg_vfold_cv <- function(data,
                          v = 10,
                          repeats = 1,
                          strata = NULL,
                          coords = NULL,
                          time = NULL,
                          groups = NULL,
                          target = NULL,
                          allow_override = FALSE,
                          auto_block = FALSE,
                          ...) {

  # Check if rsample is available

  if (!requireNamespace("rsample", quietly = TRUE)) {
    stop("Package 'rsample' required. Install with: install.packages('rsample')")
  }

  # If no structure hints, pass through to rsample

  if (is.null(coords) && is.null(time) && is.null(groups)) {
    if (getOption("borg.verbose", FALSE)) {
      message("BORG: No structure hints provided, using standard vfold_cv()")
    }
    return(.rsample_vfold_cv(data, v = v, repeats = repeats, strata = strata, ...))
  }

  # Diagnose dependencies
  diagnosis <- borg_diagnose(
    data = data,
    coords = coords,
    time = time,
    groups = groups,
    target = target,
    verbose = FALSE
  )

  # Check if dependencies warrant blocking
  if (diagnosis@dependency_type != "none" && diagnosis@severity != "none") {

    if (allow_override) {
      # User explicitly overriding - warn but allow
      warning(sprintf(
        "BORG WARNING: %s dependency detected (severity: %s). Random CV may inflate metrics by ~%.0f%%.",
        diagnosis@dependency_type,
        diagnosis@severity,
        diagnosis@inflation_estimate$auc_inflation * 100
      ))
      return(.rsample_vfold_cv(data, v = v, repeats = repeats, strata = strata, ...))
    }

    if (auto_block) {
      # Automatically switch to blocked CV
      if (getOption("borg.verbose", FALSE)) {
        message(sprintf(
          "BORG: Switching to %s (detected %s dependency)",
          diagnosis@recommended_cv,
          diagnosis@dependency_type
        ))
      }

      cv <- borg_cv(
        data = data,
        diagnosis = diagnosis,
        v = v,
        coords = coords,
        time = time,
        groups = groups,
        target = target,
        output = "rsample",
        verbose = FALSE
      )
      return(cv)
    }

    # Block the operation

    stop(sprintf(
      paste0(
        "BORG BLOCKED: %s dependency detected (severity: %s).\n",
        "Random CV would inflate metrics by ~%.0f%%.\n\n",
        "Options:\n",
        "  1. Use borg_cv(data, ...) to generate valid %s folds\
",
        "  2. Set auto_block = TRUE to automatically use blocked CV\n",
        "  3. Set allow_override = TRUE to proceed anyway (not recommended)"
      ),
      diagnosis@dependency_type,
      diagnosis@severity,
      diagnosis@inflation_estimate$auc_inflation * 100,
      diagnosis@recommended_cv
    ))
  }

  # No significant dependencies - proceed with standard vfold_cv
  .rsample_vfold_cv(data, v = v, repeats = repeats, strata = strata, ...)
}


#' BORG-Guarded group_vfold_cv
#'
#' A guarded version of \code{rsample::group_vfold_cv()} that validates
#' group-based CV is appropriate for the data structure.
#'
#' @param data A data frame.
#' @param group Character. Column name for grouping.
#' @param v Integer. Number of folds. Default: number of groups.
#' @param balance Character. How to balance folds: "groups" or "observations".
#' @param coords Character vector. Coordinate columns for spatial check.
#' @param time Character. Time column for temporal check.
#' @param target Character. Target variable for dependency detection.
#' @param ... Additional arguments passed to \code{rsample::group_vfold_cv()}.
#'
#' @return An \code{rset} object from rsample.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rsample", quietly = TRUE)) {
#'   # Clustered data - group CV is appropriate
#'   data <- data.frame(
#'     site = rep(1:20, each = 5),
#'     x = rnorm(100),
#'     y = rnorm(100)
#'   )
#'   folds <- borg_group_vfold_cv(data, group = "site", v = 5)
#' }
#' }
#'
#' @export
borg_group_vfold_cv <- function(data,
                                group,
                                v = NULL,
                                balance = c("groups", "observations"),
                                coords = NULL,
                                time = NULL,
                                target = NULL,
                                ...) {

  if (!requireNamespace("rsample", quietly = TRUE)) {
    stop("Package 'rsample' required. Install with: install.packages('rsample')")
  }

  balance <- match.arg(balance)

  # Group CV is generally safe for clustered data

  # But warn if there are additional dependencies not handled by grouping

  if (!is.null(coords) || !is.null(time)) {
    diagnosis <- borg_diagnose(
      data = data,
      coords = coords,
      time = time,
      groups = group,
      target = target,
      verbose = FALSE
    )

    # Warn if spatial/temporal dependencies exist beyond clustering
    if (diagnosis@dependency_type == "mixed" ||
        (diagnosis@dependency_type == "spatial" && !is.null(coords)) ||
        (diagnosis@dependency_type == "temporal" && !is.null(time))) {
      warning(sprintf(
        "BORG: Group CV may not fully address %s dependencies. Consider borg_cv() for mixed strategies.",
        diagnosis@dependency_type
      ))
    }
  }


  rsample::group_vfold_cv(data, group = tidyselect::all_of(group), v = v,
                          balance = balance, ...)
}


#' BORG-Guarded initial_split
#'
#' A guarded version of \code{rsample::initial_split()} that checks for
#' temporal ordering when time structure is specified.
#'
#' @param data A data frame.
#' @param prop Numeric. Proportion of data for training. Default: 0.75.
#' @param strata Character. Column name for stratification.
#' @param time Character. Time column - if provided, ensures chronological split.
#' @param coords Character vector. Coordinate columns for spatial check.
#' @param groups Character. Group column for clustered check.
#' @param target Character. Target variable.
#' @param ... Additional arguments passed to \code{rsample::initial_split()}.
#'
#' @return An \code{rsplit} object.
#'
#' @details
#' When \code{time} is specified, this function ensures the split respects
#' temporal ordering (training data comes before test data). With
#' \code{coords} or \code{groups}, a warning is given when the diagnosis finds
#' a dependency that a random split would break.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rsample", quietly = TRUE)) {
#'   # Temporal data - ensures chronological split
#'   ts_data <- data.frame(
#'     date = seq(as.Date("2020-01-01"), by = "day", length.out = 100),
#'     value = cumsum(rnorm(100))
#'   )
#'   split <- borg_initial_split(ts_data, prop = 0.8, time = "date")
#' }
#' }
#'
#' @export
borg_initial_split <- function(data,
                               prop = 3/4,
                               strata = NULL,
                               time = NULL,
                               coords = NULL,
                               groups = NULL,
                               target = NULL,
                               ...) {

  if (!requireNamespace("rsample", quietly = TRUE)) {
    stop("Package 'rsample' required. Install with: install.packages('rsample')")
  }

  # If time is specified, use temporal splitting

  if (!is.null(time)) {
    if (!time %in% names(data)) {
      stop(sprintf("Time column '%s' not found in data", time))
    }

    # Sort by time and split chronologically
    time_order <- order(data[[time]])
    n <- nrow(data)
    n_train <- floor(n * prop)

    # Create indices based on temporal order
    if (n_train < 1 || n_train >= n) {
      stop(sprintf("prop = %s leaves an empty training or test set for %d rows",
                   format(prop), n))
    }
    train_idx <- time_order[1:n_train]
    test_idx <- time_order[(n_train + 1):n]

    # Create rsplit object manually
    split <- rsample::make_splits(
      x = list(analysis = train_idx, assessment = test_idx),
      data = data
    )

    if (getOption("borg.verbose", FALSE)) {
      message("BORG: Created chronological split based on '", time, "' column")
    }

    return(split)
  }

  # Check for dependencies that a random split ignores
  if (!is.null(coords) || !is.null(groups)) {
    diagnosis <- borg_diagnose(
      data = data,
      coords = coords,
      groups = groups,
      target = target,
      verbose = FALSE
    )

    if (diagnosis@dependency_type != "none" && diagnosis@severity != "none") {
      type <- diagnosis@dependency_type
      warning(sprintf(
        paste0(
          "BORG WARNING: %s dependency detected. Random initial_split() may cause leakage.\n",
          "Consider borg_cv() with strategy '%s' instead."
        ),
        paste0(toupper(substr(type, 1, 1)), substr(type, 2, nchar(type))),
        diagnosis@recommended_cv
      ))
    }
  }

  # Standard split
  .rsample_initial_split(data, prop = prop, strata = strata, ...)
}


# ===========================================================================
# Caret wrappers
# ===========================================================================

#' BORG-Guarded trainControl
#'
#' A guarded version of \code{caret::trainControl()} that validates CV settings
#' against data dependencies.
#'
#' @param data A data frame. Required for dependency checking.
#' @param method Character. Resampling method.
#' @param number Integer. Number of folds or iterations.
#' @param coords Character vector. Coordinate columns for spatial check.
#' @param time Character. Time column for temporal check.
#' @param groups Character. Group column for clustered check.
#' @param target Character. Target variable.
#' @param allow_override Logical. Allow random CV despite dependencies.
#' @param ... Additional arguments passed to \code{caret::trainControl()}.
#'   Folds given as \code{index} are explicit and are not blocked; check them
#'   with \code{\link{cv_leakage_report}()}.
#'
#' @return A \code{trainControl} object.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("caret", quietly = TRUE)) {
#'   spatial_data <- data.frame(
#'     lon = runif(50), lat = runif(50), response = rnorm(50)
#'   )
#'   ctrl <- borg_trainControl(
#'     data = spatial_data,
#'     method = "cv",
#'     number = 5,
#'     coords = c("lon", "lat")
#'   )
#' }
#' }
#'
#' @export
borg_trainControl <- function(data,
                              method = "cv",
                              number = 10,
                              coords = NULL,
                              time = NULL,
                              groups = NULL,
                              target = NULL,
                              allow_override = FALSE,
                              ...) {

  if (!requireNamespace("caret", quietly = TRUE)) {
    stop("Package 'caret' required. Install with: install.packages('caret')")
  }

  # If no structure hints, return standard trainControl
  if (is.null(coords) && is.null(time) && is.null(groups)) {
    return(caret::trainControl(method = method, number = number, ...))
  }

  # Check for dependencies
  diagnosis <- borg_diagnose(
    data = data,
    coords = coords,
    time = time,
    groups = groups,
    target = target,
    verbose = FALSE
  )

  # Folds passed through `index` are explicit, so `method` draws nothing
  random_folds <- .is_random_resampling(method) && !"index" %in% ...names()
  if (random_folds &&
      diagnosis@dependency_type != "none" &&
      diagnosis@severity != "none") {

    if (!allow_override) {
      stop(sprintf(
        paste0(
          "BORG BLOCKED: %s dependency detected with method='%s'.\n",
          "Random resampling would inflate metrics by ~%.0f%%.\n\n",
          "Use borg_cv(data, ..., output = 'caret') to generate valid folds,\n",
          "then pass them via borg_trainControl(data, method = 'cv', index = folds)"
        ),
        diagnosis@dependency_type,
        method,
        diagnosis@inflation_estimate$auc_inflation * 100
      ))
    }

    warning(sprintf(
      "BORG WARNING: %s dependency detected. method='%s' may inflate metrics.",
      diagnosis@dependency_type, method
    ))
  }

  caret::trainControl(method = method, number = number, ...)
}


# ===========================================================================
# rsample-style constructors
# ===========================================================================

#' Spatial Block Cross-Validation (rsample-compatible)
#'
#' Creates spatial block CV folds that plug directly into
#' \code{tune::tune_grid()} and \code{tune::fit_resamples()}.
#'
#' @param data A data frame, \code{sf} object, or \code{terra::SpatVector}.
#' @param coords Character vector of length 2. Coordinate column names.
#' @param target Character. Target variable for autocorrelation diagnosis.
#' @param v Integer. Number of folds. Default: 5.
#' @param buffer Numeric. Optional spatial buffer distance for exclusion.
#' @param repeats Integer. Number of repeated fold sets. Default: 1.
#' @param ... Additional arguments passed to \code{\link{borg_cv}()}.
#'
#' @return A \code{borg_rset} object (subclass of \code{rset}) compatible
#'   with tidymodels.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rsample", quietly = TRUE)) {
#'   set.seed(42)
#'   d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
#'   folds <- borg_spatial_cv(d, coords = c("x", "y"), target = "z")
#' }
#' }
#'
#' @export
borg_spatial_cv <- function(data, coords, target = NULL, v = 5,
                             buffer = NULL, repeats = 1L, ...) {
  borg_cv(data, coords = coords, target = target, v = v,
          strategy = "spatial_block", buffer = buffer,
          repeats = repeats, output = "rsample", ...)
}


#' Temporal Block Cross-Validation (rsample-compatible)
#'
#' Creates temporal block CV folds that plug directly into
#' \code{tune::tune_grid()} and \code{tune::fit_resamples()}.
#'
#' @param data A data frame.
#' @param time Character. Time column name.
#' @param target Character. Target variable.
#' @param v Integer. Number of folds. Default: 5.
#' @param embargo Numeric. Time gap between train and test sets.
#' @param ... Additional arguments passed to \code{\link{borg_cv}()}.
#'
#' @return A \code{borg_rset} object (subclass of \code{rset}) compatible
#'   with tidymodels.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rsample", quietly = TRUE)) {
#'   d <- data.frame(time = 1:100, x = rnorm(100), y = cumsum(rnorm(100)))
#'   folds <- borg_temporal_cv(d, time = "time", target = "y")
#' }
#' }
#'
#' @export
borg_temporal_cv <- function(data, time, target = NULL, v = 5,
                              embargo = NULL, ...) {
  borg_cv(data, time = time, target = target, v = v,
          strategy = "temporal_block", embargo = embargo,
          output = "rsample", ...)
}


#' @export
print.borg_rset <- function(x, ...) {
  strategy <- attr(x, "borg_strategy") %||% "unknown"
  params <- attr(x, "borg_params")
  n_folds <- nrow(x)
  repeats <- params$repeats %||% 1L

  cat(sprintf("BORG %s cross-validation\n", strategy))
  if (repeats > 1L) {
    cat(sprintf("  %d folds x %d repeats = %d resamples\n",
                params$v, repeats, n_folds))
  } else {
    cat(sprintf("  %d folds, %d observations\n", n_folds, params$n))
  }
  if (!is.null(params$buffer)) {
    cat(sprintf("  Buffer: %.1f\n", params$buffer))
  }
  cat("\n")
  NextMethod()
}


# ===========================================================================
# Hook registration for automatic interception
# ===========================================================================

#' Register BORG Hooks
#'
#' Registers BORG validation hooks that automatically check data dependencies
#' when using common ML framework functions. This is an experimental feature.
#'
#' @param frameworks Character vector. Which frameworks to hook into.
#'   Options: "rsample", "caret", "mlr3". Default: all available.
#' @param action Character. What to do when dependencies detected:
#'   "error" (block), "warn" (warn but proceed), "message" (info only).
#'
#' @return Invisible NULL. Called for side effect.
#'
#' @details
#' This function uses R's trace mechanism to add BORG checks to
#' \code{rsample::vfold_cv()}, \code{caret::trainControl()} and
#' \code{mlr3::rsmp()}. The hooks are session-specific and do not persist.
#' They run when \code{options(borg.auto_check = TRUE)} is set and
#' \code{borg.check_data} holds the data, together with at least one of
#' \code{borg.check_coords}, \code{borg.check_time} and
#' \code{borg.check_groups}. For caret and mlr3 only random resampling
#' methods are checked.
#'
#' To remove hooks, use \code{borg_unregister_hooks()}.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rsample", quietly = TRUE)) {
#'   # Register hooks for rsample
#'   borg_register_hooks("rsample")
#'
#'   # Now vfold_cv() will check for dependencies
#'   spatial_data <- data.frame(
#'     lon = runif(50), lat = runif(50), response = rnorm(50)
#'   )
#'   old <- options(borg.auto_check = TRUE,
#'                  borg.check_data = spatial_data,
#'                  borg.check_coords = c("lon", "lat"))
#'
#'   # Remove hooks
#'   options(old)
#'   borg_unregister_hooks()
#' }
#' }
#'
#' @export
borg_register_hooks <- function(frameworks = c("rsample", "caret", "mlr3"),
                                action = c("error", "warn", "message")) {

  action <- match.arg(action)
  frameworks <- match.arg(frameworks, several.ok = TRUE)

  registered <- character(0)
  for (hook in .borg_hooks()[frameworks]) {
    if (!requireNamespace(hook$package, quietly = TRUE)) next
    suppressMessages(
      trace(hook$fun, .hook_tracer(hook$method_arg, action), print = FALSE,
            where = asNamespace(hook$package))
    )
    registered <- c(registered, paste0(hook$package, "::", hook$fun))
  }

  if (length(registered) > 0) {
    message("BORG hooks registered for: ", paste(registered, collapse = ", "))
    message("Use borg_unregister_hooks() to remove.")
  } else {
    message("No hooks registered. Required packages may not be installed.")
  }

  invisible(NULL)
}


#' Unregister BORG Hooks
#'
#' Removes BORG validation hooks from framework functions.
#'
#' @return Invisible NULL.
#'
#' @export
borg_unregister_hooks <- function() {
  for (hook in .borg_hooks()) {
    if (!requireNamespace(hook$package, quietly = TRUE)) next
    suppressMessages(try(
      untrace(hook$fun, where = asNamespace(hook$package)), silent = TRUE
    ))
  }

  message("BORG hooks removed.")
  invisible(NULL)
}


#' Framework functions that borg_register_hooks() traces
#'
#' \code{method_arg} names the argument holding the resampling method;
#' \code{NULL} means every call draws random folds.
#' @noRd
.borg_hooks <- function() {
  list(
    rsample = list(package = "rsample", fun = "vfold_cv", method_arg = NULL),
    caret = list(package = "caret", fun = "trainControl", method_arg = "method"),
    mlr3 = list(package = "mlr3", fun = "rsmp", method_arg = ".key")
  )
}


#' Tracer that diagnoses the data registered in options()
#' @noRd
.hook_tracer <- function(method_arg, action) {
  force(method_arg)
  signal <- switch(action,
    error = function(msg) stop(msg, call. = FALSE),
    warn = function(msg) warning(msg, call. = FALSE),
    message = function(msg) message(msg)
  )

  function() {
    data <- getOption("borg.check_data")
    if (!isTRUE(getOption("borg.auto_check")) || is.null(data)) return(invisible())

    if (!is.null(method_arg)) {
      method <- tryCatch(get(method_arg, envir = parent.frame()),
                         error = function(e) "")
      if (!.is_random_resampling(method)) return(invisible())
    }

    coords <- getOption("borg.check_coords")
    time <- getOption("borg.check_time")
    groups <- getOption("borg.check_groups")
    if (is.null(coords) && is.null(time) && is.null(groups)) return(invisible())

    diagnosis <- borg_diagnose(data, coords = coords, time = time,
                               groups = groups, verbose = FALSE)
    if (diagnosis@dependency_type != "none" && diagnosis@severity != "none") {
      signal(sprintf(
        "BORG: %s dependency detected. Consider using borg_cv() instead.",
        diagnosis@dependency_type
      ))
    }
    invisible()
  }
}


# ===========================================================================
# rsample wrappers (use modern tidyselect API for strata)
# ===========================================================================

#' Resolve strata for rsample functions
#'
#' rsample's strata argument uses tidyselect. Passing a bare string triggers
#' a deprecation warning. Use \code{all_of()} for string values.
#' @noRd
.resolve_strata <- function(strata) {
  if (is.null(strata)) NULL else tidyselect::all_of(strata)
}

#' @noRd
.rsample_vfold_cv <- function(data, v, repeats, strata, ...) {
  rsample::vfold_cv(data, v = v, repeats = repeats,
                    strata = .resolve_strata(strata), ...)
}

#' @noRd
.rsample_initial_split <- function(data, prop, strata, ...) {
  rsample::initial_split(data, prop = prop,
                         strata = .resolve_strata(strata), ...)
}
