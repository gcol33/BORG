# ===========================================================================
# BORG Reporting Functions - S3 summary() methods and exports
# ===========================================================================

# ===========================================================================
# S3 summary() methods
# ===========================================================================

#' Summarize BORG Diagnosis
#'
#' Generate a methods section summary for publication from a BorgDiagnosis object.
#'
#' @param object A \code{BorgDiagnosis} object.
#' @param comparison Optional. A \code{borg_comparison} object from
#'   \code{borg_compare_cv()} to include empirical inflation estimates.
#' @param v Integer. Number of CV folds used. Default: 5.
#' @param style Character. Notation of p-values: \code{"apa"} (default) writes
#'   \code{p = .03} (no leading zero), \code{"nature"} and \code{"ecology"}
#'   write \code{P = 0.03}.
#' @param include_citation Logical. Include BORG package citation. Default: TRUE.
#' @param ... Additional arguments (currently unused).
#'
#' @return Character string with methods section text (invisibly). Also prints
#'   the text to the console.
#'
#' @examples
#' set.seed(42)
#' data <- data.frame(
#'   x = runif(100, 0, 100),
#'   y = runif(100, 0, 100),
#'   response = rnorm(100)
#' )
#' diagnosis <- borg_diagnose(data, coords = c("x", "y"), target = "response",
#'                            verbose = FALSE)
#' summary(diagnosis)
#'
#' @export
summary.BorgDiagnosis <- function(object,
                                   comparison = NULL,
                                   v = 5,
                                   style = c("apa", "nature", "ecology"),
                                   include_citation = TRUE,
                                   ...) {

  style <- match.arg(style)

  text <- generate_methods_text(
    diagnosis = object,
    comparison = comparison,
    v = v,
    style = style,
    include_citation = include_citation
  )

  cat("\n", text, "\n\n", sep = "")
  invisible(text)
}


#' Summarize BORG Result
#'
#' Generate a methods section summary for publication from a borg_result object.
#'
#' @param object A \code{borg_result} object from \code{borg()}.
#' @param comparison Optional. A \code{borg_comparison} object.
#' @param v Integer. Number of CV folds. Default: the number of folds per
#'   repeat in \code{object}.
#' @param style Character. Notation of p-values, see
#'   \code{\link{summary.BorgDiagnosis}}.
#' @param include_citation Logical. Include BORG citation.
#' @param ... Additional arguments (currently unused).
#'
#' @return Character string with methods text (invisibly).
#'
#' @examples
#' set.seed(42)
#' data <- data.frame(
#'   x = runif(100, 0, 100),
#'   y = runif(100, 0, 100),
#'   response = rnorm(100)
#' )
#' result <- borg(data, coords = c("x", "y"), target = "response")
#' summary(result)
#'
#' @export
summary.borg_result <- function(object,
                                 comparison = NULL,
                                 v = NULL,
                                 style = c("apa", "nature", "ecology"),
                                 include_citation = TRUE,
                                 ...) {

  if (is.null(object$diagnosis)) {
    cat("No diagnosis available in borg_result\n")
    return(invisible(NULL))
  }

  if (is.null(v)) {
    n_folds <- length(object$folds)
    v <- if (n_folds > 0) n_folds %/% (object$cv$params$repeats %||% 1L) else 5
  }

  text <- generate_methods_text(
    diagnosis = object$diagnosis,
    comparison = comparison,
    cv = object$cv,
    v = v,
    style = match.arg(style),
    include_citation = include_citation
  )

  cat("\n", text, "\n\n", sep = "")
  invisible(text)
}


#' Summarize BORG Risk Assessment
#'
#' Print a summary of detected risks.
#'
#' @param object A \code{BorgRisk} object from \code{borg_inspect()}.
#' @param ... Additional arguments (currently unused).
#'
#' @return The object invisibly.
#'
#' @examples
#' data <- data.frame(x = 1:100, y = 101:200)
#' risk <- borg_inspect(data, train_idx = 1:60, test_idx = 51:100)
#' summary(risk)
#'
#' @export
summary.BorgRisk <- function(object, ...) {
  risks <- object@risks
  n_risks <- length(risks)

  if (n_risks == 0) {
    cat("\nBORG Risk Assessment: OK\n")
    cat("No risks detected. Evaluation is valid.\n\n")
    return(invisible(object))
  }

  n_hard <- sum(vapply(risks, function(r) r$severity == "hard_violation", logical(1)))
  n_soft <- n_risks - n_hard

  cat("\nBORG Risk Assessment Summary\n")
  cat("============================\n")

  if (n_hard > 0) {
    cat(sprintf("Status: INVALID \u2014 Resistance is futile (%d hard violation%s)\n",
                n_hard, if (n_hard > 1) "s" else ""))
  } else {
    cat(sprintf("Status: VALID with warnings (%d soft risk%s)\n",
                n_soft, if (n_soft > 1) "s" else ""))
  }

  cat(sprintf("\nTotal risks: %d\n", n_risks))
  cat(sprintf("  Hard violations: %d\n", n_hard))
  cat(sprintf("  Soft inflation risks: %d\n\n", n_soft))

  cat("Details:\n")
  for (i in seq_along(risks)) {
    r <- risks[[i]]
    severity_symbol <- if (r$severity == "hard_violation") "[X]" else "[!]"
    cat(sprintf("  %s %s: %s\n", severity_symbol, r$type, r$description))
  }
  cat("\n")

  invisible(object)
}


#' Summarize BORG Cross-Validation
#'
#' @param object A \code{borg_cv} object from \code{\link{borg_cv}}.
#' @param ... Additional arguments (currently unused).
#'
#' @return A list with strategy, fold count, and fold size statistics (invisibly).
#'
#' @export
summary.borg_cv <- function(object, ...) {
  train_sizes <- vapply(object$folds, function(f) length(f$train), integer(1))
  test_sizes <- vapply(object$folds, function(f) length(f$test), integer(1))

  result <- list(
    strategy = object$strategy,
    n_folds = length(object$folds),
    n_obs = object$params$n,
    train_size = c(min = min(train_sizes), max = max(train_sizes),
                   mean = mean(train_sizes)),
    test_size = c(min = min(test_sizes), max = max(test_sizes),
                  mean = mean(test_sizes))
  )

  cat("BORG Cross-Validation Summary\n")
  cat("=============================\n\n")
  cat(sprintf("Strategy:     %s\n", result$strategy))
  cat(sprintf("Folds:        %d\n", result$n_folds))
  cat(sprintf("Observations: %d\n", result$n_obs))
  cat(sprintf("Train sizes:  %d - %d (mean: %.0f)\n",
              result$train_size["min"], result$train_size["max"],
              result$train_size["mean"]))
  cat(sprintf("Test sizes:   %d - %d (mean: %.0f)\n",
              result$test_size["min"], result$test_size["max"],
              result$test_size["mean"]))

  invisible(result)
}


#' Summarize BORG Pipeline Validation
#'
#' @param object A \code{borg_pipeline} object from \code{\link{borg_pipeline}}.
#' @param ... Additional arguments (currently unused).
#'
#' @return A list with per-stage risk counts (invisibly).
#'
#' @export
summary.borg_pipeline <- function(object, ...) {
  stage_summary <- lapply(names(object$stages), function(nm) {
    stage <- object$stages[[nm]]
    if (inherits(stage, "BorgRisk")) {
      list(stage = nm, n_hard = stage@n_hard, n_soft = stage@n_soft,
           valid = stage@is_valid)
    } else {
      list(stage = nm, n_hard = NA_integer_, n_soft = NA_integer_, valid = NA)
    }
  })

  cat("BORG Pipeline Validation Summary\n")
  cat("================================\n\n")
  cat(sprintf("Stages:  %d\n", object$n_stages))
  cat(sprintf("Status:  %s\n", if (object$overall@is_valid) "VALID" else "INVALID"))

  if (length(object$leaking_stages) > 0) {
    cat(sprintf("Leaking: %s\n", paste(object$leaking_stages, collapse = ", ")))
  }

  cat("\nPer-stage breakdown:\n")
  for (s in stage_summary) {
    if (!is.na(s$valid)) {
      status <- if (s$valid) "OK" else "LEAK"
      cat(sprintf("  %-20s [%s] %d hard, %d soft\n",
                  s$stage, status, s$n_hard, s$n_soft))
    }
  }

  invisible(stage_summary)
}


#' Summarize BORG Power Analysis
#'
#' @param object A \code{borg_power} object from \code{\link{borg_power}}.
#' @param ... Additional arguments (currently unused).
#'
#' @return A list with key power metrics (invisibly).
#'
#' @export
summary.borg_power <- function(object, ...) {
  result <- list(
    n_actual = object$n_actual,
    n_effective = object$n_effective,
    design_effect = object$design_effect,
    power_random = object$power_random,
    power_blocked = object$power_blocked,
    power_loss = object$power_loss,
    sufficient = object$sufficient
  )

  cat("BORG Power Analysis Summary\n")
  cat("===========================\n\n")
  cat(sprintf("N actual:     %d\n", result$n_actual))
  cat(sprintf("N effective:  %.0f\n", result$n_effective))
  cat(sprintf("Design effect: %.2f\n", result$design_effect))

  if (!is.na(result$power_loss)) {
    cat(sprintf("\nPower (random):  %.1f%%\n", result$power_random * 100))
    cat(sprintf("Power (blocked): %.1f%%\n", result$power_blocked * 100))
    cat(sprintf("Power loss:      %.1f%%\n", result$power_loss * 100))
  }

  cat(sprintf("\nSufficient: %s\n", if (result$sufficient) "YES" else "NO"))

  invisible(result)
}


# ===========================================================================
# Exported functions
# ===========================================================================

#' Create Validation Certificate
#'
#' Generate a structured validation certificate documenting the BORG analysis
#' for reproducibility and audit trails.
#'
#' @param diagnosis A \code{BorgDiagnosis} object.
#' @param data The data frame that was analyzed.
#' @param comparison Optional. A \code{borg_comparison} object with empirical
#'   inflation estimates.
#' @param cv Optional. A \code{borg_cv} object with the CV folds used.
#'
#' @return A \code{borg_certificate} object containing:
#' \itemize{
#'   \item \code{meta}: Package version, R version, timestamp and
#'     \code{validation_passed}: \code{TRUE} when the CV respects the diagnosed
#'     dependency (or none was found), \code{FALSE} when \code{cv} uses random
#'     folds despite a dependency, \code{NA} when a dependency was found and no
#'     \code{cv} was supplied
#'   \item \code{data}: Data characteristics and MD5 hash of the data
#'   \item \code{diagnosis}: Dependency type, severity, recommended CV
#'   \item \code{cv_strategy}: CV type and fold count of \code{cv}, or the
#'     recommended type when \code{cv} is not supplied
#'   \item \code{inflation}: Theoretical and empirical estimates
#' }
#'
#' @examples
#' set.seed(42)
#' data <- data.frame(
#'   x = runif(100, 0, 100),
#'   y = runif(100, 0, 100),
#'   response = rnorm(100)
#' )
#' diagnosis <- borg_diagnose(data, coords = c("x", "y"), target = "response",
#'                            verbose = FALSE)
#' cert <- borg_certificate(diagnosis, data)
#' print(cert)
#'
#' @seealso \code{\link{borg_export}} for writing certificates to file.
#'
#' @export
borg_certificate <- function(diagnosis, data, comparison = NULL, cv = NULL) {

  if (!inherits(diagnosis, "BorgDiagnosis")) {
    stop("'diagnosis' must be a BorgDiagnosis object")
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data frame")
  }

  cv_type <- if (is.null(cv)) diagnosis@recommended_cv else cv$strategy
  validation_passed <- if (diagnosis@recommended_cv == "random") {
    TRUE
  } else if (is.null(cv)) {
    NA
  } else {
    cv_type != "random"
  }

  # Build certificate structure
  cert <- list(
    # Metadata
    meta = list(
      borg_version = as.character(utils::packageVersion("BORG")),
      r_version = paste(R.version$major, R.version$minor, sep = "."),
      timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      validation_passed = validation_passed
    ),

    # Data characteristics
    data = list(
      n_observations = nrow(data),
      n_features = ncol(data),
      feature_names = names(data),
      data_hash = paste0("md5:", .hash_object(data))
    ),

    # Diagnosis results
    diagnosis = list(
      dependency_type = diagnosis@dependency_type,
      severity = diagnosis@severity,
      recommended_cv = diagnosis@recommended_cv,
      spatial = if (length(diagnosis@spatial) > 0) diagnosis@spatial else NULL,
      temporal = if (length(diagnosis@temporal) > 0) diagnosis@temporal else NULL,
      clustered = if (length(diagnosis@clustered) > 0) diagnosis@clustered else NULL
    ),

    # CV strategy
    cv_strategy = list(
      type = cv_type,
      n_folds = if (!is.null(cv)) length(cv$folds) else NA_integer_
    ),

    # Inflation estimates
    inflation = list(
      theoretical = diagnosis@inflation_estimate,
      empirical = if (!is.null(comparison)) {
        list(
          estimate = comparison$inflation$estimate,
          direction = comparison$inflation$direction,
          metric = comparison$inflation$metric,
          p_value = comparison$p_value,
          n_repeats = comparison$repeats
        )
      } else NULL
    )
  )

  class(cert) <- c("borg_certificate", "list")
  cert
}


#' Export Validation Certificate
#'
#' Write a BORG validation certificate to a YAML or JSON file for
#' machine-readable documentation.
#'
#' @param diagnosis A \code{BorgDiagnosis} object.
#' @param data The data frame that was analyzed.
#' @param file Character. Output file path. Extension determines format
#'   (.yaml/.yml for YAML, .json for JSON).
#' @param comparison Optional. A \code{borg_comparison} object.
#' @param cv Optional. A \code{borg_cv} object.
#'
#' @return Invisibly returns the certificate object.
#'
#' @examples
#' \donttest{
#' spatial_data <- data.frame(
#'   x = runif(100), y = runif(100), response = rnorm(100)
#' )
#' diagnosis <- borg_diagnose(spatial_data, coords = c("x", "y"), target = "response")
#' borg_export(diagnosis, spatial_data, file.path(tempdir(), "validation.yaml"))
#' borg_export(diagnosis, spatial_data, file.path(tempdir(), "validation.json"))
#' }
#'
#' @seealso \code{\link{borg_certificate}} for creating certificates.
#'
#' @export
borg_export <- function(diagnosis, data, file, comparison = NULL, cv = NULL) {

  if (missing(file) || is.null(file)) {
    stop("'file' is required")
  }

  cert <- borg_certificate(diagnosis, data, comparison, cv)

  # Determine format from extension
  ext <- tolower(tools::file_ext(file))

  if (ext %in% c("yaml", "yml")) {
    write_yaml_simple(cert, file)
  } else if (ext == "json") {
    write_json_simple(cert, file)
  } else {
    stop("Unsupported file format. Use .yaml, .yml, or .json")
  }

  invisible(cert)
}


# ===========================================================================
# Print method for borg_certificate
# ===========================================================================

#' @export
print.borg_certificate <- function(x, ...) {
  cat("BORG Validation Certificate\n")
  cat("===========================\n\n")

  cat(sprintf("Generated: %s\n", x$meta$timestamp))
  cat(sprintf("BORG version: %s\n", x$meta$borg_version))
  cat(sprintf("Validation: %s\n\n",
              if (is.na(x$meta$validation_passed)) "NOT ASSESSED (no CV supplied)"
              else if (x$meta$validation_passed) "PASSED" else "FAILED"))

  cat("Data Characteristics:\n")
  cat(sprintf("  Observations: %d\n", x$data$n_observations))
  cat(sprintf("  Features: %d\n", x$data$n_features))
  cat(sprintf("  Hash: %s\n\n", x$data$data_hash))

  cat("Dependency Diagnosis:\n")
  cat(sprintf("  Type: %s\n", toupper(x$diagnosis$dependency_type)))
  cat(sprintf("  Severity: %s\n", x$diagnosis$severity))
  cat(sprintf("  Recommended CV: %s\n", x$diagnosis$recommended_cv))

  if (!is.null(x$diagnosis$spatial) && length(x$diagnosis$spatial) > 0) {
    cat("\n  Spatial Analysis:\n")
    if (!is.null(x$diagnosis$spatial$morans_i)) {
      cat(sprintf("    Moran's I: %.3f (p = %.4g)\n",
                  x$diagnosis$spatial$morans_i,
                  x$diagnosis$spatial$morans_p))
    }
    if (!is.na(x$diagnosis$spatial$range_estimate %||% NA)) {
      cat(sprintf("    Range: %.1f\n", x$diagnosis$spatial$range_estimate))
    }
  }

  if (!is.null(x$diagnosis$temporal) && length(x$diagnosis$temporal) > 0) {
    cat("\n  Temporal Analysis:\n")
    if (!is.null(x$diagnosis$temporal$acf_lag1)) {
      cat(sprintf("    Lag-1 ACF: %.3f\n", x$diagnosis$temporal$acf_lag1))
    }
    if (!is.null(x$diagnosis$temporal$ljung_box_p)) {
      cat(sprintf("    Ljung-Box p: %.4g\n", x$diagnosis$temporal$ljung_box_p))
    }
  }

  if (!is.null(x$diagnosis$clustered) && length(x$diagnosis$clustered) > 0) {
    cat("\n  Clustered Analysis:\n")
    if (!is.null(x$diagnosis$clustered$icc)) {
      cat(sprintf("    ICC: %.3f\n", x$diagnosis$clustered$icc))
    }
    if (!is.null(x$diagnosis$clustered$design_effect)) {
      cat(sprintf("    Design Effect: %.1f\n", x$diagnosis$clustered$design_effect))
    }
  }

  cat("\n")

  if (!is.null(x$inflation$empirical)) {
    cat("Empirical Inflation Estimate:\n")
    emp <- x$inflation$empirical
    cat(sprintf("  %s %s by %.1f%%\n",
                toupper(emp$metric), emp$direction,
                abs(emp$estimate) * 100))
    cat(sprintf("  p-value: %.4g (%d repeats)\n",
                emp$p_value, emp$n_repeats))
  } else if (!is.null(x$inflation$theoretical$auc_inflation) &&
             !is.na(x$inflation$theoretical$auc_inflation)) {
    cat("Theoretical Inflation Estimate:\n")
    cat(sprintf("  ~%.0f%% AUC inflation avoided\n",
                x$inflation$theoretical$auc_inflation * 100))
  }

  invisible(x)
}


# ===========================================================================
# Internal helper functions
# ===========================================================================

#' @noRd
generate_methods_text <- function(diagnosis,
                                  comparison = NULL,
                                  cv = NULL,
                                  v = 5,
                                  style = "apa",
                                  include_citation = TRUE) {

  # Build text components
  parts <- list()

  # ===========================================================================
  # CV strategy description
  # ===========================================================================

  strategy <- cv$strategy %||% diagnosis@recommended_cv
  strategy_text <- switch(strategy,
    "spatial_block" = sprintf(
      "spatial block cross-validation (k = %d folds)", v
    ),
    "temporal_block" = sprintf(
      "temporal block cross-validation (k = %d folds) with chronological ordering", v
    ),
    "group_fold" = sprintf(
      "leave-group-out cross-validation (k = %d folds)", v
    ),
    "spatial_temporal" = sprintf(
      "spatio-temporal block cross-validation (k = %d folds)", v
    ),
    "spatial_group" = sprintf(
      "spatial block cross-validation with whole groups per fold (k = %d folds)", v
    ),
    "temporal_group" = sprintf(
      "temporal block cross-validation with whole groups per fold (k = %d folds)", v
    ),
    "random" = sprintf(
      "random k-fold cross-validation (k = %d)", v
    ),
    sprintf("%s cross-validation (k = %d folds)", gsub("_", " ", strategy), v)
  )

  parts$strategy <- sprintf("Model performance was evaluated using %s", strategy_text)

  # ===========================================================================
  # Dependency justification
  # ===========================================================================

  if (diagnosis@dependency_type == "spatial") {
    spatial <- diagnosis@spatial
    if (!is.null(spatial$morans_i) && !is.na(spatial$morans_i)) {
      parts$dependency <- sprintf(
        "Spatial autocorrelation was detected in the data (Moran's I = %.2f, %s)",
        spatial$morans_i,
        format_p_value(spatial$morans_p, style)
      )
      if (!is.na(spatial$range_estimate %||% NA)) {
        parts$dependency <- paste0(
          parts$dependency,
          sprintf(" with an estimated autocorrelation range of %.1f units", spatial$range_estimate)
        )
      }
    } else {
      parts$dependency <- "Spatial autocorrelation was detected in the data"
    }

  } else if (diagnosis@dependency_type == "temporal") {
    temporal <- diagnosis@temporal
    if (!is.null(temporal$acf_lag1) && !is.na(temporal$acf_lag1)) {
      parts$dependency <- sprintf(
        "Temporal autocorrelation was detected (lag-1 ACF = %.2f",
        temporal$acf_lag1
      )
      if (!is.null(temporal$ljung_box_p) && !is.na(temporal$ljung_box_p)) {
        parts$dependency <- paste0(
          parts$dependency,
          sprintf(", Ljung-Box %s)", format_p_value(temporal$ljung_box_p, style))
        )
      } else {
        parts$dependency <- paste0(parts$dependency, ")")
      }
    } else {
      parts$dependency <- "Temporal autocorrelation was detected in the data"
    }

  } else if (diagnosis@dependency_type == "clustered") {
    clustered <- diagnosis@clustered
    if (!is.null(clustered$icc) && !is.na(clustered$icc)) {
      parts$dependency <- sprintf(
        "Clustered data structure was identified with an intraclass correlation (ICC) of %.2f",
        clustered$icc
      )
      if (!is.null(clustered$design_effect) && !is.na(clustered$design_effect)) {
        parts$dependency <- paste0(
          parts$dependency,
          sprintf(" (design effect = %.1f)", clustered$design_effect)
        )
      }
    } else {
      parts$dependency <- "Clustered data structure was identified"
    }

  } else if (diagnosis@dependency_type == "mixed") {
    parts$dependency <- "Multiple dependency structures were detected (spatial, temporal, and/or clustered)"

  } else {
    parts$dependency <- NULL
  }

  # ===========================================================================
  # Inflation estimate
  # ===========================================================================

  if (!is.null(comparison) && inherits(comparison, "borg_comparison")) {
    # Use empirical comparison
    inf <- comparison$inflation
    sig_text <- if (nzchar(.p_stars(comparison$p_value))) "significantly " else ""
    parts$inflation <- sprintf(
      "Empirical comparison showed that random cross-validation %s%s %s estimates by %.1f%% (paired t-test, %s, n = %d repeats)",
      sig_text, inf$direction, inf$metric,
      abs(inf$estimate) * 100,
      format_p_value(comparison$p_value, style),
      comparison$repeats
    )

  } else if (!is.null(diagnosis@inflation_estimate$auc_inflation) &&
             !is.na(diagnosis@inflation_estimate$auc_inflation)) {
    # Use theoretical estimate
    inf_pct <- diagnosis@inflation_estimate$auc_inflation * 100
    if (inf_pct > 5) {
      parts$inflation <- sprintf(
        "Random cross-validation was avoided as it would be expected to inflate performance estimates by approximately %.0f%%",
        inf_pct
      )
    }
  }

  # ===========================================================================
  # Citation
  # ===========================================================================

  if (include_citation) {
    borg_version <- utils::packageVersion("BORG")
    parts$citation <- sprintf(
      "Cross-validation strategy was determined using the BORG package (version %s) for R",
      borg_version
    )
  }

  # ===========================================================================
  # Assemble text
  # ===========================================================================

  # Order: strategy, dependency justification, inflation, citation
  text_parts <- c()

  if (!is.null(parts$dependency)) {
    text_parts <- c(text_parts, paste0(parts$dependency, "."))
  }

  text_parts <- c(text_parts, paste0(parts$strategy, "."))

  if (!is.null(parts$inflation)) {
    text_parts <- c(text_parts, paste0(parts$inflation, "."))
  }

  if (!is.null(parts$citation)) {
    text_parts <- c(text_parts, paste0(parts$citation, "."))
  }

  # Join with appropriate spacing
  paste(text_parts, collapse = " ")
}


#' P-value with its symbol in the notation of a journal style
#' @noRd
format_p_value <- function(p, style = "apa") {
  symbol <- if (style == "apa") "p" else "P"
  if (is.null(p) || is.na(p)) return(paste(symbol, "= NA"))
  value <- if (p < 0.001) {
    "< 0.001"
  } else if (p < 0.01) {
    sprintf("= %.3f", p)
  } else {
    sprintf("= %.2f", p)
  }
  if (style == "apa") value <- sub(" 0.", " .", value, fixed = TRUE)
  paste(symbol, value)
}


#' MD5 hash of an R object
#'
#' The first 14 bytes of the serialization hold the format and R version and
#' are left out, so the hash depends on the content alone.
#' @noRd
.hash_object <- function(x) {
  file <- tempfile("borg_hash_")
  on.exit(unlink(file))
  writeBin(serialize(x, NULL, version = 2)[-seq_len(14)], file)
  unname(tools::md5sum(file))
}


#' Scalars as JSON literals, which are also valid YAML
#'
#' Missing and non-finite numbers become \code{null}; everything that is
#' neither logical nor numeric becomes a quoted, escaped string.
#' @noRd
.json_scalars <- function(x) {
  if (is.logical(x)) {
    out <- tolower(as.character(x))
  } else if (is.numeric(x) && !is.object(x)) {
    out <- vapply(x, format, character(1), digits = 15, trim = TRUE)
    out[!is.finite(x)] <- NA
  } else {
    out <- as.character(x)
    missing <- is.na(out)
    escapes <- c("\\" = "\\\\", "\"" = "\\\"", "\n" = "\\n",
                 "\r" = "\\r", "\t" = "\\t")
    for (char in names(escapes)) {
      out <- gsub(char, escapes[[char]], out, fixed = TRUE)
    }
    out <- paste0("\"", out, "\"")
    out[missing] <- NA
  }
  out[is.na(out)] <- "null"
  unname(out)
}


#' @noRd
write_yaml_simple <- function(x, file) {
  writeLines(enc2utf8(yaml_serialize(x)), file, useBytes = TRUE)
}


#' @noRd
yaml_serialize <- function(x, indent = 0) {
  prefix <- strrep("  ", indent)
  lines <- character(0)

  for (name in names(x)) {
    value <- x[[name]]
    key <- if (grepl("^[A-Za-z_][A-Za-z0-9_]*$", name)) name else .json_scalars(name)
    head <- paste0(prefix, key, ":")

    if (is.null(value)) next
    lines <- c(lines, if (is.list(value) && length(value) > 0) {
      c(head, yaml_serialize(value, indent + 1))
    } else if (is.list(value)) {
      paste(head, "{}")
    } else if (length(value) == 0) {
      paste(head, "[]")
    } else if (length(value) == 1) {
      paste(head, .json_scalars(value))
    } else {
      c(head, paste0(prefix, "  - ", .json_scalars(value)))
    })
  }

  lines
}


#' @noRd
write_json_simple <- function(x, file) {
  writeLines(enc2utf8(json_serialize(x)), file, useBytes = TRUE)
}


#' @noRd
json_serialize <- function(x, indent = 0) {
  prefix <- strrep("  ", indent)

  if (is.null(x)) return("null")

  if (is.list(x)) {
    if (length(x) == 0) return("{}")
    parts <- vapply(names(x), function(name) {
      sprintf("%s  %s: %s", prefix, .json_scalars(name),
              json_serialize(x[[name]], indent + 1))
    }, character(1))
    return(paste0("{\n", paste(parts, collapse = ",\n"), "\n", prefix, "}"))
  }

  if (length(x) == 1) return(.json_scalars(x))
  paste0("[", paste(.json_scalars(x), collapse = ", "), "]")
}
