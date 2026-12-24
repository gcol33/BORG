# ===========================================================================
# borg_thin() — Spatial thinning to reduce clustering bias
# ===========================================================================

#' Spatially Thin Occurrence Data
#'
#' Reduces spatial clustering by ensuring a minimum distance between all
#' retained observations. Uses iterative nearest-neighbor removal: at each
#' step, the point with the smallest nearest-neighbor distance is removed
#' until all pairwise distances exceed \code{min_dist}.
#'
#' @param data A data frame, \code{sf} object, or \code{terra::SpatVector}.
#' @param coords Character vector of length 2. Coordinate column names.
#'   Required for data frames; ignored for sf/SpatVector.
#' @param min_dist Numeric. Minimum distance between retained points, in the
#'   units of the distances (see Details): metres when the coordinate
#'   reference system is geographic (lon/lat), coordinate units otherwise.
#'   If \code{NULL}, uses twice the first quartile of the nearest-neighbor
#'   distances as a default.
#' @param verbose Logical. Print thinning progress. Default: FALSE.
#' @param crs Optional coordinate reference system of the \code{coords}
#'   columns of a data frame (an \code{sf} CRS, EPSG code, or PROJ string),
#'   e.g. \code{4326} for lon/lat in degrees. Ignored for sf/SpatVector
#'   inputs, which carry their own.
#'
#' @return The input data filtered to retained rows. Has attribute
#'   \code{"thinned_idx"} with the original row indices of kept observations,
#'   and \code{"n_removed"} with the count of removed points.
#'
#' @details
#' Spatial thinning is standard practice in species distribution modelling
#' to reduce sampling bias. Clustered occurrences inflate apparent model
#' performance and bias spatial CV fold sizes.
#'
#' Distances depend on the coordinate reference system, which is read from
#' an sf/SpatVector input and given by \code{crs} for a data frame:
#' \itemize{
#'   \item Geographic (lon/lat): great-circle distances from the Haversine
#'     formula, in metres. \code{coords} is then \code{c(lon, lat)}.
#'   \item Projected, or none: Euclidean distances in coordinate units. A
#'     data frame of lon/lat columns without \code{crs} is therefore thinned
#'     in degrees.
#' }
#'
#' Coordinates must be complete; rows with a missing coordinate are an
#' error. The default \code{min_dist} is estimated from the nearest-neighbor
#' distances and needs at least three points; fewer are returned unthinned
#' unless \code{min_dist} is given.
#'
#' @examples
#' # Thin clustered points to 1-unit minimum spacing
#' set.seed(42)
#' d <- data.frame(
#'   x = c(rnorm(50, 0, 1), rnorm(50, 10, 1)),
#'   y = c(rnorm(50, 0, 1), rnorm(50, 10, 1)),
#'   species = "A"
#' )
#' d_thin <- borg_thin(d, coords = c("x", "y"), min_dist = 1)
#' nrow(d_thin)  # fewer rows
#'
#' @export
borg_thin <- function(data, coords = NULL, min_dist = NULL, verbose = FALSE,
                      crs = NULL) {

  if (inherits(data, "SpatVector") || inherits(data, "sf")) {
    coord_info <- extract_coords(data)
    crs <- coord_info$crs
  } else {
    coord_info <- extract_coords(data, coords)
  }

  x <- coord_info$x
  y <- coord_info$y
  n <- length(x)

  missing_xy <- is.na(x) | is.na(y)
  if (any(missing_xy)) {
    stop(sprintf(
      "%d of %d rows have missing coordinates; remove them before thinning.",
      sum(missing_xy), n
    ))
  }
  if (!is.null(min_dist) &&
      !(is.numeric(min_dist) && length(min_dist) == 1 && !is.na(min_dist) &&
        min_dist >= 0)) {
    stop("'min_dist' must be a single non-negative number or NULL")
  }

  keep <- rep(TRUE, n)
  enough_points <- if (is.null(min_dist)) n >= 3 else n >= 2

  if (enough_points) {
    dist_mat <- compute_distance_matrix_geo(x, y, crs = crs)
    diag(dist_mat) <- Inf  # exclude self

    if (is.null(min_dist)) {
      nn_dists <- apply(dist_mat, 1, min)
      min_dist <- unname(stats::quantile(nn_dists, 0.25)) * 2
      if (verbose) message(sprintf("Auto min_dist: %.2f", min_dist))
    }

    # Iterative nearest-neighbor thinning
    repeat {
      active <- which(keep)
      if (length(active) < 2) break

      # Nearest-neighbor distances among the points still kept
      sub_mat <- dist_mat[active, active, drop = FALSE]
      nn_dists <- apply(sub_mat, 1, min)

      if (min(nn_dists) >= min_dist) break

      # Remove the point with the smallest nearest-neighbor distance; of the
      # two points of the closest pair, the one earlier in the data.
      keep[active[which.min(nn_dists)]] <- FALSE
    }
  }

  n_removed <- sum(!keep)
  kept_idx <- which(keep)

  if (verbose && enough_points) {
    message(sprintf("Thinned: %d -> %d points (%d removed, min_dist = %.2f)",
                     n, length(kept_idx), n_removed, min_dist))
  }

  # Filter data
  if (inherits(data, "SpatVector")) {
    result <- data[kept_idx, ]
  } else {
    result <- data[kept_idx, , drop = FALSE]
    rownames(result) <- NULL
  }

  attr(result, "thinned_idx") <- kept_idx
  attr(result, "n_removed") <- n_removed

  result
}
