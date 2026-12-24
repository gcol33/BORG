# Fold generators on data with missing coordinates, few distinct locations,
# and raster or default environmental covariates.

na_coord_data <- function() {
  set.seed(1)
  d <- data.frame(x = runif(100, 0, 100), y = runif(100, 0, 100), z = rnorm(100))
  d$x[c(3, 50)] <- NA
  d$y[70] <- NA
  d
}

expect_partition <- function(folds, n) {
  test_idx <- unlist(lapply(folds, `[[`, "test"))
  expect_setequal(test_idx, seq_len(n))
  expect_equal(anyDuplicated(test_idx), 0L)
  for (f in folds) {
    expect_setequal(c(f$train, f$test), seq_len(n))
  }
}

test_that("grid strategies keep observations with missing coordinates", {
  d <- na_coord_data()
  for (strategy in c("checkerboard", "hexagonal", "spatial_block",
                     "spatial_plus")) {
    expect_warning(
      cv <- borg_cv(d, coords = c("x", "y"), target = "z",
                    strategy = strategy, block_size = 20),
      "3 observation\\(s\\) with missing coordinates",
      info = strategy
    )
    expect_partition(cv$folds, nrow(d))
  }
})

test_that("hexagonal cells are built from complete coordinates only", {
  d <- na_coord_data()
  cv <- suppressWarnings(borg_cv(d, coords = c("x", "y"), target = "z",
                                 strategy = "hexagonal", block_size = 20))
  meta <- attr(cv$folds, "hex_meta")
  expect_true(all(is.na(meta$cell_id[c(3, 50, 70)])))
  expect_false(anyNA(meta$cell_id[-c(3, 50, 70)]))
  expect_equal(meta$n_cells, length(unique(meta$cell_id[-c(3, 50, 70)])))
})

test_that("missing-coordinate assignment is reproducible under a seed", {
  d <- na_coord_data()
  for (strategy in c("checkerboard", "hexagonal")) {
    run <- function() suppressWarnings(
      borg_cv(d, coords = c("x", "y"), target = "z", strategy = strategy,
              block_size = 20, seed = 7)$folds
    )
    set.seed(1); a <- run()
    set.seed(2); b <- run()
    expect_identical(a, b, info = strategy)
  }
})

test_that("grid strategies stay silent on complete coordinates", {
  set.seed(3)
  d <- data.frame(x = runif(100, 0, 100), y = runif(100, 0, 100), z = rnorm(100))
  for (strategy in c("checkerboard", "hexagonal", "spatial_block")) {
    expect_no_warning(
      borg_cv(d, coords = c("x", "y"), target = "z", strategy = strategy,
              block_size = 20)
    )
  }
})

test_that("spatial_block caps the block count at the distinct locations", {
  set.seed(4)
  d <- data.frame(x = rep(1:7 * 10, length.out = 70),
                  y = rep(1:7 * 10, length.out = 70), z = rnorm(70))
  cv <- borg_cv(d, coords = c("x", "y"), target = "z",
                strategy = "spatial_block", block_size = 5)
  expect_length(cv$folds, 5)
  expect_partition(cv$folds, nrow(d))
  loc <- paste(d$x, d$y)
  for (f in cv$folds) {
    expect_length(f$test, length(f$test))
    expect_gt(length(f$test), 0)
    expect_length(intersect(loc[f$train], loc[f$test]), 0)
  }
})

test_that("blocking with fewer distinct locations than folds is a clear error", {
  set.seed(5)
  d <- data.frame(x = rep(c(1, 50, 90), length.out = 60),
                  y = rep(c(1, 50, 90), length.out = 60), z = rnorm(60))
  expect_error(
    borg_cv(d, coords = c("x", "y"), target = "z", strategy = "spatial_block"),
    "at least 5 distinct locations; found 3"
  )
  expect_error(
    borg_cv(d, coords = c("x", "y"), target = "z",
            strategy = "environmental_block", env = data.frame(e = d$x)),
    "at least 5 distinct environmental conditions; found 3"
  )
})

test_that("spatial_plus reads a SpatRaster env at the coordinates", {
  skip_if_not_installed("terra")
  set.seed(2)
  d <- data.frame(x = runif(120, 0, 100), y = runif(120, 0, 100))
  d$z <- rnorm(120)
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 100,
                   ymin = 0, ymax = 100, nlyrs = 2)
  terra::values(r) <- cbind(rep(1:10, 10), rnorm(100))
  extracted <- terra::extract(r, as.matrix(d[, c("x", "y")]))

  from_raster <- borg_cv(d, coords = c("x", "y"), target = "z",
                         strategy = "spatial_plus", env = r)
  from_table <- borg_cv(d, coords = c("x", "y"), target = "z",
                        strategy = "spatial_plus", env = extracted)
  without_env <- borg_cv(d[, c("x", "y")], coords = c("x", "y"),
                         strategy = "spatial_plus")
  expect_identical(from_raster$folds, from_table$folds)
  expect_false(identical(from_raster$folds, without_env$folds))
})

test_that("spatial_plus default env leaves out target, time and group columns", {
  set.seed(6)
  d <- data.frame(x = runif(120, 0, 100), y = runif(120, 0, 100),
                  e1 = rnorm(120), e2 = rnorm(120))
  d$z <- rnorm(120)
  d$t <- seq_len(120)
  d$g <- rep(1:12, each = 10)
  diag <- borg_diagnose(d, coords = c("x", "y"), target = "z")

  full <- borg_cv(d, diagnosis = diag, coords = c("x", "y"), target = "z",
                  time = "t", groups = "g", strategy = "spatial_plus")
  env_only <- borg_cv(d, diagnosis = diag, coords = c("x", "y"),
                      strategy = "spatial_plus", env = d[, c("e1", "e2")])
  expect_identical(full$folds, env_only$folds)

  d2 <- d
  d2$z <- d$z * 100 + d$x^2
  shifted <- borg_cv(d2, diagnosis = diag, coords = c("x", "y"), target = "z",
                     time = "t", groups = "g", strategy = "spatial_plus")
  expect_identical(full$folds, shifted$folds)
})

test_that("spatial_plus rejects env with the wrong number of rows", {
  set.seed(7)
  d <- data.frame(x = runif(60, 0, 100), y = runif(60, 0, 100), z = rnorm(60))
  expect_error(
    borg_cv(d, coords = c("x", "y"), target = "z", strategy = "spatial_plus",
            env = data.frame(e = rnorm(10))),
    "'env' has 10 rows but data has 60 rows"
  )
})

test_that("environmental_block reads a SpatRaster env at the coordinates", {
  skip_if_not_installed("terra")
  set.seed(8)
  d <- data.frame(x = runif(120, 0, 100), y = runif(120, 0, 100), z = rnorm(120))
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 100,
                   ymin = 0, ymax = 100, nlyrs = 2)
  terra::values(r) <- cbind(rep(1:10, 10), rnorm(100))
  extracted <- terra::extract(r, as.matrix(d[, c("x", "y")]))

  from_raster <- borg_cv(d, coords = c("x", "y"), target = "z",
                         strategy = "environmental_block", env = r)
  from_table <- borg_cv(d, coords = c("x", "y"), target = "z",
                        strategy = "environmental_block", env = extracted)
  expect_identical(from_raster$folds, from_table$folds)
  expect_partition(from_raster$folds, nrow(d))
})

test_that("a buffer ignores pairs with a missing coordinate", {
  d <- na_coord_data()
  missing <- c(3, 50, 70)
  for (strategy in c("checkerboard", "hexagonal", "spatial_block")) {
    cv <- suppressWarnings(
      borg_cv(d, coords = c("x", "y"), target = "z", strategy = strategy,
              block_size = 20, buffer = 5)
    )
    for (f in cv$folds) {
      expect_true(all(missing %in% c(f$train, f$test)), info = strategy)
      dm <- as.matrix(stats::dist(d[, c("x", "y")]))
      test_ok <- setdiff(f$test, missing)
      others <- setdiff(seq_len(nrow(d)), c(f$test, missing))
      near <- apply(dm[others, test_ok, drop = FALSE], 1, min) <= 5
      expect_setequal(setdiff(f$train, missing), others[!near])
    }
  }
})

test_that("spatial_block works when every complete location is one block", {
  d <- data.frame(x = c(1:5, rep(NA, 5)) * 10, y = c(1:5, rep(NA, 5)) * 10,
                  z = c(2, 5, 1, 4, 3, 6, 9, 7, 8, 10))
  cv <- suppressWarnings(borg_cv(d, coords = c("x", "y"), target = "z",
                                 strategy = "spatial_block"))
  expect_partition(cv$folds, nrow(d))
  for (f in cv$folds) expect_length(intersect(f$test, 1:5), 1)
})

test_that("spatial_plus keeps observations at one location in one fold", {
  set.seed(9)
  d <- data.frame(x = rep(1:7 * 10, length.out = 70),
                  y = rep(1:7 * 10, length.out = 70), e = rnorm(70),
                  z = rnorm(70))
  cv <- borg_cv(d, coords = c("x", "y"), target = "z",
                strategy = "spatial_plus")
  expect_partition(cv$folds, nrow(d))
  for (f in cv$folds) {
    expect_length(intersect(d$x[f$train], d$x[f$test]), 0)
  }
  expect_error(
    borg_cv(d[d$x <= 30, ], coords = c("x", "y"), target = "z",
            strategy = "spatial_plus"),
    "at least 5 distinct locations; found 3"
  )
})

test_that("spatial_plus leaves out time and group columns of the diagnosis", {
  set.seed(6)
  d <- data.frame(x = runif(120, 0, 100), y = runif(120, 0, 100),
                  e1 = rnorm(120), z = rnorm(120), t = seq_len(120),
                  g = rep(1:12, each = 10))
  diag <- borg_diagnose(d, coords = c("x", "y"), time = "t", groups = "g",
                        target = "z")
  default_env <- borg_cv(d, diagnosis = diag, target = "z",
                         strategy = "spatial_plus")
  given_env <- borg_cv(d, diagnosis = diag, strategy = "spatial_plus",
                       env = d["e1"])
  expect_identical(default_env$folds, given_env$folds)
})
