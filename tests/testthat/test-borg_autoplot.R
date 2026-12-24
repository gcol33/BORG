# Tests for autoplot() methods (R/borg_autoplot.R)

test_that("autoplot.BorgRisk returns ggplot for valid result", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(x = 1:100, y = 101:200)
  result <- borg_inspect(data, train_idx = 1:70, test_idx = 71:100)
  p <- ggplot2::autoplot(result)

  expect_s3_class(p, "gg")
})

test_that("autoplot.BorgRisk returns ggplot for risky result", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(x = 1:100, y = 101:200)
  result <- borg_inspect(data, train_idx = 1:60, test_idx = 51:100)
  p <- ggplot2::autoplot(result)

  expect_s3_class(p, "gg")
})

test_that("autoplot.borg_result returns ggplot for split type", {
  skip_if_not_installed("ggplot2")

  set.seed(42)
  d <- data.frame(
    site = rep(1:20, each = 10),
    value = rep(rnorm(20), each = 10) + rnorm(200, sd = 0.5)
  )
  result <- borg(d, groups = "site", target = "value")
  p <- ggplot2::autoplot(result)

  expect_s3_class(p, "gg")
})

test_that("autoplot.borg_result spatial works with data.frame", {
  skip_if_not_installed("ggplot2")

  set.seed(42)
  d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
  result <- borg(d, coords = c("x", "y"), target = "z")
  p <- ggplot2::autoplot(result, type = "spatial", data = d,
                          coords = c("x", "y"))

  expect_s3_class(p, "gg")
})

test_that("autoplot.borg_cv returns ggplot for sizes", {
  skip_if_not_installed("ggplot2")

  set.seed(42)
  d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
  cv <- borg_cv(d, coords = c("x", "y"), target = "z")
  p <- ggplot2::autoplot(cv, type = "sizes")

  expect_s3_class(p, "gg")
})

test_that("autoplot.borg_cv returns ggplot for folds tile", {
  skip_if_not_installed("ggplot2")

  set.seed(42)
  d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
  cv <- borg_cv(d, coords = c("x", "y"), target = "z")
  p <- ggplot2::autoplot(cv, type = "folds")

  expect_s3_class(p, "gg")
})

test_that("autoplot.borg_cv spatial works with coords", {
  skip_if_not_installed("ggplot2")

  set.seed(42)
  d <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
  cv <- borg_cv(d, coords = c("x", "y"), target = "z")
  p <- ggplot2::autoplot(cv, type = "spatial", data = d,
                          coords = c("x", "y"))

  expect_s3_class(p, "gg")
})

test_that("autoplot.BorgDiagnosis returns ggplot", {
  skip_if_not_installed("ggplot2")

  set.seed(42)
  d <- data.frame(
    site = rep(1:20, each = 10),
    value = rep(rnorm(20, sd = 2), each = 10) + rnorm(200, sd = 0.5)
  )
  diag <- borg_diagnose(d, groups = "site", target = "value")
  p <- ggplot2::autoplot(diag)

  expect_s3_class(p, "gg")
})


test_that("autoplot() shows several risks of one type, hard violations first", {
  skip_if_not_installed("ggplot2")
  risks <- c(
    rep(list(.new_risk("proxy", "soft_inflation", "a")), 3),
    list(.new_risk("overlap", "hard_violation", "b"))
  )
  risk <- .make_borg_risk(risks, 1:2, 3:4, call = quote(borg()))
  p <- ggplot2::autoplot(risk, max_risks = 2)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_equal(p$data$type, c("overlap", "proxy"))
})

test_that("a dependency without a strength estimate is not shown as none", {
  skip_if_not_installed("ggplot2")
  d <- data.frame(g = rep(1:2, 50), y = rnorm(100))
  p <- ggplot2::autoplot(borg_diagnose(d, groups = "g", target = "y"))
  expect_match(p$labels$title, "CLUSTERED")
})

test_that("spatial fold plots accept missing coordinates and order the folds", {
  skip_if_not_installed("ggplot2")
  set.seed(1)
  d <- data.frame(lon = c(NA, runif(119)), lat = runif(120))
  folds <- lapply(split(1:120, rep(1:12, 10)), function(i) {
    list(train = setdiff(1:120, i), test = i)
  })
  p <- autoplot_spatial_faceted(unname(folds), d, c("lon", "lat"))
  expect_equal(levels(p$layers[[length(p$layers)]]$data$fold), sprintf("Fold %d", 1:12))
  expect_no_error(suppressWarnings(plot_spatial_internal(d$lon, d$lat, 1:60, 61:120)))
})

test_that("the paired plot shades the side where random CV looks better", {
  skip_if_not_installed("ggplot2")
  comparison <- function(metric) structure(list(
    random_cv = data.frame(cv_type = "random", metric_value = c(1, 1.2)),
    blocked_cv = data.frame(cv_type = "blocked", metric_value = c(2, 2.1)),
    inflation = list(metric = metric, estimate = 0.4), p_value = 0.01
  ), class = "borg_comparison")
  corner <- function(metric) {
    layers <- ggplot2::autoplot(comparison(metric), type = "paired")$layers
    polygon <- Filter(function(l) inherits(l$geom, "GeomPolygon"), layers)[[1]]
    polygon$data[3, ]
  }
  expect_lt(corner("rmse")$x, corner("rmse")$y)
  expect_gt(corner("rsq")$x, corner("rsq")$y)
})
