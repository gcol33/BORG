test_that("the reported target is the response, not a coordinate", {
  for (type in c("spatial", "combined")) {
    sim <- borg_simulate(n = 80, type = type, n_predictors = 2)
    expect_equal(sim$coords, c("x", "y"))
    expect_equal(sim$target, "y.1")
    expect_true(all(unlist(sim$data[sim$coords]) >= 0 & unlist(sim$data[sim$coords]) <= 1))
    fit <- lm(y.1 ~ x1 + x2, sim$data)
    expect_gt(summary(fit)$r.squared, 0.05)
  }
  # The leaked feature is a noisy copy of the response
  expect_gt(cor(sim$data$leaked_feature, sim$data[[sim$target]]), 0.95)

  for (type in c("temporal", "target_leak", "preprocessing_leak", "independent")) {
    sim <- borg_simulate(n = 80, type = type)
    expect_equal(sim$target, "y")
    expect_true("y" %in% names(sim$data))
  }
})

test_that("autocorrelation = 0 gives spatially independent data", {
  neighbour_cor <- function(rho) {
    d <- borg_simulate(n = 400, type = "spatial", autocorrelation = rho)$data
    m <- as.matrix(dist(d[, c("x", "y")]))
    diag(m) <- Inf
    cor(d$x1, d$x1[apply(m, 1, which.min)])
  }
  expect_lt(abs(neighbour_cor(0)), 0.2)
  expect_gt(neighbour_cor(0.8), 0.6)
})

test_that("autocorrelation = 1 gives a usable time series", {
  sim <- borg_simulate(n = 50, type = "temporal", autocorrelation = 1)
  expect_equal(sim$true_r2, 0.3)
  expect_gt(sd(sim$data$y), 0)
})
