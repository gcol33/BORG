# ===========================================================================
# Tests for borg_power()
# ===========================================================================

test_that("borg_power returns correct structure", {
  set.seed(42)
  data <- data.frame(
    site = rep(1:20, each = 10),
    value = rep(rnorm(20, sd = 2), each = 10) + rnorm(200, sd = 0.5)
  )

  result <- borg_power(data, groups = "site", target = "value")

  expect_s3_class(result, "borg_power")
  expect_true(is.numeric(result$n_actual))
  expect_true(is.numeric(result$n_effective))
  expect_true(is.numeric(result$design_effect))
  expect_true(is.numeric(result$min_detectable_effect))
  expect_true(is.logical(result$sufficient))
  expect_true(is.character(result$recommendation))
  expect_s4_class(result$diagnosis, "BorgDiagnosis")
})


test_that("borg_power detects power loss from clustering", {
  set.seed(42)
  data <- data.frame(
    site = rep(1:10, each = 20),
    value = rep(rnorm(10, sd = 5), each = 20) + rnorm(200, sd = 0.5)
  )

  result <- borg_power(data, groups = "site", target = "value")

  # With strong clustering, DEFF > 1 and n_effective < n_actual
  expect_gt(result$design_effect, 1)
  expect_lt(result$n_effective, result$n_actual)
  # MDE should be larger with blocking
  expect_gt(result$min_detectable_effect, result$min_detectable_effect_random)
})


test_that("borg_power with no dependencies returns DEFF ~1", {
  set.seed(42)
  data <- data.frame(
    x = rnorm(200),
    y = rnorm(200)
  )

  result <- borg_power(data, target = "y")

  expect_lte(result$design_effect, 1.1)
  expect_gte(result$n_effective, result$n_actual * 0.9)
})


test_that("borg_power accepts pre-computed diagnosis", {
  set.seed(42)
  data <- data.frame(
    site = rep(1:20, each = 10),
    value = rep(rnorm(20, sd = 2), each = 10) + rnorm(200, sd = 0.5)
  )

  diag <- borg_diagnose(data, groups = "site", target = "value")
  result <- borg_power(data, diagnosis = diag)

  expect_s3_class(result, "borg_power")
  expect_identical(result$diagnosis, diag)
})


test_that("borg_power computes power with effect_size", {
  set.seed(42)
  data <- data.frame(
    site = rep(1:20, each = 10),
    value = rep(rnorm(20, sd = 2), each = 10) + rnorm(200, sd = 0.5)
  )

  result <- borg_power(data, groups = "site", target = "value",
                        effect_size = 0.5)

  expect_false(is.na(result$power_loss))
  expect_gte(result$power_random, result$power_blocked)
})


test_that("borg_power prints without error", {
  set.seed(42)
  data <- data.frame(
    site = rep(1:20, each = 10),
    value = rep(rnorm(20, sd = 2), each = 10) + rnorm(200, sd = 0.5)
  )

  result <- borg_power(data, groups = "site", target = "value")
  expect_output(print(result), "BORG Power Analysis")
  expect_output(print(result), "Design effect")
})


test_that("borg_power validates inputs", {
  expect_error(borg_power("not a data frame"), "'data' must be a data frame")
  expect_error(
    borg_power(data.frame(x = 1:10), diagnosis = "not a diagnosis"),
    "'diagnosis' must be a BorgDiagnosis object"
  )
})


# --- power_random matches the analytic two-sample t-test power -------------
# This is a parameter-recovery check, not an ordering check: borg_power's
# power_random (a normal-approximation two-sample z-test) should track the
# exact analytic power from stats::power.t.test (noncentral t) once the
# per-group sample size is large enough for the two to converge.
test_that("borg_power's power_random matches stats::power.t.test analytically", {
  alpha <- 0.05
  n <- 200  # 100 per group

  for (effect_size in c(0.3, 0.5, 0.8)) {
    data <- data.frame(x = rnorm(n), y = rnorm(n))
    result <- borg_power(data, target = "y", effect_size = effect_size,
                          alpha = alpha)

    analytic <- stats::power.t.test(n = n / 2, delta = effect_size, sd = 1,
                                     sig.level = alpha, power = NULL,
                                     type = "two.sample")$power

    expect_equal(result$power_random, analytic, tolerance = 0.01)
  }
})


test_that("effect_size is an odds ratio for a binary target", {
  set.seed(1)
  d <- data.frame(g = rep(1:20, each = 10), y = rbinom(200, 1, 0.5), z = rnorm(200))
  power_at <- function(target, effect) {
    borg_power(d, groups = "g", target = target, effect_size = effect)$power_random
  }
  expect_equal(power_at("y", 1), 0.05)
  expect_equal(power_at("y", 3), power_at("z", log(3) * sqrt(3) / pi))
  expect_equal(power_at("y", 1 / 3), power_at("y", 3))
  expect_error(power_at("y", -0.5), "odds ratio")
})
