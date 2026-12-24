# ===========================================================================
# Tests for plot() S3 methods
# ===========================================================================

test_that("plot.BorgRisk works with no risks", {
  data <- data.frame(x = 1:100, y = rnorm(100))
  result <- borg_inspect(data, train_idx = 1:70, test_idx = 71:100)

  expect_silent(plot(result))
})

test_that("plot.BorgRisk works with violations", {
  data <- data.frame(x = 1:100, y = rnorm(100))
  result <- borg_inspect(data, train_idx = 1:60, test_idx = 51:100)

  expect_silent(plot(result))
})

test_that("plot.borg_result works", {
  set.seed(42)
  data <- data.frame(
    x = runif(100, 0, 100),
    y = runif(100, 0, 100),
    response = rnorm(100)
  )

  result <- borg(data, coords = c("x", "y"), target = "response", v = 3)

  # Default plot shows fold split
  if (!is.null(result$folds) && length(result$folds) > 0) {
    expect_silent(plot(result))
  }
})

test_that("plot.borg_result with type='split' works", {
  set.seed(42)
  data <- data.frame(
    x = runif(100, 0, 100),
    y = runif(100, 0, 100),
    response = rnorm(100)
  )

  result <- borg(data, coords = c("x", "y"), target = "response", v = 3)

  # Only test if folds exist
  if (!is.null(result$folds) && length(result$folds) > 0) {
    expect_silent(plot(result, type = "split"))
  }
})

test_that("plot.borg_comparison works", {
  skip_if_not(capabilities("png"))

  set.seed(42)
  data <- data.frame(
    x = runif(50, 0, 100),
    y = runif(50, 0, 100),
    response = rnorm(50)
  )

  comparison <- borg_compare_cv(
    data = data,
    formula = response ~ x + y,
    coords = c("x", "y"),
    v = 3,
    repeats = 2,
    verbose = FALSE
  )

  expect_silent(plot(comparison, type = "boxplot"))
  expect_silent(plot(comparison, type = "density"))
  expect_silent(plot(comparison, type = "paired"))
})


test_that("time and groups can be column names", {
  d <- data.frame(date = as.Date("2020-01-01") + 0:99, y = cumsum(rnorm(100)),
                  site = rep(letters[1:10], each = 10))
  by_time <- borg(d, time = "date", target = "y", groups = NULL)
  expect_no_warning(plot(by_time, type = "temporal", time = "date", data = d))
  expect_no_error(plot(by_time, type = "groups", groups = "site", data = d))
  expect_error(plot(by_time, type = "groups", groups = "nope", data = d), "not found")
})

test_that("group bars, labels and counts belong to the same group", {
  drawn <- list()
  local_mocked_bindings(
    axis = function(side, at, labels, ...) drawn$labels <<- setNames(labels, at),
    rect = function(xleft, ybottom, xright, ytop, col, ...) {
      drawn$bars <<- data.frame(at = ybottom + 0.4, count = xright, col = col)
    }
  )
  plot_groups_internal(rep(c("a", "b", "c"), c(5, 2, 1)), 1:5, 6:8)
  bars <- drawn$bars
  bars$group <- unname(drawn$labels[as.character(bars$at)])
  expect_equal(bars$count[match(c("a", "b", "c"), bars$group)], c(5, 2, 1))
  expect_equal(bars$col[bars$group == "a"], "#2E86AB")
})

test_that("a truncated risk plot keeps hard violations in the status", {
  risks <- c(rep(list(.new_risk("proxy", "soft_inflation", "a")), 3),
             list(.new_risk("overlap", "hard_violation", "b")))
  status <- NULL
  local_mocked_bindings(
    mtext = function(text, ...) status <<- c(status, text)
  )
  plot(.make_borg_risk(risks, 1:2, 3:4, call = quote(borg())), max_risks = 2)
  expect_match(status[1], "INVALID | Hard: 1 | Soft: 3", fixed = TRUE)
})
