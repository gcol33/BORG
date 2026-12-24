risk_types <- function(result) vapply(result@risks, function(r) r$type, "")

test_that("duplicate rows are compared on all columns", {
  d <- data.frame(id = letters[1:20], x = rep(1:2, 10))
  expect_false("duplicate_rows" %in% risk_types(borg_inspect(d, 1:10, 11:20)))

  d$id <- rep(letters[1:10], 2)
  result <- borg_inspect(d, 1:10, 11:20)
  expect_equal(result@risks[[1]]$affected_indices, 11:20)
})

test_that("a feature without values in the training rows is skipped", {
  d <- data.frame(empty = NA_real_, x = rnorm(20), y = rnorm(20))
  expect_no_error(borg_inspect(d, 1:10, 11:20, target = "y"))
})

test_that("rows dropped for missing values are not a model leak", {
  set.seed(1)
  d <- data.frame(y = rnorm(100), x = rnorm(100))
  d$x[5] <- NA
  expect_length(borg_inspect(lm(y ~ x, d[1:70, ]), 1:70, 71:100, data = d)@risks, 0)

  result <- borg_inspect(lm(y ~ x, d[1:50, ]), 1:70, 71:100, data = d)
  expect_true(result@is_valid)
  expect_equal(risk_types(result), "model_scope")
})

test_that("renumbered row names are not read as positions in the data", {
  set.seed(1)
  d <- data.frame(y = rnorm(100), x = rnorm(100))
  train <- sample(100, 70)
  test <- setdiff(1:100, train)

  renumbered <- d[train, ]
  rownames(renumbered) <- NULL
  expect_true(borg_inspect(lm(y ~ x, renumbered), train, test, data = d)@is_valid)

  wrong_rows <- c(train[1:60], test[1:10])
  result <- borg_inspect(lm(y ~ x, d[wrong_rows, ]), train, test, data = d)
  expect_true("model_data_leak" %in% risk_types(result))
  expect_setequal(result@risks[[1]]$affected_indices, test[1:10])
})

test_that("recipe steps are checked on the data that reach them", {
  skip_if_not_installed("recipes")
  set.seed(1)
  d <- data.frame(y = rnorm(100), x1 = rlnorm(100, 2), x2 = rlnorm(100),
                  x3 = rlnorm(100), g = sample(letters[1:3], 100, TRUE))
  train <- d[1:70, ]
  spec <- function(data) {
    recipes::recipe(y ~ ., data) |>
      recipes::step_log(recipes::all_numeric_predictors()) |>
      recipes::step_dummy(recipes::all_nominal_predictors()) |>
      recipes::step_normalize(recipes::all_numeric_predictors()) |>
      recipes::step_pca(recipes::all_numeric_predictors(), num_comp = 2)
  }
  expect_length(
    borg_inspect(recipes::prep(spec(train), train), 1:70, 71:100, data = d)@risks, 0
  )

  # Same number of rows, but not the training rows
  shifted <- d[31:100, ]
  result <- borg_inspect(recipes::prep(spec(shifted), shifted), 1:70, 71:100, data = d)
  sources <- vapply(result@risks, function(r) r$source_object, "")
  expect_true(any(grepl("step_normalize", sources)))
  expect_true(any(grepl("step_pca", sources)))
})

test_that("the estimated recipe of a fitted workflow is inspected", {
  skip_if_not_installed("recipes")
  skip_if_not_installed("workflows")
  skip_if_not_installed("parsnip")
  set.seed(1)
  d <- data.frame(y = rnorm(100), x = rnorm(100, 5))
  wf <- workflows::workflow(
    recipes::recipe(y ~ ., d) |> recipes::step_normalize(recipes::all_predictors()),
    parsnip::linear_reg()
  )
  sources <- function(data) {
    result <- borg_inspect(parsnip::fit(wf, data), 1:70, 71:100, data = d)
    vapply(result@risks, function(r) r$source_object, "")
  }
  expect_length(sources(d[1:70, ]), 0)
  expect_true(any(grepl("recipe", sources(d))))
})
