test_that("borg_to_mlr3() converts every borg_cv constructor from cv_obj alone", {
  skip_if_not_installed("mlr3")
  set.seed(1)
  d <- data.frame(x = runif(80), y = runif(80), z = rnorm(80))

  cv <- borg_cv(d, coords = c("x", "y"), target = "z", verbose = FALSE)
  r <- borg_to_mlr3(cv_obj = cv)
  expect_s3_class(r, "Resampling")
  expect_equal(r$iters, length(cv$folds))
  expect_equal(r$train_set(1), cv$folds[[1]]$train)
  expect_equal(r$test_set(1), cv$folds[[1]]$test)

  disc <- borg_disc_cv(d, coords = c("x", "y"), radius = 0.1, v = 4,
                       verbose = FALSE)
  expect_equal(borg_to_mlr3(cv_obj = disc)$iters, length(disc$folds))
})

test_that("borg_to_mlr3() accepts data and folds directly", {
  skip_if_not_installed("mlr3")
  d <- data.frame(a = 1:10)
  folds <- list(list(train = 1:5, test = 6:10),
                list(train = 6:10, test = 1:5))
  r <- borg_to_mlr3(data = d, folds = folds)
  expect_equal(r$iters, 2L)
  expect_error(borg_to_mlr3(folds = folds), "Provide either cv_obj")
})
