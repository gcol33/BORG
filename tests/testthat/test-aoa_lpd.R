test_that("borg_aoa local point density agrees with the AOA mask", {
  set.seed(3)
  train <- data.frame(a = rnorm(100), b = rnorm(100), c = rnorm(100),
                      d = rnorm(100))
  new <- data.frame(a = rnorm(300, 0, 1.5), b = rnorm(300, 0, 1.5),
                    c = rnorm(300, 0, 1.5), d = rnorm(300, 0, 1.5))

  # A point is inside the AOA exactly when its nearest training point lies
  # within the DI threshold, i.e. when at least one training point is counted.
  aoa <- borg_aoa(train, new)
  expect_true(any(aoa$aoa) && any(!aoa$aoa))
  expect_identical(aoa$lpd > 0, aoa$aoa)

  weighted <- borg_aoa(train, new, weights = c(10, 1, 1, 1))
  expect_identical(weighted$lpd > 0, weighted$aoa)

  # Training points themselves: each counts itself and its near neighbours
  self <- borg_aoa(train, train)
  expect_true(all(self$lpd >= 1))
})
