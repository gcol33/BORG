test_that("temporal_expanding returns v equal test folds ending at the last observation", {
  for (n in c(60, 200, 203)) {
    d <- data.frame(t = seq_len(n), y = seq_len(n))
    cv <- borg_cv(d, time = "t", target = "y", strategy = "temporal_expanding",
                  v = 5, embargo = 0)
    expect_length(cv$folds, 5)

    test_sizes <- vapply(cv$folds, function(f) length(f$test), integer(1))
    expect_equal(test_sizes, rep(floor(n / 7), 5), info = n)
    expect_equal(max(cv$folds[[5]]$test), n)

    # Test blocks are consecutive and disjoint; each fold trains on everything
    # dated before its test block.
    all_test <- unlist(lapply(cv$folds, `[[`, "test"))
    expect_equal(all_test, (n - 5 * floor(n / 7) + 1):n)
    for (f in cv$folds) {
      expect_equal(f$train, seq_len(min(f$test) - 1))
    }
  }
})

test_that("temporal_expanding reports folds lost to the embargo", {
  n <- 70
  d <- data.frame(t = seq_len(n), y = seq_len(n))
  # Initial training window of 20; an embargo of 15 leaves the first fold with
  # fewer than 10 training observations.
  expect_warning(
    cv <- borg_cv(d, time = "t", target = "y", strategy = "temporal_expanding",
                  v = 5, embargo = 15),
    "produced 4 of the 5 requested folds"
  )
  expect_length(cv$folds, 4)

  expect_no_warning(
    borg_cv(d, time = "t", target = "y", strategy = "temporal_expanding",
            v = 5, embargo = 0)
  )
})

test_that("temporal_expanding rejects more folds than the data can hold", {
  d <- data.frame(t = 1:5, y = 1:5)
  expect_error(
    generate_temporal_expanding_folds(d, v = 5, diagnosis = NULL,
                                      time_col = "t", embargo = 0,
                                      verbose = FALSE),
    "needs at least 7 observations"
  )
})
