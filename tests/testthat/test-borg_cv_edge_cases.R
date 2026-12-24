# ===========================================================================
# borg_cv() edge cases: fold coverage, diagnosis fallbacks, output formats
# ===========================================================================

make_cv_data <- function(n = 200) {
  set.seed(1)
  data.frame(
    x = runif(n, 0, 100),
    y = runif(n, 0, 100),
    e1 = rnorm(n),
    e2 = rnorm(n),
    z = rnorm(n),
    t = seq_len(n),
    g = rep(seq_len(n / 10), each = 10)
  )
}

test_sizes <- function(cv) vapply(cv$folds, function(f) length(f$test), integer(1))


test_that("spatial_plus spreads the spatial clusters over all folds", {
  d <- make_cv_data()

  cv_env <- borg_cv(d, coords = c("x", "y"), target = "z",
                    strategy = "spatial_plus", env = d[, c("e1", "e2")])
  expect_length(cv_env$folds, 5)
  expect_true(all(test_sizes(cv_env) > 0))
  expect_setequal(unlist(lapply(cv_env$folds, `[[`, "test")), seq_len(nrow(d)))
  # Folds stay roughly balanced: none holds more than half of the data
  expect_lt(max(test_sizes(cv_env)), nrow(d) / 2)

  cv_default <- borg_cv(d, coords = c("x", "y"), target = "z",
                        strategy = "spatial_plus")
  expect_true(all(test_sizes(cv_default) > 0))
})


test_that("block strategies leave no fold empty on small samples", {
  d <- make_cv_data()[1:12, ]

  cv_sp <- borg_cv(d, coords = c("x", "y"), target = "z",
                   strategy = "spatial_block", v = 5)
  expect_true(all(test_sizes(cv_sp) > 0))

  cv_custom <- borg_cv(d, target = "z", strategy = "custom_block", v = 5,
                       dist_mat = stats::dist(d[, c("x", "y")]))
  expect_true(all(test_sizes(cv_custom) > 0))

  cv_env <- borg_cv(d, target = "z", strategy = "environmental_block", v = 5,
                    env = d[, c("e1", "e2")])
  expect_true(all(test_sizes(cv_env) > 0))
})


test_that("spatial buffer is applied to every repeat", {
  d <- make_cv_data()
  buffer <- 5

  cv <- suppressWarnings(
    borg_cv(d, coords = c("x", "y"), target = "z", strategy = "spatial_block",
            repeats = 3, buffer = buffer)
  )

  expect_length(cv$all_folds, 3)
  expect_identical(cv$folds, cv$all_folds[[1]])

  for (fold_set in cv$all_folds) {
    for (fold in fold_set) {
      d_tt <- sqrt(outer(d$x[fold$train], d$x[fold$test], "-")^2 +
                   outer(d$y[fold$train], d$y[fold$test], "-")^2)
      if (length(d_tt) > 0) expect_gt(min(d_tt), buffer)
    }
  }
})


test_that("output = 'mlr3' works for data whose first column is numeric", {
  skip_if_not_installed("mlr3")
  d <- make_cv_data()

  cv <- borg_cv(d, coords = c("x", "y"), target = "z")
  r <- borg_cv(d, coords = c("x", "y"), target = "z", output = "mlr3")

  expect_s3_class(r, "Resampling")
  expect_equal(r$iters, length(cv$folds))
  expect_equal(r$train_set(1), cv$folds[[1]]$train)
  expect_equal(r$test_set(1), cv$folds[[1]]$test)
})


test_that("strategies fall back when the diagnosis lacks a range or embargo", {
  d <- make_cv_data()

  # Diagnosis made without coordinates or time: no range, no embargo
  diag_groups <- borg_diagnose(d, groups = "g", target = "z")

  for (s in c("spatial_block", "checkerboard", "hexagonal")) {
    cv <- borg_cv(d, diagnosis = diag_groups, coords = c("x", "y"), strategy = s)
    expect_true(all(test_sizes(cv) > 0), info = s)
  }
  cv <- borg_cv(d, diagnosis = diag_groups, coords = c("x", "y"), groups = "g",
                strategy = "spatial_group")
  expect_length(cv$folds, 5)

  for (s in c("temporal_block", "temporal_expanding", "temporal_sliding",
              "purged_cv")) {
    cv <- borg_cv(d, diagnosis = diag_groups, time = "t", strategy = s)
    expect_gte(length(cv$folds), 2)
  }

  loo <- borg_spatial_loo(d[1:30, ], coords = c("x", "y"),
                          diagnosis = diag_groups)
  expect_length(loo$folds, 30)

  # Too few observations for the temporal diagnosis to estimate an embargo
  small <- d[1:15, ]
  cv <- borg_cv(small, time = "t", target = "z", strategy = "purged_cv", v = 3)
  expect_length(cv$folds, 3)
})


test_that("classification targets can be diagnosed", {
  d <- make_cv_data()
  set.seed(2)
  d$cls <- factor(sample(c("absent", "present"), nrow(d), replace = TRUE))
  d$chr <- as.character(d$cls)
  d$lgl <- d$cls == "present"
  d$multi <- factor(sample(c("a", "b", "c"), nrow(d), replace = TRUE))

  for (target in c("cls", "chr", "lgl", "multi")) {
    expect_no_warning(
      diag_sp <- borg_diagnose(d, coords = c("x", "y"), target = target)
    )
    expect_s4_class(diag_sp, "BorgDiagnosis")
    expect_no_warning(
      diag_gr <- borg_diagnose(d, groups = "g", target = target)
    )
    expect_s4_class(diag_gr, "BorgDiagnosis")
    expect_no_warning(
      diag_tm <- borg_diagnose(d, time = "t", target = target)
    )
    expect_s4_class(diag_tm, "BorgDiagnosis")
  }

  # A two-class factor is diagnosed like its 0/1 indicator
  d$ind <- as.numeric(d$cls == "present")
  expect_equal(
    borg_diagnose(d, coords = c("x", "y"), target = "cls")@spatial$morans_i,
    borg_diagnose(d, coords = c("x", "y"), target = "ind")@spatial$morans_i
  )

  cv <- borg_cv(d, coords = c("x", "y"), target = "cls")
  expect_true(all(test_sizes(cv) > 0))
})


test_that("borg_fold_similarity takes the per-observation minimum for single-row folds", {
  d <- make_cv_data()[, c("e1", "e2", "z")]

  single <- borg_fold_similarity(d, list(list(train = 2:50, test = 1L)))
  doubled <- borg_fold_similarity(d, list(list(train = 2:50, test = c(1L, 1L))))

  expect_equal(single$mean_mess, single$min_mess)
  expect_equal(single$mean_mess, doubled$mean_mess)
  expect_equal(single$min_mess, doubled$min_mess)
})
