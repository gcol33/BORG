set.seed(1)
sites <- data.frame(x = runif(100), y = runif(100), z = rnorm(100))
plain <- borg_cv(sites, coords = c("x", "y"), target = "z", strategy = "spatial_block")
buffered <- borg_cv(sites, coords = c("x", "y"), target = "z",
                    strategy = "spatial_block", buffer = 0.1)

test_that("the biomod2 table calibrates on the training rows only", {
  table <- expect_no_warning(borg_to_biomod2(plain))
  expect_equal(colnames(table), sprintf("_allData_RUN%d", 1:5))
  expect_equal(which(table[, 1]), sort(plain$folds[[1]]$train))

  expect_warning(table <- borg_to_biomod2(buffered), "exclude points")
  for (i in 1:5) expect_equal(which(table[, i]), sort(buffered$folds[[i]]$train))
})

test_that("ENMeval groups warn when folds exclude points", {
  groups <- expect_no_warning(borg_to_enmeval(plain))
  expect_equal(which(groups$occs.grp == 2), sort(plain$folds[[2]]$test))
  expect_warning(borg_to_enmeval(buffered), "exclude points")
})
