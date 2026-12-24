binary_metrics <- c("auc", "tss", "kappa", "sensitivity", "specificity",
                    "accuracy")

test_that("every metric scores the observations with both values present", {
  actual <- c(0, 1, 1, 0, 1, 0, NA)
  predicted <- c(0.1, 0.9, 0.4, 0.2, NA, 0.7, 0.3)
  keep <- 1:4
  keep <- c(keep, 6)

  for (m in c(binary_metrics, "rmse", "mae", "rsq")) {
    expect_equal(.classify_metric(actual, predicted, m),
                 .classify_metric(actual[keep], predicted[keep], m),
                 info = m)
    expect_false(is.na(.classify_metric(actual, predicted, m)), info = m)
  }
})

test_that("classification metrics return NA when nothing is left to score", {
  for (m in setdiff(binary_metrics, "auc")) {
    expect_identical(.classify_metric(c(0, 1), c(NA_real_, NA_real_), m),
                     NA_real_, info = m)
  }
  expect_identical(.classify_metric(c("a", "b"), c(NA, NA), "accuracy"),
                   NA_real_)
})

test_that("classification metrics accept any two-class coding of the target", {
  truth01 <- c(0, 1, 1, 0, 1, 0, 0, 1)
  prob <- c(0.1, 0.9, 0.4, 0.2, 0.7, 0.6, 0.3, 0.8)
  codings <- list(
    factor = factor(c("absent", "present")[truth01 + 1]),
    character = c("absent", "present")[truth01 + 1],
    logical = truth01 == 1,
    one_two = truth01 + 1
  )
  # tp = 3, fn = 1, tn = 3, fp = 1
  expect_equal(.classify_metric(truth01, prob, "sensitivity"), 0.75)
  expect_equal(.classify_metric(truth01, prob, "specificity"), 0.75)
  expect_equal(.classify_metric(truth01, prob, "tss"), 0.5)
  expect_equal(.classify_metric(truth01, prob, "kappa"), 0.5)
  expect_equal(.classify_metric(truth01, prob, "accuracy"), 0.75)

  for (coding in names(codings)) {
    for (m in binary_metrics) {
      expect_equal(.classify_metric(codings[[coding]], prob, m),
                   .classify_metric(truth01, prob, m),
                   info = paste(coding, m))
    }
  }
})

test_that("a fold holding one class keeps the coding of a two-level factor", {
  truth <- factor(c("absent", "absent", "absent"),
                  levels = c("absent", "present"))
  prob <- c(0.1, 0.2, 0.9)
  expect_equal(.classify_metric(truth, prob, "specificity"), 2 / 3)
  expect_identical(.classify_metric(truth, prob, "sensitivity"), NA_real_)
  expect_equal(.classify_metric(c(0, 0, 0), prob, "specificity"), 2 / 3)
})

test_that("predicted class labels are scored in the coding of the target", {
  truth <- factor(c("absent", "present", "present", "absent"))
  pred <- c("absent", "present", "absent", "absent")
  expect_equal(.classify_metric(truth, pred, "sensitivity"), 0.5)
  expect_equal(.classify_metric(truth, factor(pred), "specificity"), 1)
  expect_equal(.classify_metric(truth, pred, "accuracy"), 0.75)
  expect_equal(.classify_metric(truth, pred == "present", "tss"), 0.5)

  # Predicted labels with a different level set from the target
  three <- factor(c("a", "b", "c", "a"))
  expect_equal(
    .classify_metric(three, factor(c("a", "b", "b", "a")), "accuracy"), 0.75
  )
})

test_that("threshold metrics are NA for a target with more than two classes", {
  for (m in binary_metrics) {
    expect_identical(.classify_metric(c(0, 1, 2, 1), c(0.1, 0.9, 0.8, 0.3), m),
                     NA_real_, info = m)
  }
})

test_that("eval_fold scores a factor presence/absence target", {
  set.seed(11)
  n <- 120
  d <- data.frame(x = runif(n), y = runif(n), e = rnorm(n))
  d$occ01 <- as.integer(d$e + rnorm(n, sd = 0.5) > 0)
  d$occ <- factor(c("absent", "present")[d$occ01 + 1])
  folds <- lapply(1:4, function(i) {
    test <- which(seq_len(n) %% 4 == i - 1)
    list(train = setdiff(seq_len(n), test), test = test)
  })
  fit <- function(formula, data) stats::glm(formula, data = data,
                                            family = stats::binomial())
  pred <- function(model, newdata) {
    stats::predict(model, newdata = newdata, type = "response")
  }
  score <- function(target) {
    vapply(folds, function(f) {
      eval_fold(d, f, formula = stats::reformulate("e", target), fit_fun = fit,
                predict_fn = pred, metric = "tss")$value
    }, numeric(1))
  }
  expect_equal(score("occ"), score("occ01"))
  expect_true(all(score("occ") > 0))
})
