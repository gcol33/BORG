test_that("leave-one-out DI excludes the point itself, not its duplicates", {
  train <- data.frame(a = c(0, 0, 1, 5), b = c(0, 0, 1, 5))
  di <- borg_di(train)
  d_bar <- attr(di, "d_bar")
  s <- stats::sd(train$a)
  expect_equal(as.numeric(di)[1:2], c(0, 0))
  expect_equal(as.numeric(di)[3], sqrt(2) * 1 / s / d_bar)
  expect_equal(as.numeric(di)[4], sqrt(2) * 4 / s / d_bar)
})

test_that("training DI threshold reflects duplicated training rows", {
  set.seed(1)
  base <- data.frame(a = rnorm(30), b = rnorm(30))
  doubled <- rbind(base, base)
  di <- borg_di(doubled, new = data.frame(a = 0, b = 0))
  expect_equal(attr(di, "train_di_mean"), 0)
  expect_equal(attr(di, "threshold"), 0)
})

test_that("DI without duplicates matches a brute-force nearest neighbour", {
  set.seed(2)
  train <- data.frame(a = rnorm(25), b = rnorm(25))
  new <- data.frame(a = rnorm(8, 1), b = rnorm(8))
  di <- borg_di(train, new)
  sc <- scale(as.matrix(train))
  nsc <- scale(as.matrix(new), center = attr(sc, "scaled:center"),
               scale = attr(sc, "scaled:scale"))
  d_bar <- mean(stats::dist(sc))
  dm <- as.matrix(stats::dist(rbind(nsc, sc)))[1:8, 9:33]
  expect_equal(as.numeric(di), unname(apply(dm, 1, min)) / d_bar)
  loo <- as.matrix(stats::dist(sc)); diag(loo) <- Inf
  expect_equal(as.numeric(borg_di(train)), unname(apply(loo, 1, min)) / d_bar)
})
