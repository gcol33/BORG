test_that("borg_thin enforces the minimum distance and records what it kept", {
  set.seed(42)
  d <- data.frame(x = c(rnorm(40), rnorm(40, 10)), y = c(rnorm(40), rnorm(40, 10)),
                  id = seq_len(80))
  out <- borg_thin(d, coords = c("x", "y"), min_dist = 1)
  expect_lt(nrow(out), 80)
  expect_gte(min(stats::dist(out[, c("x", "y")])), 1)
  expect_identical(out$id, attr(out, "thinned_idx"))
  expect_equal(attr(out, "n_removed"), 80 - nrow(out))
})

test_that("borg_thin names rows with missing coordinates", {
  set.seed(1)
  d <- data.frame(x = c(NA, NA, NA, runif(20)), y = c(runif(22), NA))
  expect_error(borg_thin(d, coords = c("x", "y"), min_dist = 0.1),
               "4 of 23 rows have missing coordinates")
  expect_error(borg_thin(d, coords = c("x", "y")),
               "4 of 23 rows have missing coordinates")
})

test_that("borg_thin returns its attributes for very small inputs", {
  d <- data.frame(x = c(0, 1), y = c(0, 0), id = 1:2)

  for (k in 0:2) {
    out <- borg_thin(d[seq_len(k), ], coords = c("x", "y"))
    expect_equal(nrow(out), k)
    expect_identical(attr(out, "thinned_idx"), seq_len(k))
    expect_identical(attr(out, "n_removed"), 0L)
  }

  # An explicit minimum distance applies to two points as to any number
  out <- borg_thin(d, coords = c("x", "y"), min_dist = 5)
  expect_equal(out$id, 2L)
  expect_identical(attr(out, "n_removed"), 1L)
  out <- borg_thin(d, coords = c("x", "y"), min_dist = 0.5)
  expect_equal(nrow(out), 2)
})

test_that("borg_thin validates min_dist", {
  d <- data.frame(x = runif(10), y = runif(10))
  expect_error(borg_thin(d, coords = c("x", "y"), min_dist = -1), "min_dist")
  expect_error(borg_thin(d, coords = c("x", "y"), min_dist = c(1, 2)), "min_dist")
  expect_error(borg_thin(d, coords = c("x", "y"), min_dist = "a"), "min_dist")
})

test_that("borg_thin measures lon/lat data frames in metres when crs says so", {
  skip_if_not_installed("sf")
  # Points 0.01 degrees of longitude apart on the equator: about 1.11 km
  d <- data.frame(lon = seq(0, 0.09, by = 0.01), lat = 0)

  metres <- borg_thin(d, coords = c("lon", "lat"), min_dist = 2000, crs = 4326)
  expect_gt(nrow(metres), 1)
  expect_gte(min(diff(metres$lon)), 0.015)

  # Without a CRS the same call measures in degrees and keeps one point;
  # 2000 m on the equator is 0.018 degrees.
  degrees <- borg_thin(d, coords = c("lon", "lat"), min_dist = 2000)
  expect_equal(nrow(degrees), 1)
  expect_identical(
    attr(borg_thin(d, coords = c("lon", "lat"), min_dist = 0.018), "thinned_idx"),
    attr(metres, "thinned_idx")
  )

  pts <- sf::st_as_sf(d, coords = c("lon", "lat"), crs = 4326)
  expect_identical(attr(borg_thin(pts, min_dist = 2000), "thinned_idx"),
                   attr(metres, "thinned_idx"))
})
