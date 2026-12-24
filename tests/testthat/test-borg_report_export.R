grouped <- data.frame(g = rep(1:2, 50), y = rnorm(100))
diagnosis <- borg_diagnose(grouped, groups = "g", target = "y")

test_that("exported JSON is valid for missing values, escapes and data frames", {
  x <- list(a = NA, b = c(1, NA), c = "back\\slash \"quote\"\nline", d = integer(0),
            e = data.frame(u = 1:2, v = c("p", "q")), f = Inf)
  json <- json_serialize(x)
  expect_equal(json, paste0(
    "{\n  \"a\": null,\n  \"b\": [1, null],\n",
    "  \"c\": \"back\\\\slash \\\"quote\\\"\\nline\",\n  \"d\": [],\n",
    "  \"e\": {\n    \"u\": [1, 2],\n    \"v\": [\"p\", \"q\"]\n  },\n",
    "  \"f\": null\n}"
  ))
  skip_if_not_installed("jsonlite")
  parsed <- jsonlite::fromJSON(json)
  expect_equal(parsed$c, x$c)
  expect_equal(parsed$e$v, x$e$v)
})

test_that("YAML export indents lists under their key and escapes strings", {
  expect_equal(
    yaml_serialize(list(top = list(names = c("a\"b", "c"), "odd key" = TRUE, none = NA))),
    c("top:", "  names:", "    - \"a\\\"b\"", "    - \"c\"",
      "  \"odd key\": true", "  none: null")
  )
})

test_that("the certificate hash follows the data content", {
  hash <- function(d) borg_certificate(diagnosis, d)$data$data_hash
  changed <- grouped
  changed$y[50] <- 0
  expect_match(hash(grouped), "^md5:[0-9a-f]{32}$")
  expect_equal(hash(grouped), hash(data.frame(g = grouped$g, y = grouped$y)))
  expect_false(hash(grouped) == hash(changed))

  borg_cache_clear()
  borg_cache_set(grouped, diagnosis)
  expect_null(borg_cache_get(changed))
  expect_identical(borg_cache_get(grouped), diagnosis)
  borg_cache_clear()
})

test_that("the certificate reports the CV that was used", {
  set.seed(1)
  d <- data.frame(g = rep(1:20, each = 10), y = rep(rnorm(20), each = 10) + rnorm(200))
  diag <- borg_diagnose(d, groups = "g", target = "y")
  cv <- borg_cv(d, groups = "g", target = "y")
  cv$strategy <- "temporal_group"
  cert <- borg_certificate(diag, d, cv = cv)
  expect_equal(cert$cv_strategy$type, "temporal_group")
  expect_true(cert$meta$validation_passed)

  cv$strategy <- "random"
  expect_false(borg_certificate(diag, d, cv = cv)$meta$validation_passed)
  expect_true(is.na(borg_certificate(diag, d)$meta$validation_passed))
  expect_output(print(borg_certificate(diag, d)), "NOT ASSESSED")
})

test_that("summary() of a borg_result states its folds and the style of p", {
  set.seed(1)
  d <- data.frame(lon = runif(150), lat = runif(150))
  d$z <- sin(4 * d$lon) + d$lat + rnorm(150, sd = 0.1)
  result <- borg(d, coords = c("lon", "lat"), target = "z", v = 8)
  expect_output(text <- summary(result), "k = 8")
  expect_match(text, "p < .001", fixed = TRUE)
  expect_output(summary(result, style = "nature"), "P < 0.001", fixed = TRUE)
})

test_that("base64 encoding matches RFC 4648", {
  encode <- function(x) .base64_encode(charToRaw(x))
  expect_equal(encode("f"), "Zg==")
  expect_equal(encode("fo"), "Zm8=")
  expect_equal(encode("foobar"), "Zm9vYmFy")
  bytes <- as.raw(rep(0:255, 2000))
  expect_lt(system.time(.base64_encode(bytes))[["elapsed"]], 5)
})

test_that("the report title is escaped", {
  html <- .borg_build_html("a < b & c", diagnosis, NULL, NULL, "group_fold", list())
  expect_match(html, "<title>a &lt; b &amp; c</title>", fixed = TRUE)
})
