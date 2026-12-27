new_test_dist <- function(cls, methods) {
  ns <- asNamespace("distributional")
  for (generic in names(methods)) {
    registerS3method(generic, cls, methods[[generic]], envir = ns)
  }
  new_dist(placeholder = NA_real_, class = cls)
}

test_that("quantile.dist_default() is vectorised over p", {
  x <- new_test_dist("dist_test_cdf_only", list(
    cdf = function(x, q, ...) stats::pexp(q)
  ))
  q <- suppressWarnings(quantile(x, c(0.1, 0.9))[[1]])
  expect_length(q, 2)
  expect_equal(q, stats::qexp(c(0.1, 0.9)), tolerance = 1e-3)
})

test_that("cdf.dist_default() works for univariate generate()", {
  x <- new_test_dist("dist_test_generate_only", list(
    generate = function(x, times, ...) lapply(times, stats::rexp)
  ))
  set.seed(1)
  expect_equal(cdf(x, c(1, 2))[[1]], stats::pexp(c(1, 2)), tolerance = 1e-2)
})

test_that("names of parameters don't name the results", {
  a <- dist_normal(c(a = 1, b = 2), 1)
  b <- dist_normal(c(3, 4), 1)
  expect_identical(mean(a), c(1, 2))
  expect_identical(mean(c(a, dist_poisson(3))), c(1, 2, 3))
  expect_null(names(quantile(a, 0.5)))
  expect_equal(
    hilo(c(a, b), 80),
    hilo(dist_normal(1:4, 1), 80)
  )
  expect_equal(parameters(a), data.frame(mu = c(1, 2), sigma = 1))
  expect_identical(mean(dist_sample(list(a = 1:3, b = 4:6))), c(2, 5))
})

test_that("Default moments of discrete distributions are exact", {
  x <- dist_wrap("pois", lambda = 3)
  expect_equal(mean(x), 3, tolerance = 1e-10)
  expect_equal(variance(x), 3, tolerance = 1e-9)
})
