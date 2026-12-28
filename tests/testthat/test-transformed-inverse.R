test_that("the inverse of dist_transformed() is optional", {
  with <- dist_transformed(dist_gamma(1:3, 2), exp, log)
  without <- dist_transformed(dist_gamma(1:3, 2), exp)
  y <- c(0.5, 1, 1.5, 4, 50)
  expect_no_warning({
    expect_equal(cdf(without, y), cdf(with, y))
    expect_equal(cdf(without, y, tail = "upper"), cdf(with, y, tail = "upper"))
    expect_equal(density(without, y[-2]), density(with, y[-2]), tolerance = 1e-7)
    expect_equal(quantile(without, c(0, 0.1, 0.9, 1)), quantile(with, c(0, 0.1, 0.9, 1)))
    expect_equal(hilo(without), hilo(with))
    expect_equal(support(without), support(with))
    expect_equal(mean(without), mean(with))
  })
  expect_true(all(without == without))

  # Decreasing, and on the integers
  x <- dist_transformed(dist_normal(), function(x) -x^3)
  expect_equal(cdf(x, 8), pnorm(2))
  x <- dist_transformed(dist_poisson(3), function(x) 10 - 2 * x)
  expect_equal(cdf(x, c(4, 5))[[1]], ppois(c(2, 2), 3, lower.tail = FALSE))
  expect_equal(density(x, c(4, 5))[[1]], c(dpois(3, 3), 0))

  # Some of a vector, and with a list of transformations
  x <- dist_transformed(dist_normal(0:1), list(exp, function(x) x^2), list(log, NULL))
  expect_equal(cdf(x, 2), c(plnorm(2), pchisq(2, 1, 1)))
  expect_equal(cdf(c(with, without), 2), rep(pgamma(log(2), 1:3, 2), 2))
})

test_that("transforming a distribution without an inverse", {
  x <- dist_transformed(dist_normal(), exp)
  p <- plnorm(3)
  expect_null(parameters(log(x) + 1)$inverse[[1]])
  expect_equal(cdf(x + 1, 4), p)
  expect_equal(cdf(-x, -3), 1 - p)
  expect_equal(cdf(sqrt(x), sqrt(3)), p)
  expect_equal(cdf(log(x, base = 2), log2(3)), p)
  expect_equal(cdf(dist_transformed(x, sqrt, function(x) x^2), sqrt(3)), p)
  expect_equal(cdf(dist_transformed(exp(dist_gamma(2, 1)), sqrt), sqrt(3)), pgamma(log(3), 2, 1))
  # Functions which have no known inverse
  expect_null(parameters(abs(dist_gamma(2, 1)))$inverse[[1]])
  expect_equal(cdf(1 + abs(dist_gamma(2, 1)), 3), pgamma(2, 2, 1))
})

test_that("inverses are checked where they are needed", {
  expect_error(dist_transformed(dist_normal(), "exp"), "`transform` must be")
  expect_error(dist_transformed(dist_normal(), exp, "log"), "`inverse` must be")

  # Point masses which aren't on the integers
  x <- dist_inflated(dist_normal(5, 1), 0.2, x = 5.5)
  g <- function(x) 2 * x
  expect_no_warning(p <- cdf(dist_transformed(x, g, function(x) x / 2), 11))
  expect_equal(p, cdf(x, 5.5))
  expect_warning(p <- cdf(dist_transformed(x, g), 11), "without its inverse")
  expect_equal(p, NA_real_)
  # (which isn't needed for quantiles)
  expect_no_warning(q <- quantile(dist_transformed(x, g), 0.3))
  expect_equal(q, 2 * quantile(x, 0.3))
  # An inverse wouldn't help if it isn't monotonic
  w <- testthat::capture_warnings(cdf(abs(dist_inflated(dist_normal(), 0.2)), 1))
  expect_length(w, 1L)
  expect_no_match(w, "inverse")

  # Multivariate distributions
  x <- dist_multivariate_normal(mu = list(c(1, 2)), sigma = list(diag(2)))
  at <- cbind(3, 4)
  expect_equal(
    density(dist_transformed(x, exp, log), at),
    dlnorm(3, 1) * dlnorm(4, 2), tolerance = 1e-6
  )
  expect_error(density(dist_transformed(x, exp), at), "`inverse`.*needed for the density")
  expect_error(cdf(dist_transformed(x, exp), at), "`inverse`.*needed for the cdf")
})
