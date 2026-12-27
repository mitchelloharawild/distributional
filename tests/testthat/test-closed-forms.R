# P(X + Y <= z) of independent continuous distributions by integration
integrated_cdf <- function(x, y, z) {
  vapply(z, function(z) {
    stats::integrate(function(t) cdf(x, z - t)[[1L]] * density(y, t)[[1L]], -Inf, Inf, rel.tol = 1e-8)$value
  }, numeric(1L))
}

test_that("sums of Poisson distributions are Poisson", {
  expect_equal(dist_poisson(1:2) + dist_poisson(3), dist_poisson(4:5))
  expect_equal(sum(dist_poisson(1:4)), dist_poisson(10))
  expect_equal(
    density(dist_poisson(1) + dist_poisson(3), 0:8),
    density(dist_convolved(dist_poisson(1), dist_poisson(3)), 0:8)
  )
  expect_equal(family(dist_poisson(1) - dist_poisson(3)), "convolved")
})

test_that("sums of (negative) binomial distributions with the same probability", {
  for (dist in list(dist_binomial, dist_negative_binomial)) {
    x <- dist(2:4, c(0.3, 0.3, 0.5)) + dist(3, 0.3)
    expect_equal(x[1:2], dist(5:6, 0.3))
    expect_equal(family(x)[3], "convolved")
    expect_equal(mean(x), mean(dist(2:4, c(0.3, 0.3, 0.5))) + mean(dist(3, 0.3)))
    expect_equal(density(x[1], 0:5), density(dist_convolved(dist(2, 0.3), dist(3, 0.3)), 0:5))
  }
})

test_that("sums of gamma and exponential distributions with the same rate", {
  expect_equal(dist_gamma(1:2, 2) + dist_gamma(3, 2), dist_gamma(4:5, 2))
  expect_equal(dist_gamma(1:2, 2) + dist_exponential(2), dist_gamma(2:3, 2))
  expect_equal(dist_exponential(2) + dist_gamma(1:2, 2), dist_gamma(2:3, 2))
  expect_equal(dist_exponential(1:2) + dist_exponential(1:2), dist_gamma(2, 1:2))
  # Rates within rounding error
  expect_equal(family(dist_exponential(1:100) + dist_gamma(1, 1:100)), rep("gamma", 100))

  x <- dist_gamma(1:3, c(1, 2, 1)) + dist_gamma(2, 1)
  expect_equal(family(x), c("gamma", "convolved", "gamma"))
  expect_equal(mean(x), c(3, 3, 5))
  expect_equal(is.na(c(dist_gamma(1, 1), NA) + dist_gamma(1, 1)), c(FALSE, TRUE))
  z <- c(0.5, 2, 5)
  expect_equal(cdf(x[1], z)[[1]], integrated_cdf(dist_gamma(1, 1), dist_gamma(2, 1), z), tolerance = 1e-5)
})

test_that("sums of chi-squared distributions are chi-squared", {
  expect_equal(dist_chisq(3:4) + dist_chisq(5, 2), dist_chisq(8:9, 2))
  z <- c(3, 8, 15)
  expect_equal(
    cdf(dist_chisq(3, 1) + dist_chisq(5, 2), z)[[1]],
    integrated_cdf(dist_chisq(3, 1), dist_chisq(5, 2), z), tolerance = 1e-5
  )
})

test_that("sums and differences of Cauchy distributions are Cauchy", {
  expect_equal(dist_cauchy(0:1, 1) + dist_cauchy(2, 3), dist_cauchy(2:3, 4))
  expect_equal(dist_cauchy(0:1, 1) - dist_cauchy(2, 3), dist_cauchy(-2:-1, 4))
  z <- c(-3, 0, 4)
  expect_equal(
    cdf(dist_cauchy(0, 1) + dist_cauchy(1, 2), z)[[1]],
    integrated_cdf(dist_cauchy(0, 1), dist_cauchy(1, 2), z), tolerance = 1e-5
  )
})

test_that("products and ratios of log-normal distributions are log-normal", {
  x <- dist_normal(1:2, 3)
  y <- dist_normal(1, 4)
  expect_equal(exp(x) * exp(y), exp(x + y))
  expect_equal(exp(x) / exp(y), exp(x - y))
})

test_that("near() compares parameters relative to their scale", {
  expect_true(near(1e6, 1e6 * (1 + 1e-14)))
  expect_false(near(1e6, 1e6 * (1 + 1e-3)))
  expect_false(near(1e6, 1e6 * (1 + 1e-9), tol = 1e-12))
  # An absolute floor keeps values near zero comparable
  expect_true(near(1e-12, 0))
  expect_false(near(0.1, 0))
  # Infinite values are only near each other when identical
  expect_true(near(Inf, Inf))
  expect_false(near(Inf, 0))
  expect_false(near(Inf, -Inf))
  expect_equal(near(c(1, 2, 1), 1), c(TRUE, FALSE, TRUE))
})

test_that("sums fall back to convolution when parameters differ", {
  expect_equal(family(dist_exponential(1:3) + dist_exponential(4:6)), rep("convolved", 3))
  # A missing parameter cannot match, so it is convolved rather than erroring
  expect_equal(family(c(dist_gamma(1, NA), dist_gamma(1, 2)) + dist_gamma(1, 2)),
               c("convolved", "gamma"))
})
