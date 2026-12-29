split_total <- function(x, detect = TRUE) {
  parts <- point_mass_parts(x, detect)
  sum_by(c(parts$p, parts$rest_p), c(parts$id, parts$rest_id), length(x))
}

test_that("distributions are split into point masses and the rest", {
  x <- c(
    dist_normal(), dist_inflated(dist_normal(), 0.2, 1.5), dist_sample(list(c(1, 2, 4))),
    dist_mixture(dist_inflated(dist_normal(), 0.5), dist_degenerate(3), weights = c(0.4, 0.6)),
    dist_poisson(2), dist_missing()
  )
  parts <- point_mass_parts(x)
  expect_equal(parts$whole, c(TRUE, FALSE, FALSE, FALSE, TRUE, TRUE))
  expect_equal(parts$n, c(NA, NA, 3L, NA, NA, NA))
  expect_equal(split_total(x), rep(1, 6))
  o <- order(parts$id, parts$x)
  expect_equal(parts$id[o], c(2, 3, 3, 3, 4, 4))
  expect_equal(parts$x[o], c(1.5, 1, 2, 4, 0, 3))
  expect_equal(parts$p[o], c(0.2, 1 / 3, 1 / 3, 1 / 3, 0.2, 0.6))
})

test_that("the parts of truncated distributions are within the bounds", {
  x <- dist_truncated(dist_inflated(dist_normal(), 0.2, 0.5), c(-1, 1), 2)
  parts <- point_mass_parts(x)
  within <- 0.8 * (pnorm(2) - pnorm(-1))
  expect_equal(parts$p, 0.2 / (0.2 + within))
  expect_equal(split_total(x), c(1, 1))
})

test_that("what remains without point masses is a distribution", {
  x <- dist_transformed(dist_normal(), function(x) pmax(x, 0))
  parts <- point_mass_parts(x)
  expect_equal(c(parts$x, parts$p), c(0, 0.5), tolerance = 1e-6)
  p <- c(0.01, 0.3, 0.9)
  q <- qnorm(0.5 + p / 2)
  expect_equal(quantile(parts$rest, p)[[1]], q, tolerance = 1e-5)
  expect_equal(cdf(parts$rest, q)[[1]], p, tolerance = 1e-5)
  expect_equal(cdf(parts$rest, q, tail = "upper")[[1]], 1 - p, tolerance = 1e-5)
})

test_that("moments use the parts of a distribution", {
  x <- dist_inflated(dist_gamma(2, 1), 0.3)
  g <- function(x) x^2 + 1
  m <- 0.3 + 0.7 * 7
  expect_equal(mean(dist_transformed(x, g)), m, tolerance = 1e-6)
  expect_equal(variance(dist_transformed(x, g)), 0.3 + 0.7 * (120 + 12 + 1) - m^2, tolerance = 1e-5)
  y <- c(0.3, 1, 2.5, 4)
  s <- dist_transformed(dist_sample(list(y)), g)
  expect_equal(c(mean(s), variance(s)), c(mean(g(y)), var(g(y))))
  t <- dist_truncated(dist_sample(list(y)), 0.5, 3)
  expect_equal(c(mean(t), variance(t)), c(mean(y[2:3]), var(y[2:3])))

  # Divergence in one direction, and undefined values
  suppressWarnings({
    expect_equal(mean(log(dist_inflated(dist_gamma(2, 1), 0.3))), -Inf)
    expect_equal(variance(log(dist_inflated(dist_gamma(2, 1), 0.3))), NA_real_)
  })

  # The bounds have too little probability to be computed
  x <- dist_mixture(dist_normal(0, 1), dist_normal(1, 1), weights = c(0.5, 0.5))
  expect_equal(suppressWarnings(mean(dist_truncated(x, 45))), NA_real_)
})

test_that("non-monotonic transformations include all parts", {
  x <- dist_inflated(dist_normal(), 0.3, -2)
  expect_equal(point_mass_at(x^2, 4), 0.3)
  expect_equal(cdf(x^2, 1), 0.7 * (2 * pnorm(1) - 1))
  expect_equal(quantile(x^2, 0.95), 4)
  m <- dist_mixture(dist_normal(), dist_degenerate(2), weights = c(0.6, 0.4))
  expect_equal(cdf((m - 1)^2, 1), 0.4 + 0.6 * (pnorm(2) - pnorm(0)))
  expect_equal(format(support(x^2)), "[0,Inf)")
})

test_that("point masses which can't be found give missing values", {
  env <- list2env(list(
    dhalf = function(x, size) dbinom(2 * x, size, 0.5),
    phalf = function(q, size) pbinom(2 * q, size, 0.5),
    qhalf = function(p, size) qbinom(p, size, 0.5) / 2,
    rhalf = function(n, size) rbinom(n, size, 0.5) / 2
  ))
  x <- abs(dist_inflated(dist_normal(), 0.3) + dist_wrap("half", size = 40, package = env, discrete = FALSE) - 10)
  expect_warning(p <- cdf(x, 1), "accurately")
  expect_equal(p, NA_real_)
  expect_warning(q <- quantile(x, 0.5), "accurately")
  expect_equal(q, NA_real_)
  expect_warning(d <- density(x, 1), "accurately")
  expect_equal(d, NA_real_)
  p <- suppressWarnings(cdf(c(x, abs(dist_normal())), 1))
  expect_equal(p, c(NA, 2 * pnorm(1) - 1))
})

test_that("point_mass_at() is the jump in the cdf of any family", {
  env <- list2env(list(
    dzi = function(x, pi, at) (1 - pi) * dnorm(x),
    pzi = function(q, pi, at) pi * (q >= at) + (1 - pi) * pnorm(q),
    qzi = function(p, pi, at) {
      below <- (1 - pi) * pnorm(at)
      ifelse(p < below, qnorm(pmin(p / (1 - pi), 1)), pmax(at, qnorm(pmin(pmax((p - pi) / (1 - pi), 0), 1))))
    },
    rzi = function(n, pi, at) ifelse(runif(n) < pi, at, rnorm(n))
  ))
  x <- dist_wrap("zi", pi = c(0.01, 0.3), at = 0.7, package = env)
  expect_equal(point_mass_at(x, 0.7), c(0.01, 0.3))
  expect_equal(point_mass_at(x, 0.5), c(0, 0))
  expect_equal(point_mass_parts(x)$p, c(0.01, 0.3))
  expect_equal(mean(x < 0.7), (1 - c(0.01, 0.3)) * pnorm(0.7))

  # Continuous distributions with infinite densities, or which are very narrow
  x <- c(dist_beta(2, c(0.05, 0.5)), dist_gamma(0.02, 1), dist_normal(1, c(1e-12, 1e-6)))
  expect_equal(point_mass_at(x, c(1, 1, 0, 1, 1)), rep(0, 5))

  # Transformed distributions on the integers within others
  x <- exp(dist_poisson(2))
  expect_equal(point_mass_at(dist_truncated(x, 1, 60), exp(2)), dpois(2, 2) / ppois(4, 2))
  expect_equal(point_mass_at(dist_mixture(x, dist_normal(), weights = c(0.4, 0.6)), exp(2)), 0.4 * dpois(2, 2))
  expect_equal(point_mass_at(dist_sample(list(c(1, NA, 1, 2))), 1), 2 / 3)
})

test_that("sums have the point masses of their terms", {
  x <- dist_inflated(dist_normal(), 0.3, 1) + dist_inflated(dist_normal(), 0.2)
  exact <- dist_mixture(
    dist_degenerate(1), dist_normal(1, 1), dist_normal(0, 1), dist_normal(0, sqrt(2)),
    weights = c(0.06, 0.24, 0.14, 0.56)
  )
  q <- c(-1, 0.999, 1, 1.001, 2)
  expect_equal(cdf(x, q), cdf(exact, q), tolerance = 1e-4)
  expect_equal(cdf(x, q, tail = "upper"), cdf(exact, q, tail = "upper"), tolerance = 1e-3)
  p <- c(0.1, 0.67, 0.7, 0.72, 0.9)
  expect_equal(quantile(x, p), quantile(exact, p), tolerance = 1e-3)
  expect_equal(quantile(x, 0.7), 1)
  expect_equal(point_mass_at(x, c(1, 0)), c(0.06, 0))
  expect_equal(mean(x < 1), mean(exact < 1), tolerance = 1e-4)
  expect_equal(cdf(abs(x), 1), cdf(abs(exact), 1), tolerance = 1e-4)
  parts <- point_mass_parts(x)
  expect_equal(c(parts$x, parts$p, parts$rest_p), c(1, 0.06, 0.94))

  # Point masses at the limit of the support
  x <- dist_inflated(dist_exponential(1), 0.3) + dist_inflated(dist_exponential(1), 0.4)
  expect_equal(cdf(x, 0), 0.12)
  expect_equal(cdf(x, 1), 0.12 + 0.46 * pexp(1) + 0.42 * pgamma(1, 2), tolerance = 1e-3)
  expect_equal(quantile(x, c(0.05, 0.12))[[1]], c(0, 0))
  expect_equal(format(support(x)), "[0,Inf)")

  # Distributions on the integers
  x <- dist_inflated(dist_normal(), 0.3, 1) + dist_poisson(2)
  expect_equal(point_mass_at(x, 0:3), 0.3 * dpois(-1:2, 2))
  expect_equal(cdf(x, 2), 0.3 * ppois(1, 2) + 0.7 * sum(dpois(0:40, 2) * pnorm(2 - 0:40)), tolerance = 1e-4)

  # Only point masses
  x <- dist_sample(list(c(0.5, 1, 2))) + dist_poisson(2)
  expect_equal(quantile(x, c(0.04, 0.05, 0.1))[[1]], c(0.5, 1, 1.5))

  # None, as one of the terms is continuous
  x <- dist_inflated(dist_normal(), 0.3) + dist_gamma(2, 1)
  expect_true(point_mass_parts(x)$whole)
  expect_equal(point_mass_at(x, 0), 0)
})

test_that("the point masses of monotonic transformations are transformed", {
  x <- exp(dist_inflated(dist_normal(), 0.3, 1))
  parts <- point_mass_parts(x)
  expect_equal(c(parts$x, parts$p, parts$rest_p), c(exp(1), 0.3, 0.7))
  expect_equal(cdf(parts$rest, 2), pnorm(log(2)))

  parts <- point_mass_parts(dist_poisson(3) / 2)
  expect_equal(parts$x[1:3], c(0, 0.5, 1))
  expect_equal(parts$p[1:3], dpois(0:2, 3))
  expect_length(parts$rest, 0)
  # On the integers
  expect_true(point_mass_parts(dist_poisson(3) + 1)$whole)

  x <- dist_inflated(dist_normal(), 0.3) - dist_inflated(dist_normal(), 0.2, 1)
  expect_equal(point_mass_at(x, -1), 0.06)
})
