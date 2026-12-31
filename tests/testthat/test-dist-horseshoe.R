test_that("Horseshoe distribution - format and structure", {
  dist <- dist_horseshoe(lambda = c(0.5, 1, 2), tau = 1)

  # length
  expect_length(dist, 3L)

  # format
  expect_equal(format(dist), c("HS(0.5, 1)", "HS(1.0, 1)", "HS(2.0, 1)"))
})

test_that("Horseshoe distribution - density", {
  lambda <- 1
  tau <- 1
  dist <- dist_horseshoe(lambda = lambda, tau = tau)

  x_vals <- c(-2, -1, 0, 1, 2)

  expect_equal(
    density(dist, x_vals)[[1]],
    LaplacesDemon::dhs(x_vals, lambda, tau)
  )
  expect_equal(
    density(dist, x_vals, log = TRUE)[[1]],
    LaplacesDemon::dhs(x_vals, lambda, tau, log = TRUE)
  )
})

test_that("Horseshoe distribution - support", {
  dist <- dist_horseshoe(lambda = 1, tau = 1)
  s <- support(dist)

  expect_s3_class(s, "support_region")
  expect_equal(format(s), "R")
})

test_that("Horseshoe distribution - generate", {
  dist <- dist_horseshoe(lambda = 1, tau = 1)

  set.seed(42)
  samples <- generate(dist, 100)[[1]]

  expect_length(samples, 100L)
  expect_type(samples, "double")
  # Horseshoe is symmetric around 0 -- large sample mean should be near 0
  expect_lt(abs(mean(samples)), 1)
})

test_that("Horseshoe distribution - input validation", {
  expect_error(
    dist_horseshoe(lambda = -1, tau = 1),
    "lambda"
  )
  expect_error(
    dist_horseshoe(lambda = 0, tau = 1),
    "lambda"
  )
  expect_error(
    dist_horseshoe(lambda = 1, tau = -1),
    "tau"
  )
  expect_error(
    dist_horseshoe(lambda = 1, tau = 0),
    "tau"
  )
})

test_that("Horseshoe distribution - heavier tails with larger lambda", {
  # With larger lambda the density at x=0 is lower (more spread),
  # but the tails are heavier
  dist_narrow <- dist_horseshoe(lambda = 0.1, tau = 1)
  dist_wide   <- dist_horseshoe(lambda = 5,   tau = 1)

  # Larger lambda => lower peak at 0
  expect_gt(density(dist_narrow, 0), density(dist_wide, 0))
})

test_that("Horseshoe distribution - larger tau scales distribution", {
  dist_small <- dist_horseshoe(lambda = 1, tau = 0.5)
  dist_large <- dist_horseshoe(lambda = 1, tau = 2)

  # Larger tau => more spread => lower peak at 0
  expect_gt(density(dist_small, 0), density(dist_large, 0))
})

test_that("Horseshoe distribution is vectorised over several distributions", {
  dist <- dist_horseshoe(c(0.5, 1, 2), c(1, 2, 3))
  at <- c(-1, 0, 1)

  expect_equal(density(dist, list(at))[[1]], LaplacesDemon::dhs(at, c(0.5, 1, 2), c(1, 2, 3)))
  expect_equal(vec_size(support(dist)), 3L)

  # generate() returns one draw vector per distribution
  set.seed(1)
  draws <- generate(dist, list(c(2L, 0L, 5L)))
  expect_equal(lengths(draws), c(2L, 0L, 5L))

  expect_equal(cdf(dist, 0), rep(0.5, 3))
})

test_that("Horseshoe distribution - quantile and cdf", {
  lambda <- c(0.5, 1, 2, 3)
  tau <- c(1, 1, 3, 0.1)
  dist <- dist_horseshoe(lambda, tau)
  p <- c(0, 0.01, 0.3, 0.5, 0.975, 1)
  q <- c(-Inf, -3, 0, 1, Inf)

  for (i in seq_along(dist)) {
    sigma <- lambda[i] * tau[i]
    expect_equal(quantile(dist, p)[[i]], qnorm(p, 0, sigma))
    expect_equal(quantile(dist, p, tail = "upper")[[i]], qnorm(p, 0, sigma, lower.tail = FALSE))
    expect_equal(quantile(dist, log(p), log = TRUE)[[i]], qnorm(p, 0, sigma))
    expect_equal(cdf(dist, q)[[i]], pnorm(q, 0, sigma))
    expect_equal(cdf(dist, q, tail = "upper")[[i]], pnorm(q, 0, sigma, lower.tail = FALSE))
    expect_equal(cdf(dist, q, log = TRUE)[[i]], pnorm(q, 0, sigma, log.p = TRUE))
  }
  expect_equal(quantile(dist, 0), rep(-Inf, 4))
  expect_equal(quantile(dist, 1), rep(Inf, 4))
})

test_that("Horseshoe distribution - density, cdf and draws are consistent", {
  dist <- dist_horseshoe(c(0.5, 2, 3), c(1, 3, 0.1))

  set.seed(1)
  draws <- generate(dist, 1e4)
  for (i in seq_along(dist)) {
    area <- integrate(function(x) density(dist[i], x)[[1]], -Inf, 0.4)$value
    expect_equal(cdf(dist[i], 0.4), area, tolerance = 1e-5)
    expect_equal(mean(draws[[i]] <= 0.4), cdf(dist[i], 0.4), tolerance = 0.05)
  }
})

test_that("Horseshoe distribution - moments", {
  dist <- dist_horseshoe(c(0.001, 1, 2, NA), c(1, 1, 3, 1))

  expect_equal(mean(dist), rep(0, 4))
  expect_equal(variance(dist), c(1e-6, 1, 36, NA))
  expect_equal(skewness(dist), rep(0, 4))
  expect_equal(kurtosis(dist), rep(0, 4))
  expect_equal(has_symmetry(dist), rep(TRUE, 4))
})
