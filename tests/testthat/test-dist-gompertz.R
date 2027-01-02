test_that("Gompertz distribution", {
  dist <- dist_gompertz(0.5, 0.1)

  # display
  expect_equal(format(dist), "Gompertz(0.5, 0.1)")
  expect_equal(format(support(dist)), "[0,Inf)")

  # errors
  expect_error(dist_gompertz(0, 1), "positive")
  expect_error(dist_gompertz(1, 0), "positive")

  # Reference values from extraDistr
  expect_equal(density(dist, c(1, 3, 6))[[1]], c(0.1448105, 0.2233706, 0.04417075), tolerance = 1e-6)
  expect_equal(cdf(dist, c(1, 3, 6))[[1]], c(0.1216800, 0.5015928, 0.9780087), tolerance = 1e-6)
  expect_equal(density(dist, 3, log = TRUE), log(density(dist, 3)))
  expect_equal(cdf(dist, 3, log = TRUE), log(cdf(dist, 3)))
  expect_equal(mean(dist), 2.986697, tolerance = 1e-6)

  # The moments match numerical integration
  for (d in list(dist_gompertz(0.5, 0.1), dist_gompertz(2, 3))) {
    m <- function(f) integrate(function(v) f(v) * density(d, v)[[1]], 0, 40, rel.tol = 1e-9)$value
    mu <- m(identity)
    s <- sqrt(m(function(v) (v - mu)^2))
    expect_equal(mean(d), mu, tolerance = 1e-6)
    expect_equal(variance(d), s^2, tolerance = 1e-6)
    expect_equal(skewness(d), m(function(v) ((v - mu) / s)^3), tolerance = 1e-5)
    expect_equal(kurtosis(d), m(function(v) ((v - mu) / s)^4) - 3, tolerance = 1e-5)
  }
})

test_that("Gompertz moments for extreme parameters", {
  # The mean is exp(r) E1(r) / shape for r = rate / shape, which is
  # approximately (-digamma(1) - log(r)) / shape for small r
  expect_equal(mean(dist_gompertz(1, 1e-12)), digamma(1) + 12 * log(10), tolerance = 1e-9)
  expect_equal(variance(dist_gompertz(1, 1e-12)), pi^2 / 6, tolerance = 1e-8)
  # The exponential distribution is the limit for small shapes
  d <- dist_gompertz(1e-9, 2)
  expect_equal(c(mean(d), variance(d), skewness(d), kurtosis(d)), c(0.5, 0.25, 2, 6), tolerance = 1e-7)
})

test_that("Gompertz tails", {
  dist <- dist_gompertz(0.5, 0.1)
  expect_equal(density(dist, c(-1, 0, Inf))[[1]], c(0, 0.1, 0))
  expect_equal(cdf(dist, c(-1, 0, Inf))[[1]], c(0, 0, 1))
  p <- c(1e-200, 1e-10, 0.3, 0.99)
  expect_equal(cdf(dist, quantile(dist, p)[[1]])[[1]] / p, rep(1, 4))
  expect_equal(cdf(dist, quantile(dist, p, tail = "upper")[[1]], tail = "upper")[[1]] / p, rep(1, 4))
  expect_equal(quantile(dist, c(0, 1))[[1]], c(0, Inf))
})

test_that("Gompertz methods are vectorised over distributions", {
  x <- dist_gompertz(c(0.1, 0.5, 1), c(0.05, 0.1, 1))
  n <- length(x)

  expect_length(support(x), n)
  expect_length(skewness(x), n)
  expect_length(kurtosis(x), n)
  expect_length(hdr(x), n)
  expect_equal(density(x, 2), vapply(seq_len(n), function(i) density(x[i], 2), numeric(1L)))
  expect_equal(cdf(x, 2), vapply(seq_len(n), function(i) cdf(x[i], 2), numeric(1L)))
  expect_equal(quantile(x, 0.3), vapply(seq_len(n), function(i) as.numeric(quantile(x[i], 0.3)), numeric(1L)))

  # generate() returns one draw vector per distribution
  set.seed(1)
  expect_equal(lengths(generate(x, list(c(2L, 0L, 5L)))), c(2L, 0L, 5L))
  draws <- generate(x, 1e5)
  expect_equal(vapply(draws, mean, numeric(1L)), mean(x), tolerance = 0.03)
  expect_equal(vapply(draws, var, numeric(1L)), variance(x), tolerance = 0.03)
})
