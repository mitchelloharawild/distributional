test_that("Asymmetric Laplace distribution", {
  dist <- dist_asymmetric_laplace(1, 2, 0.5)

  # display
  expect_equal(format(dist), "ALaplace(1, 2, 0.5)")
  expect_equal(format(support(dist)), "R")

  # errors
  expect_error(dist_asymmetric_laplace(0, 0, 1), "positive")
  expect_error(dist_asymmetric_laplace(0, 1, 0), "positive")

  # Reference values from LaplacesDemon
  expect_equal(density(dist, c(0, 1, 5))[[1]], c(0.06876380, 0.2828427, 0.06876380), tolerance = 1e-6)
  expect_equal(cdf(dist, c(0, 1, 5))[[1]], c(0.04862335, 0.2, 0.8055066), tolerance = 1e-6)
  expect_equal(density(dist, 5, log = TRUE), log(density(dist, 5)))
  expect_equal(mean(dist), 3.121320, tolerance = 1e-6)
  expect_equal(variance(dist), 8.5)
  expect_equal(skewness(dist), 1.797617, tolerance = 1e-6)
  expect_equal(kurtosis(dist), 5.335640, tolerance = 1e-6)
  expect_equal(is_dist_symmetric(dist_asymmetric_laplace(0, 1, c(1, 2))), c(TRUE, FALSE))
})

test_that("Asymmetric Laplace cdf() and quantile() are inverses in both tails", {
  p <- c(1e-20, 0.01, 0.2, 0.5, 0.99)
  for (kappa in c(0.5, 1, 3)) {
    d <- dist_asymmetric_laplace(1, 2, kappa)
    expect_equal(cdf(d, quantile(d, p)[[1]])[[1]] / p, rep(1, 5))
    expect_equal(cdf(d, quantile(d, p, tail = "upper")[[1]], tail = "upper")[[1]] / p, rep(1, 5))
    # The location is the kappa^2 / (1 + kappa^2) quantile
    expect_equal(quantile(d, kappa^2 / (1 + kappa^2)), 1)
  }
  expect_equal(quantile(d, c(0, 1))[[1]], c(-Inf, Inf))
  expect_equal(cdf(d, c(-Inf, Inf))[[1]], c(0, 1))
})

test_that("Symmetric asymmetric Laplace is the Laplace distribution", {
  al <- dist_asymmetric_laplace(0.4, 1.7, 1)
  l <- dist_laplace(0.4, 1.7 / sqrt(2))
  x <- seq(-3, 3, by = 0.5)
  expect_equal(density(al, x), density(l, x))
  expect_equal(cdf(al, x), cdf(l, x))
  expect_equal(c(mean(al), variance(al), skewness(al), kurtosis(al)), c(mean(l), variance(l), 0, 3))
})

test_that("Asymmetric Laplace methods are vectorised over distributions", {
  x <- dist_asymmetric_laplace(1:3, c(1, 2, 3), c(0.5, 1, 2))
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
