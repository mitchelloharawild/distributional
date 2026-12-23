test_that("Generalised Gamma distribution", {
  dist <- dist_generalised_gamma(2, 1.5, 2)

  # display
  expect_equal(format(dist), "GenGamma(2, 1.5, 2)")
  expect_equal(format(support(dist)), "(0,Inf)")

  # errors
  expect_error(dist_generalised_gamma(0, 1, 1), "positive")
  expect_error(dist_generalised_gamma(1, 0, 1), "positive")
  expect_error(dist_generalised_gamma(1, 1, 0), "positive")

  # Reference values from actuar
  expect_equal(density(dist, c(1, 3, 6))[[1]], c(0.1316603, 0.2687781, 0.03738036), tolerance = 1e-6)
  expect_equal(cdf(dist, c(1, 3, 6))[[1]], c(0.04955037, 0.5481156, 0.9656868), tolerance = 1e-6)
  expect_equal(density(dist, 3, log = TRUE), log(density(dist, 3)))
  expect_equal(mean(dist), 3.009151, tolerance = 1e-6)
  expect_equal(variance(dist), 2.057644, tolerance = 1e-6)
  expect_equal(skewness(dist), 0.7375295, tolerance = 1e-6)
  expect_equal(kurtosis(dist), 0.6362894, tolerance = 1e-6)
})

test_that("Generalised Gamma special cases", {
  x <- c(-1, 0, 0.5, 2, 6, Inf)
  p <- c(0, 1e-10, 0.3, 0.9, 1)
  expect_same <- function(d, ref) {
    expect_equal(density(d, x), density(ref, x))
    expect_equal(cdf(d, x), cdf(ref, x))
    expect_equal(cdf(d, x, tail = "upper", log = TRUE), cdf(ref, x, tail = "upper", log = TRUE))
    expect_equal(quantile(d, p, tail = "upper"), quantile(ref, p, tail = "upper"))
    expect_equal(mean(d), mean(ref))
    expect_equal(variance(d), variance(ref))
    expect_equal(skewness(d), skewness(ref))
    expect_equal(kurtosis(d), kurtosis(ref))
  }
  expect_same(dist_generalised_gamma(c(0.5, 1, 3), 1, 2), dist_gamma(c(0.5, 1, 3), 1 / 2))
  expect_same(dist_generalised_gamma(1, c(0.5, 1, 3), 2), dist_weibull(c(0.5, 1, 3), 2))
})

test_that("Generalised Gamma methods are vectorised over distributions", {
  x <- dist_generalised_gamma(1:3, c(1, 1.5, 3), c(1, 2, 3))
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
