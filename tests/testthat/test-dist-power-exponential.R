test_that("Power exponential distribution", {
  dist <- dist_power_exponential(1, 2, 1.5)

  # display
  expect_equal(format(dist), "PE(1, 2, 1.5)")
  expect_equal(format(support(dist)), "R")

  # errors
  expect_error(dist_power_exponential(0, 0, 1), "positive")
  expect_error(dist_power_exponential(0, 1, 0), "positive")

  # Reference values from LaplacesDemon
  expect_equal(density(dist, c(-2, 1, 4))[[1]], c(0.06209844, 0.2113395, 0.06209844), tolerance = 1e-6)
  expect_equal(cdf(dist, c(-2, 1, 4))[[1]], c(0.08596755, 0.5, 0.9140324), tolerance = 1e-6)
  expect_equal(density(dist, 4, log = TRUE), log(density(dist, 4)))
  expect_equal(mean(dist), 1)
  expect_equal(variance(dist), 5.072147, tolerance = 1e-6)
  expect_equal(skewness(dist), 0)
  expect_equal(kurtosis(dist), 0.7619542, tolerance = 1e-6)
  expect_true(is_dist_symmetric(dist))
})

test_that("Power exponential includes the Laplace and normal distributions", {
  x <- c(-12, -1, 0.5, 1, 3)
  pe <- dist_power_exponential(0.5, 2, 1:2)
  ref <- c(dist_laplace(0.5, 2), dist_normal(0.5, 2))
  expect_equal(density(pe, x), density(ref, x))
  expect_equal(cdf(pe, x), cdf(ref, x))
  expect_equal(cdf(pe, x + 30, tail = "upper"), cdf(ref, x + 30, tail = "upper"), tolerance = 1e-12)
  expect_equal(quantile(pe, c(0, 1e-9, 0.3, 0.5, 1)), quantile(ref, c(0, 1e-9, 0.3, 0.5, 1)))
  expect_equal(quantile(pe, 1e-9, tail = "upper"), quantile(ref, 1e-9, tail = "upper"))
  expect_equal(variance(pe), variance(ref))
  expect_equal(kurtosis(pe), c(3, 0))
})

test_that("Power exponential methods are vectorised over distributions", {
  x <- dist_power_exponential(1:3, c(1, 2, 3), c(1, 1.5, 4))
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
