test_that("Log-logistic distribution", {
  dist <- dist_loglogistic(5, 2)

  # display
  expect_equal(format(dist), "LLogis(5, 2)")
  expect_equal(format(support(dist)), "(0,Inf)")

  # errors
  expect_error(dist_loglogistic(0, 1), "positive")
  expect_error(dist_loglogistic(1, 0), "positive")

  # Reference values from actuar
  expect_equal(density(dist, c(1, 2, 4))[[1]], c(0.1469238, 0.625, 0.03673095), tolerance = 1e-6)
  expect_equal(cdf(dist, c(1, 2, 4))[[1]], c(0.03030303, 0.5, 0.9696970), tolerance = 1e-6)
  expect_equal(density(dist, 4, log = TRUE), log(density(dist, 4)))
  expect_equal(mean(dist), 2.137919, tolerance = 1e-6)
  expect_equal(variance(dist), 0.7145294, tolerance = 1e-6)
  expect_equal(skewness(dist), 2.485276, tolerance = 1e-6)
  expect_equal(kurtosis(dist), 26.55619, tolerance = 1e-6)
})

test_that("Log-logistic moments that don't exist", {
  dist <- dist_loglogistic(c(0.5, 1, 1.5, 2, 3, 4), 1)
  expect_equal(is.finite(mean(dist)), c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(mean(dist)[1:2], c(Inf, Inf))
  expect_equal(variance(dist)[1:4], c(NA, NA, Inf, Inf))
  expect_equal(is.na(skewness(dist)), c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(is.na(kurtosis(dist)), rep(TRUE, 6))
})

test_that("Log-logistic at the limits of its support", {
  dist <- dist_loglogistic(c(0.5, 1, 2), 2)
  expect_equal(density(dist, 0), c(Inf, 0.5, 0))
  expect_equal(density(dist, -1), c(0, 0, 0))
  expect_equal(density(dist, Inf), c(0, 0, 0))
  expect_equal(cdf(dist, -1), c(0, 0, 0))
  expect_equal(cdf(dist, -1, tail = "upper"), c(1, 1, 1))
  expect_equal(quantile(dist, c(0, 1))[[1]], c(0, Inf))
  p <- c(1e-200, 0.3, 0.99)
  expect_equal(cdf(dist[3], quantile(dist[3], p, tail = "upper")[[1]], tail = "upper")[[1]] / p, c(1, 1, 1))
  expect_equal(quantile(dist, log(0.3), log = TRUE), quantile(dist, 0.3))
  expect_equal(cdf(dist, 3, log = TRUE), log(cdf(dist, 3)))
})

test_that("Log-logistic and logistic distributions are related by log() and exp()", {
  dist <- dist_loglogistic(c(2, 5), c(1, 3))
  expect_equal(unique(family(log(dist))), "logistic")
  expect_equal(unique(family(exp(log(dist)))), "loglogistic")
  expect_equal(quantile(exp(log(dist)), 0.3), quantile(dist, 0.3))
  expect_equal(quantile(log(dist), 0.3), log(quantile(dist, 0.3)))
  expect_equal(quantile(log(dist, 10), 0.3), log10(quantile(dist, 0.3)))
  expect_equal(quantile(log2(dist), 0.3), log2(quantile(dist, 0.3)))
  expect_equal(quantile(log10(dist), 0.3), log10(quantile(dist, 0.3)))
  expect_equal(quantile(log(dist, 0.5), 0.3), log(quantile(dist, 0.7), 0.5))
  expect_equal(unique(family(sqrt(dist))), "transformed")
  expect_equal(unique(family(sqrt(exp(dist_logistic(1, 0.1))))), "transformed")
  expect_equal(family(tanh(dist_logistic(1, 0.1))), "transformed")
})

test_that("Log-logistic methods are vectorised over distributions", {
  x <- dist_loglogistic(c(8, 9, 12), c(1, 2, 3))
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
