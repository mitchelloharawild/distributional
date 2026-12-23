test_that("Poisson-Binomial distribution", {
  dist <- dist_poisson_binomial(list(c(0.1, 0.4, 0.7, 0.9)))

  # display
  expect_equal(format(dist), "PoisBinom(4)")
  expect_equal(format(support(dist)), "{0,1,...,4}")

  # errors
  expect_error(dist_poisson_binomial(c(0.1, 0.2)), "must be a list")
  expect_error(dist_poisson_binomial(list(c(0.1, 1.2))), "between 0 and 1")

  # Reference values from the PoissonBinomial package
  expect_equal(density(dist, c(0, 2, 4))[[1]], c(0.0162, 0.4842, 0.0252))
  expect_equal(cdf(dist, c(0, 2, 4))[[1]], c(0.0162, 0.6966, 1))
  expect_equal(density(dist, 2, log = TRUE), log(0.4842))
  expect_equal(density(dist, c(-1, 1.5, 5, NA))[[1]], c(0, 0, 0, NA))
  expect_equal(mean(dist), 2.1)
  expect_equal(variance(dist), 0.63)
  expect_equal(skewness(dist), -0.07199323, tolerance = 1e-6)
  expect_equal(kurtosis(dist), -0.1950113, tolerance = 1e-6)
})

test_that("Poisson-Binomial with equal probabilities is the Binomial distribution", {
  x <- dist_poisson_binomial(list(rep(0.3, 10), rep(0.6, 25), 0.2))
  ref <- dist_binomial(c(10, 25, 1), c(0.3, 0.6, 0.2))
  expect_equal(density(x, 0:26), density(ref, 0:26))
  expect_equal(cdf(x, 0:26), cdf(ref, 0:26))
  expect_equal(cdf(x, 0:26, tail = "upper"), cdf(ref, 0:26, tail = "upper"))
  p <- c(0, 0.01, 0.5, 0.99, 1)
  expect_equal(quantile(x, p), quantile(ref, p))
  expect_equal(quantile(x, p, tail = "upper"), quantile(ref, p, tail = "upper"))
  expect_equal(c(mean(x), variance(x)), c(mean(ref), variance(ref)))
  expect_equal(c(skewness(x), kurtosis(x)), c(skewness(ref), kurtosis(ref)))
})

test_that("Poisson-Binomial with certain trials", {
  d <- dist_poisson_binomial(list(c(1, 1, 0.5, 0)))
  expect_equal(density(d, 0:4)[[1]], c(0, 0, 0.5, 0.5, 0))
  expect_equal(quantile(d, c(0, 1))[[1]], c(2, 3))
  expect_equal(vctrs::field(support(d), "lim")[[1]], c(2, 3))

  # No trials, or a missing probability
  d <- dist_poisson_binomial(list(numeric(), c(0.5, NA)))
  expect_equal(density(d, 0), c(1, NA))
  expect_equal(cdf(d, 0), c(1, NA))
  expect_equal(quantile(d, 0.5), c(0, NA))
  expect_equal(mean(d), c(0, NA))
})

test_that("Poisson-Binomial methods are vectorised over distributions", {
  x <- dist_poisson_binomial(list(c(0.1, 0.4, 0.7), c(0.5, 0.2), seq(0, 1, by = 0.05)))
  n <- length(x)

  expect_length(support(x), n)
  expect_length(hdr(x), n)
  expect_equal(density(x, 2), vapply(seq_len(n), function(i) density(x[i], 2), numeric(1L)))
  expect_equal(cdf(x, 2), vapply(seq_len(n), function(i) cdf(x[i], 2), numeric(1L)))
  expect_equal(quantile(x, 0.3), vapply(seq_len(n), function(i) quantile(x[i], 0.3), integer(1L)))

  # generate() returns one draw vector per distribution
  set.seed(1)
  expect_equal(lengths(generate(x, list(c(2L, 0L, 5L)))), c(2L, 0L, 5L))
  draws <- generate(x, 1e5)
  expect_equal(vapply(draws, mean, numeric(1L)), mean(x), tolerance = 0.02)
  expect_equal(vapply(draws, var, numeric(1L)), variance(x), tolerance = 0.02)
})
