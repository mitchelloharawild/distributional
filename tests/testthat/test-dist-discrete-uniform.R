test_that("Discrete uniform distribution", {
  dist <- dist_discrete_uniform(1, 6)

  # display
  expect_equal(format(dist), "DU(1, 6)")
  expect_equal(format(support(dist)), "{1,2,...,6}")

  # errors
  expect_error(dist_discrete_uniform(2, 1), "greater than max")
  expect_error(dist_discrete_uniform(0.5, 1))

  # Reference values from extraDistr
  expect_equal(density(dist, c(0, 1, 6, 7))[[1]], c(0, 1, 1, 0) / 6)
  expect_equal(density(dist, 1.5), 0)
  expect_equal(cdf(dist, c(-Inf, 0, 1, 3.5, 6, Inf))[[1]], c(0, 0, 1, 3, 6, 6) / 6)
  expect_equal(cdf(dist, c(0, 1, 6), tail = "upper")[[1]], c(6, 5, 0) / 6)
  expect_equal(mean(dist), 3.5)
  expect_equal(variance(dist), 35 / 12)
  expect_equal(skewness(dist), 0)
  expect_equal(kurtosis(dist), -1.268571, tolerance = 1e-6)
  expect_true(is_dist_symmetric(dist))
})

test_that("Discrete uniform quantile() inverts cdf()", {
  for (n in c(1, 6, 10, 49)) {
    d <- dist_discrete_uniform(-3, n - 4)
    k <- seq(-3, n - 4)
    expect_identical(quantile(d, cdf(d, k)[[1]])[[1]], as.integer(k))
    expect_identical(quantile(d, cdf(d, k, tail = "upper")[[1]], tail = "upper")[[1]], as.integer(k))
    expect_identical(quantile(d, c(0, 1))[[1]], as.integer(range(k)))
  }
  expect_equal(quantile(d, c(-1, 2, NA))[[1]], c(NA_integer_, NA, NA))
})

test_that("Discrete uniform over the range of integers", {
  d <- dist_discrete_uniform(-.Machine$integer.max, .Machine$integer.max)
  expect_equal(mean(d), 0)
  expect_equal(cdf(d, 0), 0.5, tolerance = 1e-9)
  expect_equal(quantile(d, 1), .Machine$integer.max)
  expect_false(anyNA(generate(d, 100)[[1]]))
})

test_that("Discrete uniform with a single value", {
  d <- dist_discrete_uniform(2, 2)
  expect_equal(c(mean(d), variance(d), density(d, 2)), c(2, 0, 1))
  expect_equal(kurtosis(d), NaN)
})

test_that("Discrete uniform methods are vectorised over distributions", {
  x <- dist_discrete_uniform(0:2, c(3, 9, 40))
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
