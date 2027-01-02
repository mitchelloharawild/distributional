test_that("Triangular distribution", {
  dist <- dist_triangular(0, 4, 1)

  # display
  expect_equal(format(dist), "Tri(0, 4, 1)")
  expect_equal(format(support(dist)), "[0,4]")

  # errors
  expect_error(dist_triangular(1, 1), "less than max")
  expect_error(dist_triangular(0, 1, 2), "between min and max")

  # Reference values from extraDistr
  expect_equal(density(dist, c(0.5, 1, 3))[[1]], c(0.25, 0.5, 1 / 6))
  expect_equal(cdf(dist, c(0.5, 1, 3))[[1]], c(0.0625, 0.25, 0.9166667), tolerance = 1e-6)
  expect_equal(mean(dist), 5 / 3)
  expect_equal(variance(dist), 0.7222222, tolerance = 1e-6)
  expect_equal(skewness(dist), 0.4224040, tolerance = 1e-6)
  expect_equal(kurtosis(dist), -0.6)

  # The mode defaults to the midpoint
  expect_equal(format(dist_triangular(0, c(1, 4))), c("Tri(0, 1, 0.5)", "Tri(0, 4, 2.0)"))
  expect_equal(is_dist_symmetric(dist_triangular(0, 4, c(1, 2))), c(FALSE, TRUE))
})

test_that("Triangular distribution with the mode at a limit", {
  dist <- dist_triangular(0, 2, c(0, 2))
  expect_equal(density(dist, c(-1, 0, 1, 2, 3)), list(c(0, 1, 0.5, 0, 0), c(0, 0, 0.5, 1, 0)))
  expect_equal(cdf(dist, c(-1, 0, 1, 2, 3)), list(c(0, 0, 0.75, 1, 1), c(0, 0, 0.25, 1, 1)))
  expect_equal(quantile(dist, c(0, 0.25, 1)), list(c(0, 2 - sqrt(3), 2), c(0, 1, 2)))
  expect_equal(skewness(dist), c(1, -1) * 2 * sqrt(2) / 5)
})

test_that("Triangular cdf() and quantile() are inverses in both tails", {
  p <- c(1e-20, 0.01, 0.25, 0.5, 0.99)
  d <- dist_triangular(0, 4, 1)
  expect_equal(cdf(d, quantile(d, p)[[1]])[[1]] / p, rep(1, 5))
  # The upper limit is at 0, so that small distances from it can be represented
  d <- dist_triangular(-4, 0, -3)
  expect_equal(cdf(d, quantile(d, p, tail = "upper")[[1]], tail = "upper")[[1]] / p, rep(1, 5))
})

test_that("Triangular methods are vectorised over distributions", {
  x <- dist_triangular(0:2, c(3, 4, 6), c(1, 4, 4))
  n <- length(x)

  expect_length(support(x), n)
  expect_length(skewness(x), n)
  expect_length(kurtosis(x), n)
  expect_length(hdr(x), n)
  expect_equal(density(x, 2.5), vapply(seq_len(n), function(i) density(x[i], 2.5), numeric(1L)))
  expect_equal(cdf(x, 2.5), vapply(seq_len(n), function(i) cdf(x[i], 2.5), numeric(1L)))
  expect_equal(quantile(x, 0.3), vapply(seq_len(n), function(i) as.numeric(quantile(x[i], 0.3)), numeric(1L)))

  # generate() returns one draw vector per distribution
  set.seed(1)
  expect_equal(lengths(generate(x, list(c(2L, 0L, 5L)))), c(2L, 0L, 5L))
  draws <- generate(x, 1e5)
  expect_equal(vapply(draws, mean, numeric(1L)), mean(x), tolerance = 0.03)
  expect_equal(vapply(draws, var, numeric(1L)), variance(x), tolerance = 0.03)
})
