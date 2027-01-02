test_that("Negative Binomial distribution", {
  dist <- dist_normal(0, 1)
  percentiles <- seq(0.01, 0.99, by = 0.01)
  x <- vapply(percentiles, quantile, double(1L), x = dist)
  dist <- dist_percentile(list(x), list(percentiles*100))

  expect_equal(format(dist), "quantile[99]")

  # quantiles
  expect_equal(quantile(dist, 0.6), stats::qnorm(0.6, 0, 1))
  expect_equal(quantile(dist, 0.61), stats::qnorm(0.61, 0, 1))

  # pdf

  # cdf
  expect_equal(cdf(dist, 0), stats::pnorm(0, 0, 1))
  expect_equal(cdf(dist, 1), stats::pnorm(1, 0, 1), tolerance = 1e-3)

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.6)), 0.6, tolerance = 1e-3)

  # stats
})

test_that("Percentile distributions with grids of different lengths", {
  p1 <- seq(1, 99, by = 1)
  dist <- dist_percentile(
    list(stats::qnorm(p1 / 100), c(0, 1, 2)), list(p1, c(0, 50, 100))
  )

  expect_equal(format(dist), c("quantile[99]", "quantile[3]"))
  expect_equal(quantile(dist, list(c(0.6, 0.25)))[[1]], c(stats::qnorm(0.6), 0.5))
  expect_equal(cdf(dist, list(c(0, 1.5)))[[1]], c(0.5, 0.75))
  expect_equal(cdf(dist, 1, tail = "upper"), c(1 - stats::pnorm(1), 0.5), tolerance = 1e-3)
  expect_equal(mean(dist)[2], 1)
  expect_equal(mean(dist[1]), mean(dist)[1])

  set.seed(1)
  g <- generate(dist, list(c(2, 6)))
  expect_equal(lengths(g), c(2, 6))
  expect_true(all(g[[2]] >= 0 & g[[2]] <= 2))
})

test_that("quantile() at the outermost probabilities with rounding error", {
  p <- seq(0.1, 0.9, by = 0.1)
  x <- stats::qnorm(p, 100, 10)
  for (dist in list(dist_quantile(list(x), list(p)), dist_cdf(list(x), list(p)))) {
    expect_equal(quantile(dist, (1 - 0.8) / 2), x[1])
    expect_equal(quantile(dist, 0.9, tail = "upper"), x[1])
    expect_equal(quantile(dist, 0.1, tail = "upper"), x[9])
    expect_equal(quantile(dist, c(0.05, 0.1 - 1e-9, NA, 0.95))[[1]], rep(NA_real_, 4))

    h <- hilo(-dist, 80)
    expect_equal(vctrs::field(h, "lower"), -x[9])
    expect_equal(vctrs::field(h, "upper"), -x[1])
  }
})

test_that("Variance is calculated from the interpolated quantiles", {
  # Uniform distributions are linear in p, so are exact for any grid
  expect_equal(variance(dist_quantile(list(c(2, 5)), list(c(0, 1)))), 9 / 12)
  expect_equal(variance(dist_quantile(list(c(2, 2.3, 5)), list(c(0, 0.1, 1)))), 9 / 12)

  # Probability beyond the outermost quantiles is placed at them. This is a
  # mixture of 0.25 at -1, 0.5 between -1 and 1, and 0.25 at 1.
  expect_equal(
    variance(dist_quantile(list(c(-1, 1)), list(c(0.25, 0.75)))), 0.5 + 0.5 / 3
  )
  expect_equal(variance(dist_quantile(list(3), list(0.5))), 0)

  # Grids of different lengths, and in any order
  p <- c(0.001, 0.005, seq(0.01, 0.99, by = 0.01), 0.995, 0.999)
  dist <- dist_quantile(list(stats::qnorm(p), c(5, 2)), list(p, c(1, 0)))
  expect_equal(variance(dist), c(1, 9 / 12), tolerance = 0.01)
  expect_equal(covariance(dist), variance(dist))
  expect_equal(variance(dist_percentile(list(c(2, 5)), list(c(0, 100)))), 9 / 12)

  expect_equal(variance(dist_quantile(list(c(1, NA, 3)), list(c(0, 0.5, 1)))), NA_real_)
})

test_that("Variance is accurate when the mean is large compared to the spread", {
  p <- c(0.001, 0.005, seq(0.01, 0.99, by = 0.01), 0.995, 0.999)
  z <- 0.03 * stats::qnorm(p)
  dist <- dist_quantile(list(9 + z, 1e6 + z), list(p, p))
  expect_equal(variance(dist), rep(0.03^2, 2), tolerance = 0.01)
  expect_identical(variance(dist), variance(dist))

  # The mean of a transformed distribution uses the variance
  expect_equal(mean(exp(dist[1])), exp(9 + 0.03^2 / 2), tolerance = 1e-5)
  expect_equal(
    variance(exp(dist[1])), expm1(0.03^2) * exp(18 + 0.03^2), tolerance = 0.01
  )
})
