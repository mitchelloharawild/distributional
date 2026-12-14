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

test_that("Monotone interpolation in the probit scale", {
  p <- seq(0.001, 0.999, length.out = 101)
  dist <- dist_quantile(
    list(stats::qnorm(p), stats::qchisq(p, 3)), list(p, p),
    interpolate = "monotone", scale = "probit", tails = "linear",
    lower = c(-Inf, 0)
  )
  at <- c(-5, -1, 0.3, 2.5, 7)

  # Normal quantiles are linear in the probit scale, so are reproduced
  # exactly, tails included
  expect_equal(unlist(cdf(dist[1], at)), stats::pnorm(at))
  expect_equal(unlist(density(dist[1], at)), stats::dnorm(at))
  expect_equal(unlist(quantile(dist[1], c(1e-6, 0.3))), stats::qnorm(c(1e-6, 0.3)))
  expect_equal(mean(dist[1]), 0)
  expect_equal(variance(dist[1]), 1, tolerance = 1e-6)

  # The cdf is the inverse of the quantile function
  pp <- c(0.002, 0.0137, 0.3, 0.9995)
  for (i in 1:2) {
    expect_equal(unlist(cdf(dist[i], unlist(quantile(dist[i], pp)))), pp)
  }
  expect_equal(unlist(cdf(dist[2], at)), stats::pchisq(at, 3), tolerance = 1e-3)
  expect_equal(unlist(density(dist[2], at)), stats::dchisq(at, 3), tolerance = 1e-2)
  expect_equal(mean(dist[2]), 3, tolerance = 1e-3)
  expect_equal(variance(dist[2]), 6, tolerance = 1e-3)

  # Censored at the lower bound
  expect_equal(quantile(dist[2], 1e-8), 0)
  expect_equal(cdf(dist[2], -1), 0)
  expect_equal(format(support(dist)), c("R", "[0,Inf)"))

  set.seed(1)
  g <- generate(dist, 100)
  expect_equal(lengths(g), c(100, 100))
  expect_true(all(g[[2]] >= 0))
})

test_that("Interpolation options of grid distributions", {
  p <- c(0.1, 0.25, 0.5, 0.75, 0.9)
  x <- stats::qlogis(p)

  # Linear in the logit scale reproduces the logistic distribution
  dist <- dist_quantile(list(x), list(p), scale = "logit", tails = "linear")
  expect_equal(unlist(cdf(dist, c(-4, 0.7, 3))), stats::plogis(c(-4, 0.7, 3)))
  expect_equal(unlist(density(dist, c(-4, 0.7))), stats::dlogis(c(-4, 0.7)))

  # Without tails the distribution is missing beyond the grid
  dist <- dist_quantile(list(x), list(p), interpolate = "monotone")
  expect_equal(unlist(quantile(dist, c(0.05, 0.5))), c(NA, 0))
  expect_true(is.na(mean(dist)))

  # Linear tails in the identity scale are uniform, with finite support
  dist <- dist_quantile(list(c(1, 2, 4)), list(c(0.25, 0.5, 0.75)),
                        interpolate = "monotone", tails = "linear")
  expect_equal(unlist(quantile(dist, c(0, 1))), c(0, 6))
  expect_equal(unlist(cdf(dist, c(-1, 7))), c(0, 1))

  # A flat interval is a point mass, with a right-continuous cdf
  dist <- dist_quantile(list(c(0, 1, 1, 2)), list(c(0.1, 0.3, 0.6, 0.9)),
                        interpolate = "monotone", scale = "probit")
  expect_equal(cdf(dist, 1), 0.6)

  # Options are kept per distribution when combined
  dist <- c(
    dist_quantile(list(x), list(p)),
    dist_quantile(list(x), list(p), scale = "logit", tails = "linear")
  )
  expect_equal(cdf(dist, 0.7), c(stats::approx(x, p, 0.7)$y, stats::plogis(0.7)))

  # dist_cdf() interpolates the cdf, with the quantile function its inverse
  dist <- dist_cdf(list(x), list(p), interpolate = "monotone",
                   scale = "logit", tails = "linear")
  expect_equal(unlist(cdf(dist, c(-4, 0.7, 3))), stats::plogis(c(-4, 0.7, 3)))
  expect_equal(quantile(dist, 0.01), stats::qlogis(0.01))
  expect_equal(cdf(dist, quantile(dist, 0.37)), 0.37)

  dist <- dist_percentile(list(x), list(p * 100), scale = "logit", tails = "linear")
  expect_equal(cdf(dist, 0.7), stats::plogis(0.7))

  expect_error(dist_quantile(list(c(0, 1)), list(c(0, 1)), scale = "probit"),
               "strictly between 0 and 1")
  expect_error(dist_quantile(list(c(0, 1, 2)), list(c(0.1, 0.1, 0.9)),
                             interpolate = "monotone"), "strictly increasing")
  expect_error(dist_quantile(list(c(0, 1)), list(c(0.1, 0.9)), tails = "flat"))
})
