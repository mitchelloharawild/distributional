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

  # The moments of a transformed distribution need the tails
  expect_equal(mean(exp(dist[1])), NA_real_)
  dist <- dist_quantile(list(9 + z), list(p), scale = "probit", tails = "linear")
  expect_equal(mean(exp(dist)), exp(9 + 0.03^2 / 2), tolerance = 1e-5)
  expect_equal(
    variance(exp(dist)), expm1(0.03^2) * exp(18 + 0.03^2), tolerance = 0.01
  )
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

test_that("Interpolation options work with the types and regions of distributions", {
  p <- seq(0.01, 0.99, by = 0.01)
  dist <- c(
    dist_quantile(list(qnorm(p)), list(p)),
    dist_quantile(list(qnorm(p)), list(p), interpolate = "monotone", scale = "probit", tails = "linear"),
    dist_quantile(list(qnorm(p)), list(p), scale = "probit", tails = "linear", lower = 0)
  )
  # Probability below 0 is placed at 0
  expect_equal(is_dist_continuous(dist), c(TRUE, TRUE, FALSE))
  expect_equal(mean(dist[3]), dnorm(0), tolerance = 1e-4)
  expect_equal(variance(dist)[2], 1, tolerance = 1e-6)
  region <- hilo(hdr(dist[2], 95))[[1]]
  expect_equal(c(region$lower, region$upper), qnorm(c(0.025, 0.975)), tolerance = 1e-3)
})
