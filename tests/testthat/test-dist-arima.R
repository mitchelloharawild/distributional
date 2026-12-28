test_that("ARIMA distributions agree with stats::arima()", {
  fit <- stats::arima(log(AirPassengers), c(0, 1, 1), list(order = c(0, 1, 1), period = 12))
  fc <- stats::predict(fit, 24)
  dist <- dist_arima(
    24, d = 1, ma = coef(fit)[1], seasonal_d = 1, seasonal_ma = coef(fit)[2], period = 12,
    sigma = sqrt(fit$sigma2), y = log(AirPassengers), e = residuals(fit)
  )
  expect_equal(format(dist), "ARIMA(0,1,1)(0,1,1)_12[24]")
  expect_equal(mean(dist)[1, ], as.vector(fc$pred), tolerance = 1e-6)
  expect_equal(sqrt(variance(dist))[1, ], as.vector(fc$se), tolerance = 1e-5)

  # With a mean and more past values than are needed
  fit <- stats::arima(lh, c(3, 0, 1), method = "ML")
  b <- coef(fit)
  fc <- stats::predict(fit, 12)
  dist <- dist_arima(12, ar = b[1:3], ma = b[4], sigma = sqrt(fit$sigma2), mu = b[5], y = lh - b[5], e = residuals(fit))
  expect_equal(mean(dist)[1, ], as.vector(fc$pred), tolerance = 1e-8)
  expect_equal(sqrt(variance(dist))[1, ], as.vector(fc$se), tolerance = 1e-8)
})

test_that("seasonal AR terms are multiplied with the other terms", {
  # (1 - 0.5B)(1 - 0.3B^2) = 1 - 0.5B - 0.3B^2 + 0.15B^3
  expect_equal(
    mean(dist_arima(5, ar = 0.5, seasonal_ar = 0.3, period = 2, y = 1:3)),
    mean(dist_arima(5, ar = c(0.5, 0.3, -0.15), y = 1:3))
  )
  # A constant is the drift of a random walk
  expect_equal(mean(dist_arima(3, d = 1, constant = 2, y = 10))[1, ], c(12, 14, 16))
  expect_equal(mean(dist_arima(2, d = 1, mu = 1:2, y = 10))[1, ], c(11, 12))
})

test_that("ARIMA distributions are multivariate normal", {
  skip_if_not_installed("mvtnorm")
  dist <- dist_arima(4, ar = 0.6, d = 1, ma = 0.3, sigma = 2, y = c(3, 5), e = 0.5)
  mvn <- dist_multivariate_normal(list(mean(dist)[1, ]), covariance(dist))
  at <- rbind(c(6, 5, 8, 7))
  expect_equal(density(dist, at), density(mvn, at))
  expect_equal(log_density(dist, at), log_density(mvn, at))
  expect_equal(quantile(dist, 0.9), quantile(mvn, 0.9))
  expect_equal(quantile(dist, 0.9, tail = "upper"), quantile(mvn, 0.1))
  expect_equal(cdf(dist, at), cdf(mvn, at), tolerance = 1e-3)
  expect_equal(variance(dist), variance(mvn))
  expect_equal(family(dist), "arima")

  set.seed(1)
  g <- generate(dist, 20000)[[1]]
  expect_equal(colMeans(g), mean(dist)[1, ], tolerance = 0.02)
  expect_equal(cov(g), covariance(dist)[[1]], tolerance = 0.05)
})

test_that("ARIMA distributions are vectorised", {
  dist <- dist_arima(c(3, 3, 5), ar = list(0.5, c(0.2, 0.3), numeric()), d = c(0, 0, 1), y = list(1, 1:2, 4))
  expect_equal(format(dist), c("ARIMA(1,0,0)[3]", "ARIMA(2,0,0)[3]", "ARIMA(0,1,0)[5]"))
  expect_equal(mean(dist[1:2]), rbind(c(0.5, 0.25, 0.125), mean(dist[2])))
  expect_equal(mean(dist[3]), matrix(4, 1, 5))
  expect_equal(is.na(dist_arima(2, ar = c(0.1, NA), y = NULL) |> c(dist_arima(2))), c(TRUE, FALSE))
  expect_equal(is.na(dist_arima(2, sigma = c(1, NA))), c(FALSE, TRUE))

  expect_equal(dist_arima(3, ar = list(NULL, 0.5), y = 1)[1], dist_arima(3))
  # One step is a normal distribution
  expect_equal(dist_arima(1, ar = 0.5, y = 2), dist_normal(1, 1))
  expect_equal(dist_arima(1:2, d = 1, y = 2)[1], dist_normal(2, 1))
})

test_that("steps of ARIMA distributions are dependent when unfurled", {
  steps <- unfurl_longer(dist_arima(4, d = 1, y = 2))
  expect_length(steps, 4)
  expect_equal(mean(steps), rep(2, 4))
  expect_equal(variance(steps), 1:4)
  expect_equal(quantile(steps, 0.9), qnorm(0.9, 2, sqrt(1:4)))
  expect_equal(subvalues(unfurl_longer(marginals(furl(steps)))), dist_normal(2, sqrt(1:4)))
  expect_equal(variance(steps[4] - steps[3]), 1)
  expect_equal(variance(sum(steps)), sum(outer(1:4, 1:4, pmin)))
  set.seed(1)
  g <- generate(steps, 5000)
  expect_equal(cor(g[[3]], g[[4]]), sqrt(3 / 4), tolerance = 0.03)
})

test_that("invalid ARIMA parameters are errors", {
  expect_error(dist_arima(0), "positive number of steps")
  expect_error(dist_arima(2, sigma = -1), "non-negative")
  expect_error(dist_arima(2, d = -1), "non-negative")
  expect_error(dist_arima(2, period = 0), "at least 1")
  expect_error(dist_arima(2, ar = c(0.1, 0.2), y = 1), "at least 2 past values")
  expect_error(dist_arima(3, mu = 1:2), "each of the 3 steps")
})
