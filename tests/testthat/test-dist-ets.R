models <- expand.grid(
  error = c("A", "M"), trend = c("N", "A", "Ad", "M", "Md"), season = c("N", "A", "M"),
  stringsAsFactors = FALSE
)
ets_example <- function(error, trend, season, h = 6) {
  dist_ets(
    h, error, trend, season, alpha = 0.4, beta = 0.1, gamma = 0.2, phi = 0.9,
    sigma = if (error == "M") 0.05 else 5, l = 100,
    b = if (trend %in% c("M", "Md")) 1.03 else 3,
    s = if (season == "M") c(0.8, 1, 1.2) else c(-10, 0, 12)
  )
}

# The equations of each model from Hyndman and Athanasopoulos (2021)
ets_reference <- function(error, trend, season, e) {
  l <- 100
  phi <- if (trend %in% c("Ad", "Md")) 0.9 else 1
  s <- if (season == "M") c(0.8, 1, 1.2) else c(-10, 0, 12)
  b <- if (trend %in% c("M", "Md")) 1.03 else 3
  y <- numeric(length(e))
  for (t in seq_along(e)) {
    q <- switch(trend, N = l, A = , Ad = l + phi * b, M = , Md = l * b^phi)
    st <- s[t]
    mu <- switch(season, N = q, A = q + st, M = q * st)
    eps <- if (error == "M") mu * e[t] else e[t]
    y[t] <- mu + eps
    ls <- if (season == "M") eps / st else eps
    b <- switch(trend, N = 0, A = , Ad = phi * b + 0.1 * ls, M = , Md = b^phi + 0.1 * ls / l)
    l <- q + 0.4 * ls
    s[t + 3] <- switch(season, N = 0, A = st + 0.2 * eps, M = st + 0.2 * eps / q)
  }
  y
}

test_that("ETS paths follow the equations of every model", {
  z <- c(1, -0.5, 0.3, 2, -1, 0.4)
  for (i in seq_len(nrow(models))) {
    m <- models[i, ]
    sigma <- if (m$error == "M") 0.05 else 5
    y <- ets_reference(m$error, m$trend, m$season, z * sigma)
    dist <- do.call(ets_example, m)
    expect_equal(format(dist), sprintf("ETS(%s,%s,%s)[6]", m$error, m$trend, m$season))

    # The density is that of the innovations, scaled by the point forecasts
    x <- dist_elem(dist, 1L)
    if (inherits(x, "dist_linear_chain")) {
      path <- as.vector(x[["mu"]][1, ] + chain_psi(x, 1) %*% (z * sigma))
      sd <- rep(sigma, 6)
    } else {
      p <- ets_paths(ets_par(x, 1), z = t(z))
      path <- p$y[1, ]
      sd <- p$sd[1, ]
    }
    expect_equal(path, y, info = format(dist))
    expect_equal(log_density(dist, t(y)), sum(dnorm(z, log = TRUE) - log(sd)), info = format(dist))
  }
})

test_that("ETS means and covariances agree with simulation", {
  set.seed(1)
  for (i in seq_len(nrow(models))) {
    dist <- do.call(ets_example, models[i, ])
    g <- generate(dist, 20000)[[1]]
    expect_equal(mean(dist)[1, ], colMeans(g), tolerance = 0.005, info = format(dist))
    expect_equal(sqrt(variance(dist))[1, ], apply(g, 2, sd), tolerance = 0.04, info = format(dist))
    expect_equal(covariance(dist)[[1]], cov(g), tolerance = 0.08, info = format(dist))
  }
})

test_that("ETS models with multiplicative errors have exact moments", {
  # The first step, and simple exponential smoothing, in closed form
  dist <- dist_ets(3, "M", alpha = 0.5, sigma = 0.1, l = 10)
  second <- 100 * (1 + 0.5^2 * 0.1^2)^(0:2)
  expect_equal(mean(dist)[1, ], rep(10, 3))
  expect_equal(variance(dist)[1, ], second * (1 + 0.1^2) - 100)

  dist <- ets_example("M", "Ad", "M")
  expect_equal(mean(dist)[1, 1], (100 + 0.9 * 3) * 0.8)
  expect_equal(variance(dist)[1, 1], ((100 + 0.9 * 3) * 0.8 * 0.05)^2)
  expect_equal(mean(dist), mean(dist))
})

test_that("additive ETS models are equivalent to ARIMA models", {
  # Simple exponential smoothing is an ARIMA(0,1,1), and Holt's an ARIMA(0,2,2)
  ses <- dist_ets(5, alpha = 0.3, l = 10, sigma = 2)
  arima <- dist_arima(5, d = 1, ma = 0.3 - 1, y = 10, sigma = 2)
  expect_equal(covariance(ses), covariance(arima))
  expect_equal(mean(ses), mean(arima))
  holt <- dist_ets(5, trend = "A", alpha = 0.3, beta = 0.1, l = 10, b = 1)
  arima <- dist_arima(5, d = 2, ma = c(0.3 + 0.1 - 2, 1 - 0.3))
  expect_equal(covariance(holt), covariance(arima))
  expect_equal(mean(holt)[1, ], 10 + 1:5)
})

test_that("ETS distributions agree with fable", {
  skip_on_cran()
  skip_if_not_installed("fable")
  skip_if_not_installed("tsibble")
  ap <- tsibble::as_tsibble(AirPassengers)
  for (type in list(c("A", "A", "A"), c("M", "A", "M"))) {
    ets <- get("ETS", asNamespace("fable"))
    fit <- fabletools::model(ap, m = ets(value ~ error(!!type[1]) + trend(!!type[2]) + season(!!type[3])))
    x <- fit$m[[1]]$fit
    p <- stats::setNames(x$par$estimate, x$par$term)
    st <- unlist(as.data.frame(x$states[nrow(x$states), ])[-1])
    dist <- dist_ets(
      24, type[1], type[2], type[3], alpha = p["alpha"], beta = p["beta"], gamma = p["gamma"],
      sigma = sqrt(x$fit$sigma2), l = st["l"], b = st["b"], s = rev(st[grepl("^s", names(st))])
    )
    fc <- fabletools::forecast(fit, h = 24)$value
    expect_equal(mean(dist)[1, ], mean(fc), ignore_attr = TRUE)
    expect_equal(variance(dist)[1, ], variance(fc), ignore_attr = TRUE)
  }
})

test_that("ETS distributions are vectorised", {
  dist <- dist_ets(
    c(2, 2, 3, 2), c("A", "M", "M", "A"), trend = c("N", "A", "N", "N"),
    season = c("N", "N", "M", "N"), alpha = c(0.5, 0.2, 0.1, NA), sigma = 0.1,
    l = 10, b = 1, s = list(0, 0, c(1, 2), 0)
  )
  expect_equal(is.na(dist), c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(format(dist[1:3]), c("ETS(A,N,N)[2]", "ETS(M,A,N)[2]", "ETS(M,N,M)[3]"))
  expect_equal(mean(dist[1:2]), rbind(c(10, 10), c(11, 12)))
  expect_equal(mean(dist[3])[1, 1:2], c(10, 20))
  expect_equal(unique(family(dist[1:3])), "ets")
  expect_equal(density(dist[1:2], cbind(10, 11)), c(density(dist[1], cbind(10, 11)), density(dist[2], cbind(10, 11))))

  expect_equal(is.na(dist_ets(3, c("A", NA), alpha = 0.1)), c(FALSE, TRUE))
  # One step is a normal distribution
  expect_equal(dist_ets(1, c("A", "M"), alpha = 0.5, l = 10, sigma = 0.1), dist_normal(10, c(0.1, 1)))
})

test_that("steps of nonlinear ETS distributions can be unfurled", {
  set.seed(1)
  dist <- ets_example("M", "A", "M")
  steps <- unfurl_longer(dist)
  expect_equal(mean(steps), mean(dist)[1, ])
  expect_equal(variance(steps), variance(dist)[1, ])
  g <- generate(dist, 20000)[[1]]
  expect_equal(quantile(steps, 0.9), apply(g, 2, quantile, 0.9), tolerance = 0.01)
  expect_equal(cdf(steps, 100), colMeans(g <= 100), tolerance = 0.05)
  # The first step is normal
  first <- subvalues(unfurl_longer(marginals(dist))[1])
  expect_equal(first, dist_normal(103 * 0.8, 103 * 0.8 * 0.05))
  expect_error(exp(steps), "Use samples")
  expect_s3_class(exp(unfurl_longer(dist_sample(generate(dist, 10)))), "distributional::variates")
})

test_that("invalid ETS parameters are errors", {
  expect_error(dist_ets(2, alpha = 0.1, error = "N"), "must be one of")
  expect_error(dist_ets(2, alpha = 0.1, trend = "X"), "must be one of")
  expect_error(dist_ets(2, alpha = 0.1, trend = "A"), "`b` is required")
  expect_error(dist_ets(2, alpha = 0.1, season = "A"), "`s` is required")
  expect_error(dist_ets(2, alpha = 0.1, sigma = -1), "non-negative")
})
