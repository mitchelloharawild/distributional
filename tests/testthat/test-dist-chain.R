random_walk <- function(steps, init = 0, sigma = 1) {
  dist_chain(
    function(y, i) dist_normal(y, sigma), init = init, steps = steps,
    marginal = function(init, i) dist_normal(init, sigma * sqrt(i))
  )
}

# An ARMA process of `y`, with any differencing expanded into `phi`
arma_chain <- function(steps, phi, theta, sigma, y, e) {
  dist_chain(
    dist = function(state, i) dist_normal(drop(state$y %*% phi + state$e %*% theta), sigma),
    init = list(
      y = matrix(rev(tail(y, length(phi))), 1),
      e = matrix(rev(tail(e, length(theta))), 1)
    ),
    update = function(state, y, i) {
      e <- y - drop(state$y %*% phi + state$e %*% theta)
      list(
        y = cbind(y, state$y[, -length(phi), drop = FALSE]),
        e = cbind(e, state$e[, -length(theta), drop = FALSE])
      )
    },
    steps = steps
  )
}

ets_chain <- function(steps, error, trend, season, sigma, l, b, s, alpha = 0.4, beta = 0.1, gamma = 0.2, phi = 0.9) {
  if (!trend %in% c("Ad", "Md")) phi <- 1
  level <- function(x) switch(trend, N = x$l, A = , Ad = x$l + phi * x$b, M = , Md = x$l * x$b^phi)
  point <- function(x) switch(season, N = level(x), A = level(x) + x$s[, 1], M = level(x) * x$s[, 1])
  dist_chain(
    dist = function(x, i) dist_normal(point(x), if (error == "M") sigma * abs(point(x)) else sigma),
    init = list(l = l, b = b, s = s),
    update = function(x, y, i) {
      q <- level(x)
      e <- y - point(x)
      es <- if (season == "M") e / x$s[, 1] else e
      list(
        l = q + alpha * es,
        b = switch(trend, N = x$b, A = , Ad = phi * x$b + beta * es, M = , Md = x$b^phi + beta * es / x$l),
        s = cbind(x$s[, -1], x$s[, 1] + switch(season, N = 0, A = gamma * e, M = gamma * e / q))
      )
    },
    steps = steps
  )
}

test_that("a random walk is a chain with known marginal distributions", {
  dist <- random_walk(4, 10, 2)
  expect_equal(format(dist), "chain[4]")
  expect_equal(family(dist), "chain")
  expect_equal(mean(dist)[1, ], rep(10, 4))
  expect_equal(variance(dist)[1, ], 4 * 1:4)
  expect_equal(quantile(dist, 0.9)[1, ], qnorm(0.9, 10, 2 * sqrt(1:4)), ignore_attr = TRUE)
  mvn <- dist_multivariate_normal(mean(dist), list(4 * outer(1:4, 1:4, pmin)))
  at <- cbind(9, 12, 11, 14)
  expect_equal(density(dist, at), density(mvn, at))
  expect_equal(marginals(dist), marginals(mvn))
  set.seed(1)
  expect_equal(covariance(dist, times = 20000)[[1]], covariance(mvn)[[1]], tolerance = 0.05, ignore_attr = TRUE)
  expect_equal(cdf(dist, at, times = 20000), cdf(mvn, at), tolerance = 0.05)

  # The parameters are those of the chain
  par <- parameters(dist)
  expect_named(par, c("dist", "init", "update", "steps", "marginal"))
  expect_equal(par$steps, 4)
})

test_that("marginal distributions are unknown without `marginal`", {
  # This includes chains of normal distributions, as for any other family
  for (f in list(function(y, i) dist_normal(y, 1), function(y, i) dist_poisson(y))) {
    dist <- dist_chain(f, 3, steps = 3)
    expect_error(marginals(dist), "marginal distributions of `chain\\[3\\]` are unknown")
    steps <- unfurl_longer(dist)
    expect_error(marginals(steps), "`marginal` argument")
    expect_equal(trimws(format(steps)), sprintf("chain[3][%i]", 1:3))
    # Statistics are simulated
    expect_length(mean(steps), 3)
    expect_length(quantile(steps, 0.5), 3)
    expect_s3_class(hilo(steps), "hilo")
    expect_error(sum(steps), "Use samples")
  }
  expect_error(marginals(c(random_walk(3), dist)), "unknown")

  S <- diag(2)
  dist <- dist_chain(function(y, i) dist_multivariate_normal(y, list(S)), list(1:2), steps = 3)
  steps <- unfurl_longer(dist, margin = "step")
  expect_error(furl(steps[2]), "joint distribution")
  set.seed(1)
  expect_equal(cdf(steps, cbind(1, 2)), rep(0.25, 3), tolerance = 0.1)
})

test_that("the default update is the value of the step", {
  expect_equal(formals(dist_chain)$update, quote(function(state, y, i) y), ignore_attr = TRUE)
  f <- function(y, i) dist_normal(y, 1)
  at <- cbind(1, 3, 2)
  expect_equal(density(dist_chain(f, 0, steps = 3), at), density(dist_chain(f, 0, function(s, y, i) y, 3), at))
})

test_that("chains agree with stats::arima()", {
  fit <- stats::arima(lh, c(3, 0, 1), method = "ML")
  b <- coef(fit)
  fc <- stats::predict(fit, 12)
  dist <- arma_chain(12, b[1:3], b[4], sqrt(fit$sigma2), lh - b[5], residuals(fit))
  # The joint distribution of the forecasts, from the effect of each innovation
  joint <- function(pred, phi, theta) {
    h <- length(pred)
    psi <- c(1, ARMAtoMA(phi, theta, h - 1))
    E <- outer(1:h, 1:h, function(t, s) ifelse(t >= s, psi[abs(t - s) + 1], 0))
    dist_multivariate_normal(list(pred), list(fit$sigma2 * tcrossprod(E)))
  }
  mvn <- joint(as.vector(fc$pred) - b[[5]], b[1:3], b[4])
  expect_equal(sqrt(variance(mvn))[1, ], as.vector(fc$se), tolerance = 1e-8)
  set.seed(1)
  at <- generate(mvn, 3)[[1]]
  expect_equal(log_density(dist, at), log_density(mvn, at), tolerance = 1e-8)

  # The airline model
  y <- log(AirPassengers)
  fit <- stats::arima(y, c(0, 1, 1), list(order = c(0, 1, 1), period = 12))
  fc <- stats::predict(fit, 24)
  phi <- c(1, rep(0, 10), 1, -1)
  theta <- c(coef(fit)[1], rep(0, 10), coef(fit)[2], prod(coef(fit)))
  dist <- arma_chain(24, phi, theta, sqrt(fit$sigma2), y, residuals(fit))
  mvn <- joint(as.vector(fc$pred), phi, theta)
  expect_equal(sqrt(variance(mvn))[1, ], as.vector(fc$se), tolerance = 1e-5)
  at <- generate(mvn, 3)[[1]]
  expect_equal(log_density(dist, at), log_density(mvn, at), tolerance = 1e-5)
})

test_that("chains follow the equations of every ETS model", {
  models <- expand.grid(
    error = c("A", "M"), trend = c("N", "A", "Ad", "M", "Md"), season = c("N", "A", "M"),
    stringsAsFactors = FALSE
  )
  e <- c(1, -0.5, 0.3, 2, -1, 0.4)
  for (i in seq_len(nrow(models))) {
    m <- models[i, ]
    sigma <- if (m$error == "M") 0.05 else 5
    b0 <- b <- if (m$trend %in% c("M", "Md")) 1.03 else 3
    s0 <- s <- if (m$season == "M") c(0.8, 1, 1.2) else c(-10, 0, 12)
    phi <- if (m$trend %in% c("Ad", "Md")) 0.9 else 1
    l <- 100
    y <- sd <- numeric(6)
    for (t in 1:6) {
      q <- switch(m$trend, N = l, A = , Ad = l + phi * b, M = , Md = l * b^phi)
      mu <- switch(m$season, N = q, A = q + s[t], M = q * s[t])
      sd[t] <- if (m$error == "M") mu * sigma else sigma
      eps <- e[t] * sd[t]
      y[t] <- mu + eps
      ls <- if (m$season == "M") eps / s[t] else eps
      b <- switch(m$trend, N = 0, A = , Ad = phi * b + 0.1 * ls, M = , Md = b^phi + 0.1 * ls / l)
      l <- q + 0.4 * ls
      s[t + 3] <- switch(m$season, N = 0, A = s[t] + 0.2 * eps, M = s[t] + 0.2 * eps / q)
    }
    dist <- ets_chain(6, m$error, m$trend, m$season, sigma, 100, b0, s0)
    info <- paste(m, collapse = "")
    expect_equal(log_density(dist, t(y)), sum(dnorm(e, log = TRUE) - log(sd)), info = info)
  }
})

test_that("chains agree with ETS forecasts from fable", {
  skip_on_cran()
  skip_if_not_installed("fable")
  skip_if_not_installed("tsibble")
  ap <- tsibble::as_tsibble(AirPassengers)
  set.seed(1)
  for (type in list(c("A", "A", "A"), c("M", "A", "M"))) {
    ets <- get("ETS", asNamespace("fable"))
    fit <- fabletools::model(ap, m = ets(value ~ error(!!type[1]) + trend(!!type[2]) + season(!!type[3])))
    x <- fit$m[[1]]$fit
    p <- stats::setNames(x$par$estimate, x$par$term)
    st <- unlist(as.data.frame(x$states[nrow(x$states), ])[-1])
    dist <- ets_chain(
      24, type[1], type[2], type[3], sqrt(x$fit$sigma2), st[["l"]], st[["b"]],
      rev(st[grepl("^s", names(st))]), p[["alpha"]], p[["beta"]], p[["gamma"]]
    )
    fc <- fabletools::forecast(fit, h = 24)$value
    expect_equal(mean(dist, times = 20000)[1, ], mean(fc), tolerance = 0.005, ignore_attr = TRUE)
    expect_equal(variance(dist, times = 20000)[1, ], variance(fc), tolerance = 0.05, ignore_attr = TRUE)
  }
})

test_that("chains of other families are simulated", {
  set.seed(1)
  dist <- dist_chain(function(y, i) dist_poisson(2 + 0.5 * y), init = 3, steps = 4)
  expect_equal(format(dist), "chain[4]")
  mu <- Reduce(function(m, t) 2 + 0.5 * m, 1:4, 3, accumulate = TRUE)[-1]
  v <- Reduce(function(v, m) m + 0.25 * v, mu, 0, accumulate = TRUE)[-1]
  expect_equal(mean(dist, times = 20000)[1, ], mu, tolerance = 0.02)
  expect_equal(variance(dist, times = 20000)[1, ], v, tolerance = 0.05)
  expect_equal(density(dist, cbind(3, 4, 2, 3)), prod(dpois(c(3, 4, 2, 3), 2 + 0.5 * c(3, 3, 4, 2))))
  expect_equal(vctrs::field(support(dist), "lim")[[1]], matrix(c(0, Inf), 2, 4))

  steps <- unfurl_longer(dist)
  expect_length(steps, 4)
  expect_equal(cor(generate(steps, 20000)[[1]], generate(steps, 20000)[[2]]), 0, tolerance = 0.05)
  g <- generate(steps, 20000)
  expect_equal(cor(g[[3]], g[[4]]), 0.5 * sqrt(v[3] / v[4]), tolerance = 0.05)
  # Every step is simulated, including the first
  expect_true(all(family(position_marginals(steps)) == "sample"))
  expect_equal(quantile(steps, 0.5), median(steps))
  expect_equal(cdf(dist, t(rep(Inf, 4))), 1)
  expect_error(exp(steps), "Use samples")
})

test_that("the support of a step is the union of those given by `dist`", {
  limits <- function(x) lapply(vctrs::field(support(x), "lim"), as.numeric)
  chain <- function(f, init, ...) dist_chain(f, init, steps = 3, ...)
  set.seed(1)
  walk <- chain(function(y, i) dist_normal(y, 1), 0)
  expect_equal(limits(unfurl_longer(walk)), rep(list(c(-Inf, Inf)), 3))
  expect_equal(format(support(walk)), "R^3")
  start <- dist_chain(function(y, i) if (i == 1) dist_exponential(1) else dist_normal(y, 1), init = 0, steps = 3)
  expect_equal(format(support(start)), "[0,Inf) x R x R")
  # Different supports, including states with only one possible value
  dist <- chain(function(y, i) if (i == 1) dist_exponential(1) else dist_normal(y - 5, 1), 1)
  expect_equal(limits(unfurl_longer(dist)), list(c(0, Inf), c(-Inf, Inf), c(-Inf, Inf)))
  dist <- chain(function(y, i) dist_poisson(0.8 * y), 2)
  expect_equal(format(support(unfurl_longer(dist))), rep("N0", 3))
  expect_equal(limits(chain(function(y, i) dist_beta(1 + y, 1), 0.5)), list(rep(c(0, 1), 3)))

  # Limits which depend on the state are unknown
  dist <- chain(function(y, i) dist_uniform(y - 1, y + 1), 0)
  steps <- unfurl_longer(dist)
  expect_warning(s <- support(steps), "unknown")
  expect_equal(is.na(s), c(FALSE, TRUE, TRUE))
  expect_equal(as.numeric(vctrs::field(s, "lim")[[1]]), c(-1, 1))
  expect_no_warning(support(steps[1]))
  expect_warning(s <- support(c(dist, dist_normal())), "unknown")
  expect_equal(is.na(s), c(TRUE, FALSE))
  dist <- chain(function(y, i) dist_uniform(y - 1, y + 1), 0, marginal = function(init, i) dist_uniform(init - i, init + i))
  expect_no_warning(s <- limits(unfurl_longer(dist)))
  expect_equal(s, list(c(-1, 1), c(-2, 2), c(-3, 3)))
  expect_equal(limits(dist), list(c(-1, 1, -2, 2, -3, 3)))

  # Multivariate steps
  S <- diag(2)
  dist <- chain(function(y, i) dist_multivariate_normal(y, list(S)), list(1:2))
  expect_equal(format(support(dist)), "R^6")
  expect_equal(format(support(unfurl_longer(dist, margin = "step"))), rep("R^2", 3))
  dist <- chain(function(y, i) dist_multinomial(10, (y + 1) / rowSums(y + 1)), list(c(4, 6)))
  expect_equal(limits(unfurl_longer(dist)[1:2]), rep(list(c(0, 10, 0, 10)), 2))
  expect_true(is.na(support(unfurl_longer(dist_missing(1)))))
})

test_that("functions of a chain can use the step number", {
  at <- cbind(2, 4, 3)
  p <- prod(dnorm(c(2, 4, 3), c(1, 2, 4), sqrt(1:3)))
  expect_equal(density(dist_chain(function(y, i) dist_normal(y, sqrt(i)), 1, steps = 3), at), p)
  dist <- dist_chain(function(y, i) dist_normal(y, 1), 0, function(s, y, i) y + i, steps = 3)
  expect_equal(density(dist, at), prod(dnorm(c(2, 4, 3), c(0, 3, 6))))
  # Arguments are given by position, with any names
  dist <- dist_chain(function(x, t) dist_normal(x, sqrt(t)), 1, function(s, value, t) value, steps = 3)
  expect_equal(density(dist, at), p)
  dist <- dist_chain(function(y, ...) dist_normal(y, 1), 1, steps = 3)
  expect_equal(density(dist, at), prod(dnorm(c(2, 4, 3), c(1, 2, 4))))
  expect_error(dist_chain(function(y) dist_normal(y, 1), 0, steps = 2), "function\\(state, i\\)")
  expect_error(dist_chain(function(y, i) dist_normal(y, 1), 0, function(s, y) y, steps = 2), "function\\(state, y, i\\)")

  # Seasonal states can be updated in place
  s <- c(-10, 0, 12)
  dist <- dist_chain(
    function(x, i) dist_normal(x$l + x$s[, (i - 1) %% 3 + 1], 0.05 * abs(x$l)),
    list(l = 100, s = s),
    function(x, y, i) {
      k <- (i - 1) %% 3 + 1
      e <- y - x$l - x$s[, k]
      x$l <- x$l + 0.4 * e
      x$s[, k] <- x$s[, k] + 0.2 * e
      x
    }, steps = 8
  )
  shifted <- dist_chain(
    function(x, i) dist_normal(x$l + x$s[, 1], 0.05 * abs(x$l)),
    list(l = 100, s = s),
    function(x, y, i) {
      e <- y - x$l - x$s[, 1]
      list(l = x$l + 0.4 * e, s = cbind(x$s[, -1], x$s[, 1] + 0.2 * e))
    }, steps = 8
  )
  expect_equal(format(dist), "chain[8]")
  set.seed(1)
  a <- generate(dist, 5)
  set.seed(1)
  expect_equal(a, generate(shifted, 5))
  expect_equal(density(dist, a[[1]]), density(shifted, a[[1]]))
})

test_that("steps can be samples, such as bootstrapped residuals", {
  set.seed(1)
  e <- c(-3, 0, 1, 2)
  dist <- dist_chain(function(y, i) y + dist_sample(list(e)), init = 10, steps = 3)
  y <- generate(dist, 2000)[[1]]
  expect_true(all(cbind(y[, 1] - 10, y[, 2] - y[, 1], y[, 3] - y[, 2]) %in% e))
  expect_equal(apply(y, 2, var), 1:3 * mean(e^2), tolerance = 0.1)
})

test_that("chains are vectorised", {
  # Over the states and parameters of a data frame
  init <- data.frame(l = c(10, 50, NA), a = c(0.2, 0.6, 0.1))
  init$s <- list(c(1, 2), c(3, 4), c(0, 0))
  dist <- dist_chain(
    function(x, i) dist_normal(x$l + x$s[, 1], 1), init,
    function(x, y, i) {
      x$l <- x$l + x$a * (y - x$l - x$s[, 1])
      x$s <- x$s[, 2:1]
      x
    }, steps = 3
  )
  expect_equal(is.na(dist), c(FALSE, FALSE, TRUE))
  set.seed(1)
  expect_equal(mean(dist[1:2], times = 20000), rbind(c(11, 12, 11), c(53, 54, 53)), tolerance = 0.01)
  expect_equal(covariance(dist[2], times = 20000)[[1]][1, ], c(1, 0.6, 0.6), tolerance = 0.05, ignore_attr = TRUE)

  # Over functions and numbers of steps
  dist <- dist_chain(
    list(function(y, i) dist_poisson(y), function(y, i) dist_exponential(1 / y)), c(2, 5),
    steps = c(2, 3)
  )
  expect_equal(format(dist), c("chain[2]", "chain[3]"))
  expect_equal(lapply(generate(dist, 7), dim), list(c(7L, 2L), c(7L, 3L)))
  expect_equal(random_walk(1, 1:3), dist_normal(1:3, 1))

  # Chains with the same functions are computed together, keeping their order
  dist <- dist_chain(function(y, i) dist_poisson(y), c(1, 100, 10000), steps = 2)
  set.seed(1)
  expect_equal(mean(dist)[, 2], c(1, 100, 10000), tolerance = 0.1)
  at <- cbind(c(1, 90, 9999), c(2, 95, 10000))
  # Every point (rows) is evaluated for every chain (columns)
  p <- outer(1:3, 1:3, function(k, i) {
    dpois(at[k, 1], c(1, 100, 10000)[i], log = TRUE) + dpois(at[k, 2], at[k, 1], log = TRUE)
  })
  expect_equal(unname(do.call(cbind, as.list(log_density(dist, at)))), p)
  expect_equal(unname(do.call(cbind, as.list(log_density(rev(dist), at)))), p[, 3:1])
  expect_equal(random_walk(2, numeric()), dist_normal()[0], ignore_attr = TRUE)
})

test_that("invalid chains are errors", {
  f <- function(y, i) dist_normal(y, 1)
  expect_error(dist_chain(f, 0, steps = 0), "positive number")
  expect_error(dist_chain(1, 0, steps = 2), "must be a function")
  expect_error(dist_chain(f, "a", steps = 2), "must be numeric")
  expect_error(dist_chain(f, list(y = 0), steps = 2), "`update` is required")
  expect_error(dist_chain(function(y, i) y, 0, steps = 2), "must give a distribution")
  expect_error(dist_chain(function(y, i) stop("oops"), 0, steps = 2), "`dist` function")
  expect_error(mean(dist_chain(f, 0, function(s, y, i) stop("oops"), steps = 2)), "`update` function")
  expect_error(dist_chain(function(y, i) dist_normal(1:3), 0, steps = 2), "each of the 2 paths")
})

test_that("dist_sample() draws from distributions", {
  set.seed(1)
  dist <- dist_sample(dist_normal(c(0, 10)), 500)
  expect_equal(format(dist), rep("sample[500]", 2))
  mvn <- dist_multivariate_normal(list(c(a = 0, b = 0)), list(matrix(c(1, 0.9, 0.9, 1), 2)))
  dist <- dist_sample(mvn, 2000)
  expect_equal(variates(dist), c("a", "b"))
  expect_equal(variance(diff(unfurl_longer(dist))), 0.2, tolerance = 0.1)

  # Data frames of draws
  draws <- data.frame(a = 1:3, b = c(2, 5, 1))
  expect_equal(dist_sample(list(draws)), dist_sample(list(as.matrix(draws))))
  expect_equal(variates(dist_sample(list(draws))), c("a", "b"))
})

test_that("samples can have several dimensions of variates", {
  set.seed(1)
  x <- array(rnorm(20 * 3 * 2), c(20, 3, 2), dimnames = list(NULL, step = NULL, variable = c("a", "b")))
  dist <- dist_sample(list(x))
  expect_equal(variates(dist), list(step = c("1", "2", "3"), variable = c("a", "b")))
  expect_equal(mean(dist)[1, ], as.vector(apply(x, 2:3, mean)), ignore_attr = TRUE)
  expect_length(unfurl_longer(dist, margin = "step"), 3)
  expect_length(unfurl_longer(dist, margin = "variable"), 2)
  wide <- unfurl(dist)
  expect_equal(mean(wide$b[3] - wide$a[1]), mean(x[, 3, 2] - x[, 1, 1]))

  # An array with a row for each distribution, and samples of different sizes
  y <- array(rnorm(2 * 20 * 3 * 2), c(2, 20, 3, 2))
  dist <- dist_sample(y)
  expect_length(dist, 2)
  expect_equal(dist, dist_sample(list(y[1, , , ], y[2, , , ])))
  expect_equal(mean(dist)[2, ], as.vector(apply(y[2, , , ], 2:3, mean)), ignore_attr = TRUE)
  expect_equal(format(dist_sample(list(y[1, , , ], y[1, 1:5, , ]))), c("sample[20]", "sample[5]"))
  expect_equal(is.na(dist_sample(list(y[1, , , ], NA))), c(FALSE, TRUE))
  # One step is still a dimension
  expect_equal(lengths(variates(dist_sample(list(array(y[1, , 1, ], c(20, 1, 2)))))), 1:2)
  expect_error(dist_sample(list(y[1, , , ], y[1, , 1:2, ])), "same variates")
  expect_error(dist_sample(list(y[1, , , ], y[1, , , 1])), "same variates")
  # Classed matrices are used as matrices
  m <- structure(matrix(1:6, 3), class = c("draws_matrix", "matrix"))
  expect_equal(dist_sample(list(m)), dist_sample(list(matrix(1:6, 3))))
})

test_that("steps can be multivariate", {
  phi <- matrix(c(0.7, 0.2, -0.1, 0.5), 2)
  S <- matrix(c(1, 0.5, 0.5, 2), 2)
  A <- matrix(c(0.1, 0.05, 0, 0.2), 2)
  var1 <- function(sigma, init = list(c(10, 5)), steps = 3) {
    dist_chain(function(y, i) dist_multivariate_normal(y %*% t(phi), list(sigma)), init, steps = steps)
  }
  dist <- var1(S)
  expect_equal(variates(dist), list(step = c("1", "2", "3"), variable = c("1", "2")))

  # The joint distribution of a VAR(1), with steps in rows
  mu <- t(sapply(1:3, function(h) Reduce(`%*%`, rep(list(phi), h)) %*% c(10, 5)))
  power <- list(diag(2), phi, phi %*% phi)
  E <- matrix(0, 6, 6)
  for (t in 1:3) for (s in 1:t) E[c(t, t + 3), c(s, s + 3)] <- power[[t - s + 1]]
  V <- E %*% kronecker(S, diag(3)) %*% t(E)
  at <- rbind(c(7, 4, 5, 3, 2, 6), c(6, 5, 4, 4, 2, 1))
  expect_equal(log_density(dist, at), log_density(dist_multivariate_normal(list(as.vector(mu)), list(V)), at))

  # A covariance that depends on the state isn't normal
  set.seed(1)
  dist <- dist_chain(function(y, i) {
    s <- array(rep(S, each = nrow(y)), c(nrow(y), 2, 2)) * (1 + y[, 1]^2 / 100)
    dist_multivariate_normal(y %*% t(phi), s)
  }, list(c(10, 5)), steps = 3)
  expect_equal(format(dist), "chain[3,2]")
  y <- rbind(c(7, 4), c(5, 3), c(2, 6))
  past <- rbind(c(10, 5), y[1:2, ])
  p <- sapply(1:3, function(h) {
    mvtnorm::dmvnorm(y[h, ], phi %*% past[h, ], S * (1 + past[h, 1]^2 / 100), log = TRUE)
  })
  expect_equal(log_density(dist, t(as.vector(y))), sum(p))
  g <- generate(dist, 4000)[[1]]
  expect_equal(colMeans(g), as.vector(mu), tolerance = 0.05, ignore_attr = TRUE)
  expect_equal(cov(g[, c(1, 4)]), 2 * S, tolerance = 0.1, ignore_attr = TRUE)
  expect_length(unfurl_longer(dist_sample(dist, 10), margin = "step"), 3)

  # Other families, names of the variables, and vectorised chains
  dist <- dist_chain(
    function(y, i) dist_multinomial(10, (y + 1) / rowSums(y + 1)), list(c(a = 4, b = 6), c(a = 1, b = 9)), steps = 2
  )
  expect_equal(format(dist), rep("chain[2,2]", 2))
  g <- generate(dist, 5)[[2]]
  expect_equal(unname(g[, 1:2] + g[, 3:4]), matrix(10, 5, 2))
  dist <- var1(matrix(S, 2, dimnames = list(c("a", "b"), c("a", "b"))), list(c(10, 5), c(0, 0)), 2)
  expect_equal(variates(dist)$variable, c("a", "b"))
  expect_equal(format(var1(S, steps = 1)), "MVN[1,2]")
  expect_equal(format(var1(S, list(c(1, 2), c(1, 2)), 2:3)), c("chain[4]", "chain[6]"))
  expect_error(
    mean(dist_chain(function(y, i) if (i == 1) dist_poisson(1) else dist_multivariate_normal(list(1:2), list(S)), 0, steps = 2)),
    "same number of variates"
  )
})

test_that("multivariate normals with one covariance are drawn together", {
  mu <- matrix(1:6, 3)
  S <- matrix(c(1, 0.5, 0.5, 2), 2)
  dist <- dist_multivariate_normal(mu, list(S))
  set.seed(1)
  g <- generate(dist, 1)
  set.seed(1)
  expect_equal(g, lapply(1:3, function(i) mvtnorm::rmvnorm(1, mu[i, ], S)), ignore_attr = TRUE)
})

test_that("unfurled steps are shown as their marginal distributions", {
  dist <- random_walk(4, 10)
  steps <- unfurl_longer(dist)
  expect_equal(format(steps), sprintf(">N(10, %i)", 1:4))
  old <- options(cli.unicode = TRUE)
  on.exit(options(old))
  expect_equal(format(steps[2]), "\u2192N(10, 2)")
  options(old)
  expect_equal(subvalues(unfurl_longer(marginals(dist))), dist_normal(10, sqrt(1:4)))
  expect_equal(furl(steps), dist)

  # The steps are still dependent
  set.seed(1)
  g <- generate(steps, 20000)
  expect_equal(var(g[[4]] - g[[3]]), 1, tolerance = 0.05)
  expect_equal(var(g[[4]]), 4, tolerance = 0.05)
  expect_error(steps[4] - steps[3], "Use samples")
  paths <- unfurl_longer(dist_sample(dist, 20000))
  expect_equal(variance(sum(paths)), sum(outer(1:4, 1:4, pmin)), tolerance = 0.05)

  # With other chains and distributions
  poisson <- dist_chain(function(y, i) dist_poisson(y), 3, steps = 2)
  x <- c(random_walk(2, 10), poisson, dist_normal(0, 1), random_walk(3, 5), dist_missing(1))
  expect_equal(format(x), c("chain[2]", "chain[2]", "N(0, 1)", "chain[3]", "NA"))
  expect_equal(trimws(format(unfurl_longer(x)[c(1:5, 8)])), c(">N(10, 1)", ">N(10, 2)", "chain[2][1]", "chain[2][2]", "N(0, 1)", ">N(5, 3)"))
})

test_that("chains can have known marginal distributions", {
  p <- function(init, i) 2 / 3 + 0.7^i * (init - 2 / 3)
  chain <- function(init, ...) {
    dist_chain(function(y, i) dist_bernoulli(0.2 + 0.7 * y), init, steps = 4, ...)
  }
  dist <- chain(c(1, 0), marginal = function(init, i) dist_bernoulli(p(init, i)))
  exact <- rbind(p(1, 1:4), p(0, 1:4))
  expect_equal(mean(dist), exact)
  expect_equal(variance(dist), exact * (1 - exact))
  expect_equal(quantile(dist, 0.5), (exact > 0.5) * 1, ignore_attr = TRUE)
  expect_equal(median(dist), quantile(dist, 0.5), ignore_attr = TRUE)
  set.seed(1)
  expect_equal(mean(chain(c(1, 0)), times = 20000), exact, tolerance = 0.03)

  # Unfurled steps are shown with these, and remain dependent
  steps <- unfurl_longer(dist)
  expect_equal(format(steps), paste0(">", format(dist_bernoulli(c(t(exact))))))
  expect_equal(mean(steps), c(t(exact)))
  expect_equal(subvalues(unfurl_longer(marginals(dist))), dist_bernoulli(c(t(exact))))
  g <- generate(steps[1:2], 20000)
  expect_equal(mean(g[[2]][g[[1]] == 1]), 0.9, tolerance = 0.02)
  expect_equal(density(dist[1], cbind(1, 0, 0, 1)), 0.9 * 0.1 * 0.8 * 0.2)
  expect_equal(furl(steps), dist)

  # Chains with and without marginal distributions
  mixed <- c(dist, chain(1))
  expect_equal(mean(mixed)[1:2, ], exact)
  expect_equal(trimws(format(unfurl_longer(mixed)[c(4, 9)])), c(">Bernoulli(0.75)", "chain[4][1]"))
  dist <- chain(1, marginal = list(function(init, i) dist_bernoulli(p(init, i)), NULL)[1])
  expect_equal(mean(dist), exact[1, , drop = FALSE])

  # Quantiles for each of several distributions and probabilities
  x <- dist_chain(
    function(y, i) dist_normal(y, 0.05 * abs(y)), c(100, 50), steps = 3,
    marginal = function(init, i) dist_normal(init, init * sqrt((1 + 0.05^2)^i - 1))
  )
  sd <- outer(c(100, 50), 1:3, function(l, i) l * sqrt(1.0025^i - 1))
  expect_equal(sqrt(variance(x)), sd)
  expect_equal(quantile(x[1], 0.9), 100 + qnorm(0.9) * sd[1, , drop = FALSE], ignore_attr = TRUE)
  set.seed(1)
  expect_equal(diag(covariance(x[1], times = 20000)[[1]]), sd[1, ]^2, tolerance = 0.05)
})

test_that("invalid marginal distributions are errors", {
  chain <- function(marginal) {
    dist_chain(function(y, i) dist_poisson(y), 3, steps = 2, marginal = marginal)
  }
  expect_error(chain(function(init) dist_poisson(init)), "initial state and the step number")
  expect_error(chain(function(init, i) init), "`marginal` function of a chain must give a distribution")
  expect_error(chain(function(init, i) dist_multivariate_normal(list(1:2), list(diag(2)))), "same number of variates")
})

test_that("multivariate steps can have marginal distributions", {
  S <- matrix(c(1, 0.5, 0.5, 2), 2)
  dist <- dist_chain(
    function(y, i) dist_multivariate_normal(y, list(S)), list(c(1, 2)), steps = 3,
    marginal = function(init, i) dist_multivariate_normal(init, list(i * S))
  )
  expect_equal(mean(dist)[1, ], rep(1:2, each = 3))
  expect_equal(variance(dist)[1, ], c(1:3, 2 * 1:3))
  expect_equal(variance(unfurl_longer(dist)), cbind(1:3, 2 * 1:3), ignore_attr = TRUE)
  expect_equal(format(unfurl(dist)[["1"]]), paste0(">", format(dist_normal(1, sqrt(1:3)))))
  step <- unfurl_longer(dist, margin = "step")[2]
  expect_equal(covariance(furl(step))[[1]], 2 * S, ignore_attr = TRUE)
  expect_error(furl(unfurl_longer(dist, margin = "variable")[1]), "joint distribution")
})
