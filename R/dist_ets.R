#' The ETS distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The joint distribution of the next `h` values of an exponential smoothing
#' (error, trend, seasonal) state space model with normal innovations, given its
#' last states. Each distribution is a chain of `h` dependent steps, which is a
#' single multivariate distribution with a variate for each step. Use
#' [subvec::unfurl_longer()] for a vector with one position for each step (see
#' [class_variates]).
#'
#' @param h The number of steps ahead (the number of variates), for each
#'   distribution. A chain of one step is a [dist_normal()].
#' @param error The type of the errors: additive (`"A"`) or multiplicative
#'   (`"M"`).
#' @param trend The type of the trend: none (`"N"`), additive (`"A"`), additive
#'   damped (`"Ad"`), multiplicative (`"M"`) or multiplicative damped (`"Md"`).
#' @param season The type of the seasonality: none (`"N"`), additive (`"A"`) or
#'   multiplicative (`"M"`).
#' @param alpha,beta,gamma The smoothing parameters of the level, trend and
#'   season. `beta` and `gamma` are ignored without a trend and season.
#' @param phi The damping parameter, which is ignored if the trend isn't damped.
#' @param sigma The standard deviation of the innovations, which are relative to
#'   the point forecast of the step for multiplicative errors.
#' @param l,b The last level and slope. `b` is ignored without a trend.
#' @param s The last seasonal states, in the order that they next apply (so the
#'   first is for the first step). The number of these is the length of the
#'   season. A vector (one distribution), a matrix with a row for each
#'   distribution, or a list of vectors.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_ets")`
#'
#'   In the following, let \eqn{Y_1, \ldots, Y_h} be the next `h` values, with
#'   innovations \eqn{\varepsilon_t \sim N(0, \sigma^2)}{e_t ~ N(0, sigma^2)}.
#'   The value of each step is
#'   \eqn{Y_t = \mu_t + \varepsilon_t}{Y_t = mu_t + e_t} with additive errors, or
#'   \eqn{Y_t = \mu_t (1 + \varepsilon_t)}{Y_t = mu_t (1 + e_t)} with
#'   multiplicative errors, where \eqn{\mu_t} combines the last states (such as
#'   \eqn{\mu_t = l_{t-1} + b_{t-1} + s_{t-m}} for an additive trend and
#'   season). The states are then updated by the smoothing equations in Hyndman
#'   and Athanasopoulos (2021), with the same parameters.
#'
#'   **Support**: \eqn{R^h}
#'
#'   **Probability density function**: The product of the conditional densities
#'   of each step given the earlier steps, which are normal,
#'
#'   \deqn{
#'     f(y) = \prod_{t=1}^h f(y_t \mid y_1, \ldots, y_{t-1})
#'   }{
#'     f(y) = prod_{t=1}^h f(y_t | y_1, ..., y_{t-1})
#'   }
#'
#'   **Additive models**: Models with additive errors, and a trend and season
#'   that are additive (or none) have a multivariate normal distribution, so all
#'   statistics are exact.
#'
#'   **Other models**: The distribution of each step isn't normal after the
#'   first.
#'
#'   * With multiplicative errors and a trend that isn't multiplicative, the mean
#'     and covariance are exact.
#'   * Other statistics (including the mean and covariance of other models) are
#'     estimated from simulated paths, so they change slightly each time they are
#'     computed. The number of paths is given by the `times` argument of the
#'     statistic (5000 by default). The marginal distributions of the steps are
#'     samples ([dist_sample()]).
#'   * Moments of the distribution may not exist for models which divide by
#'     states that can be near zero, such as additive errors with a
#'     multiplicative season. Use these only when the states are far from zero
#'     relative to `sigma`.
#'
#'   The distribution is conditional on the last states, and doesn't include the
#'   uncertainty of the parameters.
#'
#' @references
#'   Hyndman, R.J., Koehler, A.B., Ord, J.K., and Snyder, R.D. (2008)
#'   *Forecasting with exponential smoothing: the state space approach*,
#'   Springer-Verlag.
#'
#'   Hyndman, R.J., and Athanasopoulos, G. (2021) *Forecasting: principles and
#'   practice*, 3rd edition, OTexts. \url{https://otexts.com/fpp3/ets.html}
#'
#' @seealso [dist_arima()]
#'
#' @examples
#' # Holt's linear method
#' dist <- dist_ets(h = 4, trend = "A", alpha = 0.5, beta = 0.1, l = 10, b = 1)
#' dist
#' mean(dist)
#' variance(dist)
#'
#' # The distribution of each step, which are dependent
#' steps <- subvec::unfurl_longer(dist)
#' hilo(steps, 80)
#' generate(steps, 3)
#' sum(steps)
#'
#' # Multiplicative errors and seasonality
#' dist <- dist_ets(
#'   h = 6, error = "M", trend = "Ad", season = "M",
#'   alpha = 0.4, beta = 0.05, gamma = 0.1, phi = 0.9, sigma = 0.05,
#'   l = 100, b = 2, s = c(0.8, 1.1, 1.2, 0.9)
#' )
#' mean(dist)
#' density(dist, mean(dist))
#'
#' @name dist_ets
#' @export
dist_ets <- function(h, error = "A", trend = "N", season = "N",
                     alpha, beta = 0, gamma = 0, phi = 1, sigma = 1,
                     l = 0, b = NULL, s = NULL) {
  check_required(h)
  check_required(alpha)
  dbl <- function(x, arg) vec_cast(x, double(), x_arg = arg, call = rlang::caller_env())
  args <- vec_recycle_common(
    h = chain_steps(h), error = error, trend = trend, season = season,
    alpha = dbl(alpha, "alpha"), beta = dbl(beta, "beta"), gamma = dbl(gamma, "gamma"),
    phi = dbl(phi, "phi"), sigma = dbl(sigma, "sigma"), l = dbl(l, "l"),
    b = dbl(b %||% NaN, "b"), s = chain_param_list(s %||% numeric(), "s", rlang::current_env())
  )
  missing <- is.na(args$error) | is.na(args$trend) | is.na(args$season)
  args[c("error", "trend", "season")] <- lapply(args[c("error", "trend", "season")], function(x) {
    x[missing] <- "N"
    x
  })
  ets_check_type(args$error[!missing], c("A", "M"), "error")
  ets_check_type(args$trend, c("N", "A", "Ad", "M", "Md"), "trend")
  ets_check_type(args$season, c("N", "A", "M"), "season")
  if (any(args$sigma < 0, na.rm = TRUE)) abort("The `sigma` parameter of an ETS distribution must be non-negative.")
  if (is.null(b) && any(args$trend != "N")) abort("`b` is required for models with a trend.")
  seasonal <- args$season != "N"
  if (any(seasonal & lengths(args$s) == 0L)) abort("`s` is required for models with a season.")

  # Parameters which aren't used by the model have no effect
  args$beta[args$trend == "N"] <- 0
  args$b[args$trend == "N"] <- 0
  args$gamma[!seasonal] <- 0
  args$phi[!args$trend %in% c("Ad", "Md")] <- 1
  args$s[!seasonal] <- list(0)

  n <- length(args$h)
  missing <- missing | vapply(seq_len(n), function(i) anyNA(unlist(lapply(args, `[[`, i))), logical(1L))
  linear <- args$error == "A" & args$trend %in% c("N", "A", "Ad") & args$season != "M"
  out <- rep(dist_missing(1L), n)

  at <- which(linear & !missing)
  if (length(at)) {
    x <- lapply(args, vctrs::vec_slice, at)
    out[at] <- new_linear_chain(
      mu = ets_point(x),
      psi = lapply(seq_along(at), function(i) ets_psi(x, i)),
      sigma = x$sigma, model = ets_name(x), class = "dist_ets"
    )
  }
  at <- which(!linear & !missing)
  if (length(at)) {
    x <- lapply(args, vctrs::vec_slice, at)
    out[at] <- dist_by_shape(function(mu, s, error, sigma, ...) {
      mu <- do.call(rbind, mu)
      if (ncol(mu) == 1L) {
        return(dist_normal(mu[, 1L], sigma * ifelse(error == "M", abs(mu[, 1L]), 1)))
      }
      new_dist(
        error = error, ..., sigma = sigma, s = do.call(rbind, s), mu = mu,
        class = c("dist_ets", "dist_nonlinear_ets")
      )
    }, mu = ets_point(x), s = x$s, !!!x[setdiff(names(x), c("h", "s"))])
  }
  out
}

ets_check_type <- function(x, types, arg) {
  bad <- setdiff(x, types)
  if (length(bad)) {
    abort(sprintf(
      "`%s` must be one of %s, not \"%s\".", arg,
      paste0("\"", types, "\"", collapse = ", "), bad[1L]
    ), call = rlang::caller_env())
  }
}

ets_name <- function(x) {
  sprintf("ETS(%s,%s,%s)", x[["error"]], x[["trend"]], x[["season"]])
}

# The effect of an innovation after 0, ..., h - 1 steps, for additive models
ets_psi <- function(x, i) {
  k <- seq_len(x$h[i] - 1L)
  c(1, x$alpha[i] + x$beta[i] * cumsum(x$phi[i]^k) + x$gamma[i] * (k %% length(x$s[[i]]) == 0))
}

# The point forecasts of each model, with future innovations of zero
ets_point <- function(x) {
  lapply(seq_along(x$h), function(i) {
    par <- lapply(x, `[[`, i)
    as.vector(ets_paths(par, z = matrix(0, 1L, par$h))$y)
  })
}

# The parameters of the `i`-th distribution of a record of nonlinear models
ets_par <- function(x, i) {
  par <- lapply(vctrs::fields(x), function(f) if (f %in% c("s", "mu")) x[[f]][i, ] else x[[f]][i])
  stats::setNames(par, vctrs::fields(x))
}

# Step through the states of one model, for several paths (rows). The paths are
# given by standard normal innovations `z` or their values `y` (a matrix with a
# column for each step). Gives `y`, and the point forecast (`mu`) and standard
# deviation (`sd`) of each step given the earlier steps of its path.
ets_paths <- function(par, z = NULL, y = NULL) {
  dims <- dim(z %||% y)
  n <- dims[1L]
  mu <- sd <- out <- matrix(0, n, dims[2L])
  l <- rep(par$l, n)
  b <- rep(par$b, n)
  m <- length(par$s)
  s <- matrix(par$s, n, m, byrow = TRUE)
  trend_m <- par$trend %in% c("M", "Md")
  season_m <- par$season == "M"

  for (t in seq_len(dims[2L])) {
    k <- (t - 1L) %% m + 1L
    bp <- if (trend_m) b^par$phi else b * par$phi
    q <- if (trend_m) l * bp else l + bp
    if (par$trend == "N") q <- l
    mu[, t] <- if (season_m) q * s[, k] else q + s[, k]
    sd[, t] <- if (par$error == "M") par$sigma * abs(mu[, t]) else par$sigma
    e <- if (is.null(y)) {
      z[, t] * par$sigma * (if (par$error == "M") mu[, t] else 1)
    } else {
      y[, t] - mu[, t]
    }
    out[, t] <- mu[, t] + e

    # Update the states with the error on the scale of the values
    es <- if (season_m) e / s[, k] else e
    if (par$trend != "N") b <- bp + par$beta * (if (trend_m) es / l else es)
    l <- q + par$alpha * es
    if (par$season != "N") s[, k] <- s[, k] + par$gamma * (if (season_m) e / q else e)
  }
  list(y = out, mu = mu, sd = sd)
}

# The matrices of models with multiplicative errors which are linear in their
# states `z`, given the innovation `e`:
#
#   y = w'z (1 + e), z' = (K0 + K1 e + K2 e^2) z
#
# The states are the level, slope and seasons, or the products of the level and
# slope with the seasons if the season is multiplicative.
ets_matrices <- function(par) {
  phi <- par$phi
  m <- length(par$s)
  rotate <- diag(m)[c(seq_len(m)[-1L], 1L), , drop = FALSE]
  update <- matrix(0, m, m)
  update[m, 1L] <- par$gamma
  first <- as.numeric(seq_len(m) == 1L)
  trend <- matrix(c(1, 0, phi, phi), 2L)
  if (par$season == "M") {
    trend_e <- rbind(par$alpha * c(1, phi), par$beta * c(1, phi))
    return(list(
      z = as.vector(kronecker(c(par$l, par$b), par$s)),
      w = as.vector(kronecker(c(1, phi), first)),
      K0 = kronecker(trend, rotate),
      K1 = kronecker(trend_e, rotate) + kronecker(trend, update),
      K2 = kronecker(trend_e, update)
    ))
  }
  w <- c(1, phi, first)
  g <- c(par$alpha, par$beta, par$gamma * (seq_len(m) == m))
  K0 <- rbind(cbind(trend, matrix(0, 2L, m)), cbind(matrix(0, m, 2L), rotate))
  list(z = c(par$l, par$b, par$s), w = w, K0 = K0, K1 = outer(g, w), K2 = 0 * K0)
}

# The mean and covariance of one model: exact if the model is linear in its
# states, or otherwise estimated from `times` simulated paths
ets_moments <- function(par, times = 5000) {
  h <- length(par$mu)
  if (par$error == "A" || par$trend %in% c("M", "Md")) {
    y <- ets_paths(par, z = matrix(stats::rnorm(times * h), times))$y
    return(list(mu = colMeans(y), sigma = stats::cov(y)))
  }

  K <- ets_matrices(par)
  v <- par$sigma^2
  K_mean <- K$K0 + v * K$K2
  mean <- numeric(h)
  second <- matrix(0, h, h)
  z <- K$z
  P <- tcrossprod(z)
  for (t in seq_len(h)) {
    Pw <- P %*% K$w
    mean[t] <- sum(K$w * z)
    second[t, t] <- sum(K$w * Pw) * (1 + v)
    # E[z y_t] for the states of each later step
    cross <- (K$K0 + v * (K$K1 + K$K2)) %*% Pw
    for (u in seq_len(h - t) + t) {
      second[t, u] <- second[u, t] <- sum(K$w * cross)
      cross <- K_mean %*% cross
    }
    P02 <- K$K0 %*% P %*% t(K$K2)
    P <- K$K0 %*% P %*% t(K$K0) + v * (K$K1 %*% P %*% t(K$K1) + P02 + t(P02)) +
      3 * v^2 * K$K2 %*% P %*% t(K$K2)
    z <- as.vector(K_mean %*% z)
  }
  list(mu = mean, sigma = second - tcrossprod(mean))
}

#' @export
format.dist_nonlinear_ets <- function(x, ...) {
  sprintf("%s[%i]", ets_name(x), ncol(x[["mu"]]))
}

#' @export
n_variates.dist_nonlinear_ets <- function(x, ...) {
  rep_len(ncol(x[["mu"]]), nrow(x[["mu"]]))
}

#' @export
log_density.dist_nonlinear_ets <- function(x, at, ...) {
  n <- nrow(x[["mu"]])
  at <- mv_arg_rows(at, n)
  vapply(seq_len(n), function(i) {
    path <- ets_paths(ets_par(x, i), y = t(at[[i]]))
    sum(stats::dnorm(path$y, path$mu, path$sd, log = TRUE))
  }, numeric(1L))
}

#' @export
density.dist_nonlinear_ets <- function(x, at, ...) {
  exp(log_density(x, at, ...))
}

#' @export
generate.dist_nonlinear_ets <- function(x, times, ...) {
  h <- ncol(x[["mu"]])
  times <- vctrs::vec_recycle(times, nrow(x[["mu"]]))
  lapply(seq_along(times), function(i) {
    ets_paths(ets_par(x, i), z = matrix(stats::rnorm(times[[i]] * h), ncol = h))$y
  })
}

# Samples of simulated paths, as a family record
ets_as_sample <- function(x, times) {
  dist_sample(generate(x, rep_len(times, nrow(x[["mu"]]))))@x[[1L]]
}

#' @export
cdf.dist_nonlinear_ets <- function(x, q, ..., times = 5000, tail = "lower") {
  cdf(ets_as_sample(x, times), q, tail = tail)
}

#' @export
quantile.dist_nonlinear_ets <- function(x, p, kind = c("marginal", "equicoordinate"), ..., times = 5000, tail = "lower") {
  quantile(ets_as_sample(x, times), p, kind = match.arg(kind), tail = tail)
}

#' @export
median.dist_nonlinear_ets <- function(x, ..., times = 5000) {
  median(ets_as_sample(x, times))
}

#' @export
support.dist_nonlinear_ets <- function(x, ...) {
  mv_support(x[["mu"]])
}

#' @export
mean.dist_nonlinear_ets <- function(x, ..., times = 5000) {
  do.call(rbind, lapply(seq_len(nrow(x[["mu"]])), function(i) ets_moments(ets_par(x, i), times)$mu))
}

#' @export
covariance.dist_nonlinear_ets <- function(x, ..., times = 5000) {
  lapply(seq_len(nrow(x[["mu"]])), function(i) ets_moments(ets_par(x, i), times)$sigma)
}

#' @export
variance.dist_nonlinear_ets <- function(x, ...) {
  do.call(rbind, lapply(covariance(x, ...), diag))
}

# The first step is normal, and later steps are samples from the same paths
#' @export
record_marginals.dist_nonlinear_ets <- function(x, j, ..., times = 5000) {
  out <- record_marginals(ets_as_sample(x, times), j)
  mu <- x[["mu"]][1L, 1L]
  out[j == 1L] <- dist_normal(mu, x[["sigma"]] * (if (x[["error"]] == "M") abs(mu) else 1))
  out
}

#' @export
joint_marginal.dist_nonlinear_ets <- function(x, j, ..., times = 5000) {
  joint_marginal(ets_as_sample(x, times), j)
}
