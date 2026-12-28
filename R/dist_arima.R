#' The ARIMA distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The joint distribution of the next `h` values of an autoregressive integrated
#' moving average (ARIMA) process with normal innovations, given its past. Each
#' distribution is a chain of `h` dependent steps, which is a single multivariate
#' distribution with a variate for each step. Use [subvec::unfurl_longer()] for
#' a vector with one position for each step (see [class_variates]).
#'
#' @param h The number of steps ahead (the number of variates), for each
#'   distribution. A chain of one step is a [dist_normal()].
#' @param ar,ma The autoregressive and moving average coefficients: a vector (one
#'   distribution), a matrix with a row for each distribution, or a list of
#'   vectors.
#' @param d The order of differencing.
#' @param seasonal_ar,seasonal_ma,seasonal_d The coefficients and order of
#'   differencing of the seasonal terms, given as for `ar`, `ma` and `d`.
#' @param period The number of steps in each season.
#' @param sigma The standard deviation of the innovations.
#' @param constant The constant of the ARIMA equation.
#' @param mu Values added to each step, such as the regression mean of a
#'   regression with ARIMA errors: a number, or values for each step given as for
#'   `ar`.
#' @param y The past values of the process, with the most recent last (excluding
#'   any regression mean). At least
#'   `length(ar) + d + period * (length(seasonal_ar) + seasonal_d)` values are
#'   needed, or they are zero by default. Given as for `ar`.
#' @param e The past innovations, with the most recent last. At least
#'   `length(ma) + period * length(seasonal_ma)` values are needed, or they are zero by
#'   default. Given as for `ar`.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_arima")`
#'
#'   In the following, let \eqn{Y_1, \ldots, Y_h} be the next `h` values of the
#'   process
#'
#'   \deqn{
#'     \phi(B)\Phi(B^m)(1 - B)^d(1 - B^m)^D Y_t = c + \theta(B)\Theta(B^m)\varepsilon_t,
#'     \quad \varepsilon_t \sim N(0, \sigma^2)
#'   }{
#'     phi(B) Phi(B^m) (1 - B)^d (1 - B^m)^D Y_t = c + theta(B) Theta(B^m) e_t, e_t ~ N(0, sigma^2)
#'   }
#'
#'   where \eqn{B} is the backshift operator, \eqn{\phi(B) = 1 - \phi_1 B - \cdots}
#'   has the coefficients `ar`, \eqn{\theta(B) = 1 + \theta_1 B + \cdots} has the
#'   coefficients `ma`, and \eqn{m} is the `period`. The signs of the coefficients
#'   are those of [stats::arima()].
#'
#'   **Support**: \eqn{R^h}
#'
#'   **Mean**: The point forecasts \eqn{\mu_1, \ldots, \mu_h}, computed
#'   recursively from the ARIMA equation with future innovations of zero.
#'
#'   **Covariance**: With \eqn{\psi_j} the coefficients of the MA(\eqn{\infty})
#'   form (\eqn{\psi_0 = 1}),
#'
#'   \deqn{
#'     \textrm{Cov}(Y_s, Y_t) = \sigma^2 \sum_{j=1}^{\min(s, t)} \psi_{s-j}\psi_{t-j}
#'   }{
#'     Cov(Y_s, Y_t) = sigma^2 sum_{j=1}^{min(s, t)} psi_{s-j} psi_{t-j}
#'   }
#'
#'   **Probability density function**: The product of the conditional densities
#'   of each step given the earlier steps,
#'
#'   \deqn{
#'     f(y) = \prod_{t=1}^h \frac{1}{\sigma\sqrt{2\pi}} e^{-\varepsilon_t^2 / (2\sigma^2)}
#'   }{
#'     f(y) = prod_{t=1}^h dnorm(e_t, 0, sigma)
#'   }
#'
#'   where \eqn{\varepsilon_t} are the innovations giving \eqn{y}.
#'
#'   The distribution is conditional on the past values and innovations, and
#'   doesn't include the uncertainty of the coefficients.
#'
#' @seealso [dist_ets()], [dist_multivariate_normal()], [stats::arima()]
#'
#' @examples
#' # An AR(1) process, last observed at 5
#' dist <- dist_arima(h = 4, ar = 0.8, y = 5)
#' dist
#' mean(dist)
#' covariance(dist)
#'
#' # The distribution of each step, which are dependent
#' steps <- subvec::unfurl_longer(dist)
#' steps
#' hilo(steps, 80)
#' generate(steps, 3)
#'
#' # The change between steps, the total, and the chance of an increase
#' variance(steps[4] - steps[3])
#' sum(steps)
#' steps[4] > steps[1]
#'
#' # A random walk, and the airline model
#' dist_arima(h = 12, d = 1, y = 10)
#' dist_arima(
#'   h = 12, d = 1, ma = -0.4, seasonal_d = 1, seasonal_ma = -0.6, period = 12,
#'   sigma = 0.04, y = log(AirPassengers)
#' )
#'
#' @name dist_arima
#' @export
dist_arima <- function(h, ar = numeric(), d = 0, ma = numeric(),
                       seasonal_ar = numeric(), seasonal_d = 0, seasonal_ma = numeric(), period = 1,
                       sigma = 1, constant = 0, mu = 0, y = NULL, e = NULL) {
  check_required(h)
  call <- rlang::current_env()
  coefs <- list(
    ar = ar, ma = ma, seasonal_ar = seasonal_ar, seasonal_ma = seasonal_ma,
    mu = mu, y = y %||% numeric(), e = e %||% numeric()
  )
  coefs[] <- lapply(names(coefs), function(arg) chain_param_list(coefs[[arg]], arg, call))
  args <- vec_recycle_common(
    h = chain_steps(h), d = vec_cast(d, integer()), seasonal_d = vec_cast(seasonal_d, integer()),
    period = vec_cast(period, integer()), sigma = vec_cast(sigma, double()),
    constant = vec_cast(constant, double()), !!!coefs
  )
  if (any(args$sigma < 0, na.rm = TRUE)) abort("The `sigma` parameter of an ARIMA distribution must be non-negative.")
  if (any(args$d < 0 | args$seasonal_d < 0, na.rm = TRUE)) abort("The orders of differencing (`d` and `seasonal_d`) must be non-negative.")
  if (any(args$period < 1, na.rm = TRUE)) abort("The `period` must be at least 1.")

  chains <- .mapply(arima_chain, args, list(has_y = !is.null(y), has_e = !is.null(e)))
  new_linear_chain(
    mu = lapply(chains, `[[`, "mu"), psi = lapply(chains, `[[`, "psi"),
    sigma = args$sigma, model = vapply(chains, `[[`, character(1L), "model"),
    class = "dist_arima"
  )
}

# The number of steps of each chain
chain_steps <- function(h, call = rlang::caller_env()) {
  h <- vec_cast(h, integer(), x_arg = "h", call = call)
  if (anyNA(h) || any(h < 1L)) abort("`h` must be a positive number of steps.", call = call)
  h
}

# A parameter with a vector for each distribution, as a list
chain_param_list <- function(x, arg, call) {
  if (inherits(x, "ts")) x <- as.vector(x)
  if (vec_is_list(x)) x[vapply(x, is.null, logical(1L))] <- list(numeric()) else x <- as_param_array(x, 1L, double(), arg = arg, call = call)
  if (is.matrix(x)) return(lapply(seq_len(nrow(x)), function(i) as.vector(x[i, ])))
  lapply(x, function(v) vec_cast(as.vector(v), double(), x_arg = arg, call = call))
}

# The coefficients of the product of two polynomials (from the constant term)
poly_mult <- function(a, b) {
  out <- numeric(length(a) + length(b) - 1L)
  for (i in seq_along(a)) {
    at <- i + seq_along(b) - 1L
    out[at] <- out[at] + a[i] * b
  }
  out
}

# The last `n` values of the past of a chain, which is zero if not given
chain_past <- function(x, n, given, arg) {
  if (!given) return(numeric(n))
  if (length(x) < n) {
    abort(sprintf("`%s` must have at least %i past values, not %i.", arg, n, length(x)), call = NULL)
  }
  x[seq(to = length(x), length.out = n)]
}

# The mean and effects of innovations for the steps of one ARIMA process
arima_chain <- function(h, d, seasonal_d, period, sigma, constant, ar, ma,
                        seasonal_ar, seasonal_ma, mu, y, e, has_y, has_e) {
  seasonal <- length(seasonal_ar) || length(seasonal_ma) || seasonal_d > 0L
  model <- sprintf("ARIMA(%i,%i,%i)", length(ar), d, length(ma))
  if (seasonal) model <- sprintf("%s(%i,%i,%i)_%i", model, length(seasonal_ar), seasonal_d, length(seasonal_ma), period)
  if (anyNA(c(d, seasonal_d, period, sigma, constant, ar, ma, seasonal_ar, seasonal_ma, mu))) {
    return(list(mu = NULL, psi = NULL, model = NA_character_))
  }

  spaced <- function(x) if (length(x)) as.vector(rbind(matrix(0, period - 1L, length(x)), x)) else x
  phi <- poly_mult(c(1, -ar), c(1, -spaced(seasonal_ar)))
  for (k in seq_len(d)) phi <- poly_mult(phi, c(1, -1))
  for (k in seq_len(seasonal_d)) phi <- poly_mult(phi, c(1, -spaced(1)))
  phi <- -phi[-1L]
  theta <- poly_mult(c(1, ma), c(1, spaced(seasonal_ma)))[-1L]
  p <- length(phi)
  q <- length(theta)

  # The point forecasts, with future innovations of zero
  y <- c(chain_past(y, p, has_y, "y"), numeric(h))
  e <- c(chain_past(e, q, has_e, "e"), numeric(h))
  for (t in seq_len(h)) {
    y[p + t] <- constant + sum(phi * y[p + t - seq_len(p)]) + sum(theta * e[q + t - seq_len(q)])
  }
  if (!length(mu) %in% c(1L, h)) {
    abort(sprintf("`mu` must have a value for each of the %i steps, or a single value.", h), call = NULL)
  }
  mu <- y[p + seq_len(h)] + mu
  if (anyNA(mu)) return(list(mu = NULL, psi = NULL, model = NA_character_))
  psi <- if (h > 1L) stats::ARMAtoMA(phi, theta, h - 1L)
  list(mu = mu, psi = c(1, psi), model = model)
}
