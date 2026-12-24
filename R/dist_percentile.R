#' Quantile distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The Quantile distribution is a non-parametric distribution defined by
#' a set of values at specified quantile probabilities. This distribution is
#' useful for representing empirical distributions or elicited expert
#' knowledge when only quantile information is available. The distribution
#' uses linear interpolation between quantiles and can be used to
#' approximate complex distributions that may not have simple parametric forms.
#'
#' The same distribution can also be described by the cumulative probabilities
#' at a set of values rather than the values at a set of cumulative
#' probabilities, which is provided by [dist_cdf()].
#'
#' @param x A list of values
#' @param quantile A list of quantile probabilities (between 0 and 1)
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_quantile")`
#'
#'   In the following, let \eqn{X} be a Quantile random variable defined by
#'   values \eqn{x_1, x_2, \ldots, x_n} at quantile probabilities
#'   \eqn{q_1, q_2, \ldots, q_n} where \eqn{0 \le q_i \le 1}.
#'
#'   **Support**: \eqn{[\min(x_i), \max(x_i)]} if \eqn{\min(q_i) > 0} or
#'   \eqn{\max(q_i) < 1}, otherwise support is approximated from the
#'   specified quantiles.
#'
#'   **Mean**: Approximated numerically using spline interpolation and
#'   numerical integration:
#'
#'   \deqn{
#'     E(X) \approx \int_0^1 Q(u) du
#'   }{
#'     E(X) ≈ integral_0^1 Q(u) du
#'   }
#'
#'   where \eqn{Q(u)} is a spline function interpolating the quantile values.
#'
#'   **Variance**: Calculated from the linearly interpolated quantiles, for which
#'   \eqn{X} is uniformly distributed between neighbouring values:
#'
#'   \deqn{
#'     \text{Var}(X) = \sum_i (q_{i+1} - q_i) \frac{(x_i - \mu)^2 + (x_i - \mu)(x_{i+1} - \mu) + (x_{i+1} - \mu)^2}{3}
#'   }{
#'     Var(X) = sum_i (q_{i+1} - q_i) ((x_i - \mu)^2 + (x_i - \mu)(x_{i+1} - \mu) + (x_{i+1} - \mu)^2) / 3
#'   }
#'
#'   where \eqn{\mu} is the mean of the interpolated distribution. Any
#'   probability below \eqn{q_1} or above \eqn{q_n} is placed at \eqn{x_1} or
#'   \eqn{x_n}, since nothing is known about the distribution beyond them. The
#'   variance is therefore too small when the quantiles don't cover the tails.
#'   For example, quantiles of a normal distribution from 10% to 90% give a
#'   variance that is about 30% too small.
#'
#'   **Probability density function (p.d.f)**: Approximated numerically using
#'   kernel density estimation from generated samples.
#'
#'   **Cumulative distribution function (c.d.f)**: Defined by linear
#'   interpolation:
#'
#'   \deqn{
#'     F(t) = \begin{cases}
#'       q_1 & \text{if } t < x_1 \\
#'       q_i + \frac{(t - x_i)(q_{i+1} - q_i)}{x_{i+1} - x_i} & \text{if } x_i \le t < x_{i+1} \\
#'       q_n & \text{if } t \ge x_n
#'     \end{cases}
#'   }{
#'     F(t) = q_i + (t - x_i)(q_{i+1} - q_i) / (x_{i+1} - x_i) for x_i ≤ t < x_{i+1}
#'   }
#'
#'   **Quantile function**: Defined by linear interpolation:
#'
#'   \deqn{
#'     Q(u) = x_i + \frac{(u - q_i)(x_{i+1} - x_i)}{q_{i+1} - q_i}
#'   }{
#'     Q(u) = x_i + (u - q_i)(x_{i+1} - x_i) / (q_{i+1} - q_i)
#'   }
#'
#'   for \eqn{q_i \le u \le q_{i+1}}.
#'
#' @seealso [dist_cdf()], [dist_density()]
#'
#' @examples
#' dist <- dist_normal()
#' probs <- seq(0.01, 0.99, by = 0.01)
#' x <- vapply(probs, quantile, double(1L), x = dist)
#' dist_quantile(list(x), list(probs))
#' dist_percentile(list(x), list(probs * 100))
#'
#' @export
dist_quantile <- function(x, quantile){
  x <- as_list_of(x, .ptype = double())
  quantile <- as_list_of(quantile, .ptype = double())
  new_dist(x = x, quantile = quantile, class = "dist_quantile")
}

#' @rdname dist_quantile
#' @param percentile A list of percentiles (between 0 and 100)
#' @export
dist_percentile <- function(x, percentile){
  x <- as_list_of(x, .ptype = double())
  percentile <- as_list_of(percentile, .ptype = double())
  quantile <- as_list_of(lapply(percentile, function(p) p / 100), .ptype = double())
  new_dist(x = x, quantile = quantile, class = "dist_quantile")
}

#' @export
format.dist_quantile <- function(x, ...){
  sprintf("quantile[%s]", lengths(x[["x"]]))
}

#' @export
density.dist_quantile <- function(x, at, ...){
  grid_map(x[["x"]], x[["quantile"]], at, interp_density, ...)
}

#' @export
quantile.dist_quantile <- function(x, p, ..., tail = "lower"){
  if(tail == "upper") p <- 1 - p
  grid_map(x[["x"]], x[["quantile"]], p, interp_quantile)
}

#' @export
cdf.dist_quantile <- function(x, q, ..., tail = "lower"){
  p <- grid_map(x[["x"]], x[["quantile"]], q, interp_cdf)
  if (tail == "lower") p else 1 - p
}

#' @export
generate.dist_quantile <- function(x, times, ...){
  grid_generate(x[["x"]], x[["quantile"]], times, interp_generate)
}

#' @export
mean.dist_quantile <- function(x, ...) {
  grid_map(x[["x"]], x[["quantile"]], NULL, function(x, p, at) interp_mean(x, p))
}

#' @export
covariance.dist_quantile <- function(x, ...) {
  grid_map(x[["x"]], x[["quantile"]], NULL, function(x, p, at) interp_variance(x, p))
}

#' @export
support.dist_quantile <- function(x, ...) {
  interp_support(x[["x"]], x[["quantile"]])
}

# Grid distributions store one grid per distribution, as list fields of
# varying length. These apply a function to the grids of each distribution in
# turn, pairing the size `n` (or 1) argument `at` with the distributions by
# position. `f(grid_x, grid_y, at)` returns a single number.
grid_map <- function(x, y, at, f, ...) {
  n <- length(x)
  if(!is.null(at)) at <- vctrs::vec_recycle(at, n)
  vapply(
    seq_len(n), function(i) f(x[[i]], y[[i]], at[i], ...), double(1L)
  )
}

# Generate `times[i]` draws from the grids of the `i`th distribution, with
# `f(grid_x, grid_y, times)` returning the draws.
grid_generate <- function(x, y, times, f) {
  times <- vctrs::vec_recycle(times, length(x))
  lapply(seq_along(x), function(i) f(x[[i]], y[[i]], times[i]))
}

# Core computations shared by dist_quantile() and dist_cdf(), which both
# describe a distribution by the values `x` at the cumulative probabilities `p`.
# Linear interpolation between the given points is its own inverse, so the same
# computations describe both parameterisations.

interp_density <- function(x, p, at, ...) {
  d <- density(
    interp_generate(x, p, 1000), from = min(at, x), to = max(at, x), ..., na.rm = TRUE
  )
  stats::approx(d$x, d$y, xout = at)$y
}

interp_quantile <- function(x, p, at) {
  out <- x[match(at, p)]
  out[is.na(out)] <- stats::approx(x = p, y = x, xout = at[is.na(out)])$y
  out
}

interp_cdf <- function(x, p, q) {
  stats::approx(x = x, y = p, xout = q)$y
}

interp_generate <- function(x, p, times) {
  stats::approx(p, x, xout = stats::runif(times, min(p), max(p)))$y
}

interp_mean <- function(x, p) {
  # Fit a spline to the quantile probabilities
  spline_fit <- stats::splinefun(p, x)

  # Use numerical integration to estimate the mean
  stats::integrate(spline_fit, lower = 0, upper = 1)$value
}

interp_variance <- function(x, p) {
  if (anyNA(x) || anyNA(p)) return(NA_real_)
  i <- order(p, x)
  # Nothing is known beyond the outermost points, so place any remaining
  # probability at them
  x <- x[c(i[1L], i, i[length(i)])]
  p <- c(0, p[i], 1)

  # A mixture of uniform distributions between each pair of points. Centring
  # before squaring keeps precision when the mean is much larger than the spread.
  w <- diff(p)
  a <- x[-length(x)]
  b <- x[-1L]
  mu <- sum(w * (a + b) / 2)
  a <- a - mu
  b <- b - mu
  sum(w * (a^2 + a * b + b^2) / 3)
}

interp_support <- function(x, p) {
  n <- length(x)
  new_support_region(
    rep_len(list(double()), n),
    lapply(x, range),
    lapply(p, function(p) !near(range(p), 0))
  )
}
