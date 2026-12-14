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
#' @param interpolate How the grid is interpolated: `"linear"`, or
#'   `"monotone"` for a monotone cubic spline (Fritsch and Carlson, 1980),
#'   which gives a smooth density.
#' @param scale The scale of the probabilities in which the grid is
#'   interpolated: `"identity"`, `"probit"` (\eqn{\Phi^{-1}(p)}) or `"logit"`
#'   (\eqn{\log(p / (1 - p))}). In the probit scale the quantiles of a normal
#'   distribution are linear, so it suits distributions with normal-like tails.
#' @param tails Beyond the grid, either `"none"` (the distribution is missing
#'   there) or `"linear"`, which continues the outermost interval in the
#'   interpolation scale. Linear tails are normal in the probit scale,
#'   exponential in the logit scale, and uniform in the identity scale.
#' @param lower,upper Bounds of the support. The interpolated distribution is
#'   censored to them: any probability beyond a bound is placed on it.
#'
#' @details
#'
#' With the default options the distribution is linearly interpolated between
#' the given points, as described below. The other options interpolate the
#' quantile function \eqn{Q} as a function of \eqn{u = s(p)}, where \eqn{s} is
#' the `scale`; they change how the distribution is filled in between and
#' beyond the points, not the points themselves. With them the c.d.f. is the
#' exact inverse of the quantile function, the density is its derivative
#' \eqn{f(x) = s^{-1\prime}(u) / Q'(u)} with \eqn{u = s(F(x))}, and the mean
#' and variance integrate the quantile function (they are missing without
#' tails, unless the grid spans probabilities 0 to 1). These options need the
#' probabilities to be strictly increasing, and inside (0, 1) for the probit
#' and logit scales.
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
#'   **Variance**: Approximated numerically.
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
#' # A smooth distribution with normal tails from a coarser grid
#' probs <- c(0.01, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95, 0.99)
#' dist <- dist_quantile(
#'   list(stats::qchisq(probs, 3)), list(probs),
#'   interpolate = "monotone", scale = "probit", tails = "linear", lower = 0
#' )
#' cdf(dist, c(0.1, 7.81, 20))
#' density(dist, 2)
#'
#' @export
dist_quantile <- function(x, quantile, interpolate = "linear",
                          scale = "identity", tails = "none",
                          lower = -Inf, upper = Inf){
  x <- as_list_of(x, .ptype = double())
  quantile <- as_list_of(quantile, .ptype = double())
  args <- grid_options(x, quantile, interpolate, scale, tails, lower, upper,
                       grid_arg = "quantile")
  new_dist(
    x = as_list_of(args$x, .ptype = double()),
    quantile = as_list_of(args$p, .ptype = double()),
    interpolate = args$interpolate, scale = args$scale, tails = args$tails,
    lower = args$lower, upper = args$upper,
    class = "dist_quantile"
  )
}

#' @rdname dist_quantile
#' @param percentile A list of percentiles (between 0 and 100)
#' @param ... Options passed to `dist_quantile()`.
#' @export
dist_percentile <- function(x, percentile, ...){
  percentile <- as_list_of(percentile, .ptype = double())
  dist_quantile(x, lapply(percentile, function(p) p / 100), ...)
}

#' @export
format.dist_quantile <- function(x, ...){
  sprintf("quantile[%s]", lengths(x[["x"]]))
}

#' @export
density.dist_quantile <- function(x, at, ...){
  grid_apply(x, "quantile", "quantile", at, grid_dist_density,
    function(x, p, at) interp_density(x, p, at, ...))
}

#' @export
quantile.dist_quantile <- function(x, p, ..., tail = "lower"){
  if(tail == "upper") p <- 1 - p
  grid_apply(x, "quantile", "quantile", p, grid_dist_quantile, interp_quantile)
}

#' @export
cdf.dist_quantile <- function(x, q, ..., tail = "lower"){
  p <- grid_apply(x, "quantile", "quantile", q, grid_dist_cdf, interp_cdf)
  if (tail == "lower") p else 1 - p
}

#' @export
generate.dist_quantile <- function(x, times, ...){
  times <- vctrs::vec_recycle(times, length(x[["x"]]))
  grid_apply(x, "quantile", "quantile", times,
    function(g, times) grid_dist_quantile(g, stats::runif(times)),
    interp_generate, combine = identity)
}

#' @export
mean.dist_quantile <- function(x, ...) {
  grid_apply(x, "quantile", "quantile", NULL,
    function(g, at) grid_dist_moment(g, identity),
    function(x, p, at) interp_mean(x, p))
}

#' @export
variance.dist_quantile <- function(x, ...) {
  grid_variance(x, "quantile", "quantile", ...)
}

#' @export
support.dist_quantile <- function(x, ...) {
  grid_apply_support(x, "quantile", "quantile")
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

interp_support <- function(x, p) {
  n <- length(x)
  new_support_region(
    rep_len(list(double()), n),
    lapply(x, range),
    lapply(p, function(p) !near(range(p), 0))
  )
}
