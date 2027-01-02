#' Cumulative distribution function distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The CDF distribution is a non-parametric distribution defined by the
#' cumulative probabilities at a set of values. This distribution is useful for
#' representing empirical distributions or elicited expert knowledge when only
#' the probability of being below some values is available. The distribution
#' uses linear interpolation between the given points and can be used to
#' approximate complex distributions that may not have simple parametric forms.
#'
#' The same distribution can be described by the values at a set of cumulative
#' probabilities rather than the cumulative probabilities at a set of values,
#' which is provided by [dist_quantile()]. Since the interpolation between the
#' given points is linear, and linear interpolation is its own inverse,
#' `dist_cdf(x, p)` and `dist_quantile(x, p)` describe exactly the same
#' distribution.
#'
#' @param x A list of values
#' @param cdf A list of cumulative probabilities (between 0 and 1) at `x`
#' @inheritParams dist_quantile
#'
#' @details
#'
#' The options `interpolate`, `scale`, `tails`, `lower` and `upper` are those
#' of [dist_quantile()], but here the c.d.f. is interpolated: \eqn{u = s(F)}
#' as a function of \eqn{x}, with the quantile function its exact inverse.
#' They need `x` to be strictly increasing, and the probabilities inside
#' (0, 1) for the probit and logit scales.
#'
#' `r pkgdown_doc_link("dist_cdf")`
#'
#'   In the following, let \eqn{X} be a CDF random variable defined by the
#'   cumulative probabilities \eqn{p_1, p_2, \ldots, p_n} at the values
#'   \eqn{x_1, x_2, \ldots, x_n} where \eqn{0 \le p_i \le 1}.
#'
#'   **Support**: \eqn{[\min(x_i), \max(x_i)]} if \eqn{\min(p_i) > 0} or
#'   \eqn{\max(p_i) < 1}, otherwise support is approximated from the
#'   specified cumulative probabilities.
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
#'   where \eqn{Q(u)} is a spline function interpolating the values.
#'
#'   **Variance**: Calculated from the linearly interpolated values, for which
#'   \eqn{X} is uniformly distributed between neighbouring values. Any
#'   probability below \eqn{p_1} or above \eqn{p_n} is placed at \eqn{x_1} or
#'   \eqn{x_n}, so the variance is too small when the tails aren't covered. See
#'   [dist_quantile()] for details.
#'
#'   **Probability density function (p.d.f)**: The slope of the linearly
#'   interpolated c.d.f, which is constant between the given values:
#'
#'   \deqn{
#'     f(t) = \frac{p_{i+1} - p_i}{x_{i+1} - x_i}
#'   }{
#'     f(t) = (p_{i+1} - p_i) / (x_{i+1} - x_i)
#'   }
#'
#'   for \eqn{x_i \le t < x_{i+1}}, and zero beyond the given values. It is
#'   infinite at repeated values of \eqn{x} with different probabilities, which
#'   are point masses.
#'
#'   The accuracy of the density depends on the number of values given. For exact
#'   quantiles or probabilities more values are better, and 100 to 200 are
#'   usually enough. For those estimated from a sample of size \eqn{n}, about
#'   \eqn{2 n^{1/3}}{2 n^(1/3)} values are suitable, as more values add noise to
#'   the density. Consider [dist_sample()] or a kernel density estimate with
#'   [dist_density()] for a smooth density from a sample.
#'
#'   **Cumulative distribution function (c.d.f)**: Defined by linear
#'   interpolation:
#'
#'   \deqn{
#'     F(t) = \begin{cases}
#'       p_1 & \text{if } t < x_1 \\
#'       p_i + \frac{(t - x_i)(p_{i+1} - p_i)}{x_{i+1} - x_i} & \text{if } x_i \le t < x_{i+1} \\
#'       p_n & \text{if } t \ge x_n
#'     \end{cases}
#'   }{
#'     F(t) = p_i + (t - x_i)(p_{i+1} - p_i) / (x_{i+1} - x_i) for x_i ≤ t < x_{i+1}
#'   }
#'
#'   **Quantile function**: Defined by linear interpolation:
#'
#'   \deqn{
#'     Q(u) = x_i + \frac{(u - p_i)(x_{i+1} - x_i)}{p_{i+1} - p_i}
#'   }{
#'     Q(u) = x_i + (u - p_i)(x_{i+1} - x_i) / (p_{i+1} - p_i)
#'   }
#'
#'   for \eqn{p_i \le u \le p_{i+1}}.
#'
#' @seealso [dist_quantile()], [dist_density()]
#'
#' @examples
#' # A distribution given by its cumulative distribution function over a grid
#' at <- seq(-3, 3, by = 0.1)
#' dist <- dist_cdf(list(at), list(pnorm(at)))
#'
#' dist
#' cdf(dist, 1.96)
#' quantile(dist, 0.975)
#'
#' # The same distribution described by its quantiles
#' dist_quantile(list(at), list(pnorm(at)))
#'
#' @export
dist_cdf <- function(x, cdf, interpolate = "linear", scale = "identity",
                     tails = "none", lower = -Inf, upper = Inf){
  x <- as_list_of(x, .ptype = double())
  cdf <- as_list_of(cdf, .ptype = double())
  args <- grid_options(x, cdf, interpolate, scale, tails, lower, upper,
                       grid_arg = "cdf")
  new_dist(
    x = as_list_of(args$x, .ptype = double()),
    cdf = as_list_of(args$p, .ptype = double()),
    interpolate = args$interpolate, scale = args$scale, tails = args$tails,
    lower = args$lower, upper = args$upper,
    class = "dist_cdf"
  )
}

#' @export
format.dist_cdf <- function(x, ...){
  sprintf("cdf[%s]", lengths(x[["x"]]))
}

#' @export
density.dist_cdf <- function(x, at, ...){
  deprecate_kde_args(...)
  grid_apply(x, "cdf", at, grid_dist_density, interp_density)
}

#' @export
quantile.dist_cdf <- function(x, p, ..., tail = "lower"){
  if(tail == "upper") p <- 1 - p
  grid_apply(x, "cdf", p, grid_dist_quantile, interp_quantile)
}

#' @export
cdf.dist_cdf <- function(x, q, ..., tail = "lower"){
  p <- grid_apply(x, "cdf", q, grid_dist_cdf, grid_interp)
  if (tail == "lower") p else 1 - p
}

#' @export
generate.dist_cdf <- function(x, times, ...){
  grid_apply(
    x, "cdf", as.integer(times), function(g, times) grid_dist_quantile(g, stats::runif(times)),
    interp_generate, .ptype = list()
  )
}

#' @export
mean.dist_cdf <- function(x, ...) {
  grid_apply(
    x, "cdf", NULL, function(g, at) grid_dist_moment(g, identity),
    function(x, p, at) grid_map(x, p, NULL, function(x, p, at) interp_mean(x, p))
  )
}

#' @export
covariance.dist_cdf <- function(x, ...) {
  grid_apply(
    x, "cdf", NULL, grid_dist_variance,
    function(x, p, at) grid_map(x, p, NULL, function(x, p, at) interp_variance(x, p))
  )
}

#' @export
support.dist_cdf <- function(x, ...) {
  grid_apply_support(x, "cdf")
}

#' @export
is_dist_continuous.dist_cdf <- function(x, ...) {
  # Repeated values are point masses, as are bounds with probability beyond them
  !vapply(x[["x"]], anyDuplicated, integer(1L)) & !grid_apply(
    x, "cdf", NULL, function(g, at) grid_dist_censored(g),
    function(x, p, at) logical(length(x)), .ptype = logical()
  )
}
