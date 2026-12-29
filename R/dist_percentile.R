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
  interp_generate(x[["x"]], x[["quantile"]], times)
}

#' @export
mean.dist_quantile <- function(x, ...) {
  grid_map(x[["x"]], x[["quantile"]], NULL, function(x, p, at) interp_mean(x, p))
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

# The interval of the `i`th sorted grid `at[[i]]` containing each of the values
# `v[[i]]`, as the position of its start in all of the grids together. This is
# the last one of any tied values. The search is all that needs to be done for
# each grid in turn, and `.bincode()` is quick for a single value.
grid_interval <- function(at, v) {
  size <- lengths(at)
  j <- .mapply(function(at, v) .bincode(v, at, FALSE, TRUE), list(at, v), NULL)
  j <- as.integer(unlist(j, use.names = FALSE))
  # Values can be beyond the last point due to rounding error
  id <- rep(seq_along(at), lengths(v))
  beyond <- which(is.na(j))
  j[beyond] <- size[id[beyond]] - 1L
  j + (cumsum(size) - size)[id]
}

# Core computations shared by dist_quantile() and dist_cdf(), which both
# describe a distribution by the values `x` at the cumulative probabilities `p`.
# Linear interpolation between the given points is its own inverse, so the same
# computations describe both parameterisations.

interp_density <- function(x, p, at, ...) {
  d <- density(
    interp_generate(list(x), list(p), 1000)[[1L]], from = min(at, x), to = max(at, x), ..., na.rm = TRUE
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

# Generate `times[i]` draws from the `i`th distribution, where `x` and `p` are
# lists with the grids of each distribution. This gives the same values as
# `approx(p[[i]], x[[i]], runif(times[i], min(p[[i]]), max(p[[i]])))`.
interp_generate <- function(x, p, times) {
  n <- length(x)
  times <- vctrs::vec_recycle(times, n)
  size <- lengths(p)
  if (any(lengths(x) != size)) {
    abort("The values and probabilities of a distribution must be the same length.")
  }
  id <- rep(seq_len(n), times)
  lo <- vapply(p, min, numeric(1L))
  hi <- vapply(p, max, numeric(1L))
  u <- stats::runif(length(id), lo[id], hi[id])

  x <- as.list(x)
  p <- as.list(p)
  missing <- FALSE
  for (i in seq_len(n)) {
    has_na <- anyNA(x[[i]]) || anyNA(p[[i]])
    missing <- missing || has_na
    if (has_na || is.unsorted(p[[i]], strictly = TRUE)) {
      points <- interp_points(x[[i]], p[[i]])
      x[[i]] <- points$x
      p[[i]] <- points$p
    }
  }
  if (any(lengths(p) < 2L)) {
    abort("At least two values with different probabilities are needed to interpolate a distribution.")
  }

  j <- grid_interval(p, vctrs::vec_chop(u, sizes = times))
  x <- as.double(unlist(x, use.names = FALSE))
  p <- as.double(unlist(p, use.names = FALSE))
  x0 <- x[j]
  x1 <- x[j + 1L]
  p0 <- p[j]
  p1 <- p[j + 1L]
  out <- x0 + (x1 - x0) * ((u - p0) / (p1 - p0))
  # Draws at a point next to an infinite value
  if (anyNA(out)) {
    i <- which(is.nan(out) & u == p0)
    out[i] <- x0[i]
    i <- which(is.nan(out) & u == p1)
    out[i] <- x1[i]
  }
  # There are no values beyond the points, if those at the ends were missing
  if (missing) out[which(u < p0 | u > p1)] <- NA_real_
  vctrs::vec_chop(out, sizes = times)
}

# The points of a distribution as they are used by `approx()`: without missing
# values, sorted by probability, and with the mean value of tied probabilities
interp_points <- function(x, p) {
  ok <- !is.na(x) & !is.na(p)
  i <- order(p[ok])
  x <- x[ok][i]
  p <- p[ok][i]
  point <- match(p, unique(p))
  list(x = as.double(rowsum(x, point)) / tabulate(point), p = unique(p))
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
