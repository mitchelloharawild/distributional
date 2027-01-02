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
#'   **Probability density function (p.d.f)**: The slope of the linearly
#'   interpolated c.d.f, which is constant between the given values:
#'
#'   \deqn{
#'     f(t) = \frac{q_{i+1} - q_i}{x_{i+1} - x_i}
#'   }{
#'     f(t) = (q_{i+1} - q_i) / (x_{i+1} - x_i)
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
  deprecate_kde_args(...)
  grid_apply(x, "quantile", at, grid_dist_density, interp_density)
}

#' @export
quantile.dist_quantile <- function(x, p, ..., tail = "lower"){
  if(tail == "upper") p <- 1 - p
  grid_apply(x, "quantile", p, grid_dist_quantile, interp_quantile)
}

#' @export
cdf.dist_quantile <- function(x, q, ..., tail = "lower"){
  p <- grid_apply(x, "quantile", q, grid_dist_cdf, grid_interp)
  if (tail == "lower") p else 1 - p
}

#' @export
generate.dist_quantile <- function(x, times, ...){
  grid_apply(
    x, "quantile", as.integer(times), function(g, times) grid_dist_quantile(g, stats::runif(times)),
    interp_generate, .ptype = list()
  )
}

#' @export
mean.dist_quantile <- function(x, ...) {
  grid_apply(
    x, "quantile", NULL, function(g, at) grid_dist_moment(g, identity),
    function(x, p, at) grid_map(x, p, NULL, function(x, p, at) interp_mean(x, p))
  )
}

#' @export
covariance.dist_quantile <- function(x, ...) {
  grid_apply(
    x, "quantile", NULL, grid_dist_variance,
    function(x, p, at) grid_map(x, p, NULL, function(x, p, at) interp_variance(x, p))
  )
}

#' @export
support.dist_quantile <- function(x, ...) {
  grid_apply_support(x, "quantile")
}

#' @export
is_dist_continuous.dist_quantile <- function(x, ...) {
  # Repeated values are point masses, as are bounds with probability beyond them
  !vapply(x[["x"]], anyDuplicated, integer(1L)) & !grid_apply(
    x, "quantile", NULL, function(g, at) grid_dist_censored(g),
    function(x, p, at) logical(length(x)), .ptype = logical()
  )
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

# Repeated grids next to each other, as when many points are mapped over each
# distribution. Gives the position of the first of each run, and its length.
grid_runs <- function(x, y) {
  if (length(x) == 1L) return(list(first = 1L, size = 1L))
  id <- vctrs::vec_identify_runs(vctrs::new_data_frame(list(x = as.list(x), y = as.list(y))))
  list(first = which(!duplicated(id)), size = tabulate(id, attr(id, "n")))
}

# The interval of the `i`th sorted grid `at[[i]]` containing each of the values
# `v[[i]]`, as the position of its start in all of the grids together. This is
# the last one of any tied values, and is missing for values outside the grid.
# The search is all that needs to be done for each grid in turn, and
# `.bincode()` is quick for a single value.
grid_interval <- function(at, v) {
  size <- lengths(at)
  j <- .mapply(function(at, v) .bincode(v, at, FALSE, TRUE), list(at, v), NULL)
  as.integer(unlist(j, use.names = FALSE)) + rep(cumsum(size) - size, lengths(v))
}

# Linearly interpolate the `i`th grid of points (`x[[i]]`, `y[[i]]`) at `at[i]`
# (`at` has size `n` or 1). This gives the same values as
# `approx(x[[i]], y[[i]], at[i])$y`.
grid_interp <- function(x, y, at) {
  at <- vctrs::vec_recycle(as.double(at), length(x))
  runs <- grid_runs(x, y)
  grid_interp_each(x[runs$first], y[runs$first], at, runs$size)
}

# As above, where `at` has `times[i]` values for the `i`th grid
grid_interp_each <- function(x, y, at, times) {
  if (any(lengths(x) != lengths(y))) {
    abort("The values and probabilities of a distribution must be the same length.")
  }
  x <- as.list(x)
  y <- as.list(y)
  tied <- FALSE
  for (i in seq_along(x)) {
    if (anyNA(x[[i]]) || anyNA(y[[i]]) || is.unsorted(x[[i]], strictly = TRUE)) {
      points <- interp_points(x[[i]], y[[i]])
      x[[i]] <- points$x
      y[[i]] <- points$y
      tied <- tied || points$tied
    }
  }
  if (any(lengths(x) < 2L)) {
    abort("At least two different points are needed to interpolate a distribution.")
  }
  if (tied) warn("Using the mean of tied points to interpolate a distribution.")

  j <- grid_interval(x, vctrs::vec_chop(at, sizes = times))
  x <- as.double(unlist(x, use.names = FALSE))
  y <- as.double(unlist(y, use.names = FALSE))
  x0 <- x[j]
  x1 <- x[j + 1L]
  y0 <- y[j]
  y1 <- y[j + 1L]
  out <- y0 + (y1 - y0) * ((at - x0) / (x1 - x0))
  # The points themselves are exact, including next to an infinite value
  if (anyNA(out)) {
    i <- which(is.nan(out) & at == x0)
    out[i] <- y0[i]
  }
  i <- which(at == x1)
  out[i] <- y1[i]
  out
}

# The points of a grid as they are used by `approx()`: without missing values,
# sorted by `x`, and with the mean `y` of tied values
interp_points <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  i <- order(x[ok])
  x <- x[ok][i]
  y <- y[ok][i]
  at <- unique(x)
  point <- match(x, at)
  list(
    x = at, y = as.double(rowsum(y, point)) / tabulate(point, length(at)),
    tied = length(at) < length(x)
  )
}

# Core computations shared by dist_quantile() and dist_cdf(), which both
# describe a distribution by the values `x` at the cumulative probabilities `p`.
# Linear interpolation between the given points is its own inverse, so the same
# computations describe both parameterisations.

# The density was a kernel density estimate, with `...` passed to
# `stats::density()`. Other arguments aren't checked, as they may be for another
# distribution (such as the `n` of `dist_convolved()` in a mixture).
deprecate_kde_args <- function(...) {
  if (any(...names() %in% c("bw", "adjust", "kernel", "window", "width", "weights"))) {
    lifecycle::deprecate_warn(
      when = "1.0.0",
      what = I("Using kernel density arguments (such as `bw`) in `density()` of `dist_cdf()` and `dist_quantile()`"),
      details = "They are ignored, as the density is now exact. Use `dist_sample()` or `dist_density()` for a smooth density.",
      # The arguments come from the user, through the `density()` generic
      user_env = rlang::global_env()
    )
  }
}

# The densities at `at` (of size `n` or 1) paired with each distribution, where
# `x` and `p` are lists with the grids of each distribution. This is the slope of
# the interpolated CDF, from the interval starting at any point of the grid
# (except for the last).
interp_density <- function(x, p, at) {
  at <- vctrs::vec_recycle(as.double(at), length(x))
  runs <- grid_runs(x, p)
  x <- as.list(x[runs$first])
  p <- as.list(p[runs$first])
  if (any(lengths(x) != lengths(p))) {
    abort("The values and probabilities of a distribution must be the same length.")
  }
  # Without missing or repeated points, and sorted. Points with the same value
  # and different probabilities are kept, as these are point masses.
  for (i in seq_along(x)) {
    if (anyNA(x[[i]]) || anyNA(p[[i]]) || is.unsorted(x[[i]], strictly = TRUE)) {
      points <- unique(cbind(x[[i]], p[[i]]))
      points <- points[!is.na(points[, 1L]) & !is.na(points[, 2L]), , drop = FALSE]
      points <- points[order(points[, 1L], points[, 2L]), , drop = FALSE]
      x[[i]] <- points[, 1L]
      p[[i]] <- points[, 2L]
    }
  }
  size <- lengths(x)
  if (any(size < 2L)) {
    abort("At least two different points are needed to interpolate a distribution.")
  }

  j <- grid_interval(x, vctrs::vec_chop(at, sizes = runs$size))
  x <- as.double(unlist(x, use.names = FALSE))
  p <- as.double(unlist(p, use.names = FALSE))
  out <- pmax((p[j + 1L] - p[j]) / (x[j + 1L] - x[j]), 0)
  # The density is infinite at point masses, and zero beyond the grid
  mass <- c(FALSE, x[-1L] == x[-length(x)])[seq_along(x)]
  mass[cumsum(size) - size + 1L] <- FALSE
  out[which(mass[j] & at == x[j])] <- Inf
  out[is.na(j) & !is.na(at)] <- 0
  out
}

# The quantiles `at` (of size `n` or 1) paired with each distribution, where `x`
# and `p` are lists with the grids of each distribution
interp_quantile <- function(x, p, at) {
  at <- vctrs::vec_recycle(as.double(at), length(x))
  runs <- grid_runs(x, p)
  x <- x[runs$first]
  p <- p[runs$first]
  # Snap probabilities within rounding error of the grid's limits to them
  for (lim in list(vapply(p, min, double(1L), na.rm = TRUE), vapply(p, max, double(1L), na.rm = TRUE))) {
    lim <- rep(lim, runs$size)
    near_lim <- which(abs(at - lim) < 1e-12)
    at[near_lim] <- lim[near_lim]
  }
  out <- grid_interp_each(p, x, at, runs$size)
  # Use the first value given for a tied probability
  tied <- which(vapply(p, anyDuplicated, integer(1L)) > 0L)
  for (i in tied) {
    pos <- seq.int(runs$first[i], length.out = runs$size[i])
    value <- x[[i]][match(at[pos], p[[i]], incomparables = NA)]
    out[pos] <- ifelse(is.na(value), out[pos], value)
  }
  out
}

# Generate `times[i]` draws from the `i`th distribution, where `x` and `p` are
# lists with the grids of each distribution
interp_generate <- function(x, p, times) {
  times <- vctrs::vec_recycle(times, length(x))
  id <- rep(seq_along(x), times)
  lo <- vapply(p, min, numeric(1L))
  hi <- vapply(p, max, numeric(1L))
  u <- stats::runif(length(id), lo[id], hi[id])
  vctrs::vec_chop(grid_interp_each(p, x, u, times), sizes = times)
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
