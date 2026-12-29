#' Density distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The density distribution is a non-parametric distribution defined by the
#' values of its probability density function at a set of points. This is
#' useful for representing a distribution which is known only through its
#' density, such as a kernel density estimate, a posterior evaluated over a
#' grid, or a density obtained numerically.
#'
#' The density is linearly interpolated between the given values, and is zero
#' beyond them. All other properties of the distribution are computed exactly
#' from that interpolation.
#'
#' @param x A list of values
#' @param density A list of density values at `x`
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_density")`
#'
#'   In the following, let \eqn{X} be a random variable with density
#'   \eqn{f_1, f_2, \ldots, f_n} given at the values
#'   \eqn{x_1 < x_2 < \cdots < x_n}. Write \eqn{w_i = x_{i+1} - x_i} for the
#'   width of the \eqn{i}th interval, and
#'   \eqn{s_i = (f_{i+1} - f_i) / w_i} for the slope of the density over it.
#'
#'   **Support**: \eqn{[x_1, x_n]}
#'
#'   **Probability density function (p.d.f)**: Linear interpolation of the
#'   given values, standardised to integrate to one:
#'
#'   \deqn{
#'     f(t) = f_i + (t - x_i) s_i \quad \text{for } x_i \le t \le x_{i+1}
#'   }{
#'     f(t) = f_i + (t - x_i) s_i for x_i <= t <= x_{i+1}
#'   }
#'
#'   and \eqn{f(t) = 0} for \eqn{t < x_1} or \eqn{t > x_n}.
#'
#'   **Cumulative distribution function (c.d.f)**: The exact integral of the
#'   interpolated density, which is piecewise quadratic. With
#'   \eqn{h = t - x_i} and \eqn{F_i = F(x_i)},
#'
#'   \deqn{
#'     F(t) = F_i + f_i h + \frac{s_i h^2}{2}
#'   }{
#'     F(t) = F_i + f_i h + s_i h^2 / 2
#'   }
#'
#'   **Quantile function**: The inverse of the above, obtained by solving the
#'   quadratic within the interval containing the requested probability.
#'
#'   **Mean**: Computed exactly from the interpolated density,
#'
#'   \deqn{
#'     E(X) = \sum_{i=1}^{n-1} \left[ x_i m_i + w_i^2 \left( \frac{f_i}{6} + \frac{f_{i+1}}{3} \right) \right]
#'   }{
#'     E(X) = sum(x_i m_i + w_i^2 (f_i/6 + f_{i+1}/3))
#'   }
#'
#'   where \eqn{m_i = w_i (f_i + f_{i+1}) / 2} is the probability of the
#'   \eqn{i}th interval.
#'
#'   **Variance**, **skewness**, and **excess kurtosis**: Computed 
#'   from the central moments \eqn{\mu_k = E[(X - E(X))^k]}.
#'   Writing \eqn{c_i = x_i - E(X)},
#'
#'   \deqn{
#'     \mu_2 = \sum_{i=1}^{n-1} \left[
#'       c_i^2 m_i + \frac{c_i w_i^2 (f_i + 2 f_{i+1})}{3} +
#'       \frac{w_i^3 (f_i + 3 f_{i+1})}{12}
#'     \right]
#'   }{
#'     \mu_2 = sum(c_i^2 m_i + c_i w_i^2 (f_i + 2 f_{i+1})/3 +
#'       w_i^3 (f_i + 3 f_{i+1})/12)
#'   }
#'
#'   \deqn{
#'     \mu_3 = \sum_{i=1}^{n-1} \left[
#'       c_i^3 m_i + \frac{c_i^2 w_i^2 (f_i + 2 f_{i+1})}{2} +
#'       \frac{c_i w_i^3 (f_i + 3 f_{i+1})}{4} +
#'       \frac{w_i^4 (f_i + 4 f_{i+1})}{20}
#'     \right]
#'   }{
#'     \mu_3 = sum(c_i^3 m_i + c_i^2 w_i^2 (f_i + 2 f_{i+1})/2 +
#'       c_i w_i^3 (f_i + 3 f_{i+1})/4 + w_i^4 (f_i + 4 f_{i+1})/20)
#'   }
#'
#'   \deqn{
#'     \mu_4 = \sum_{i=1}^{n-1} \left[
#'       c_i^4 m_i + \frac{2 c_i^3 w_i^2 (f_i + 2 f_{i+1})}{3} +
#'       \frac{c_i^2 w_i^3 (f_i + 3 f_{i+1})}{2} +
#'       \frac{c_i w_i^4 (f_i + 4 f_{i+1})}{5} +
#'       \frac{w_i^5 (f_i + 5 f_{i+1})}{30}
#'     \right]
#'   }{
#'     \mu_4 = sum(c_i^4 m_i + 2 c_i^3 w_i^2 (f_i + 2 f_{i+1})/3 +
#'       c_i^2 w_i^3 (f_i + 3 f_{i+1})/2 + c_i w_i^4 (f_i + 4 f_{i+1})/5 +
#'       w_i^5 (f_i + 5 f_{i+1})/30)
#'   }
#'
#'   Variance is \eqn{\mu_2}, skewness is \eqn{\mu_3 / \mu_2^{3/2}}, and
#'   excess kurtosis is \eqn{\mu_4 / \mu_2^2 - 3}.
#'
#' @seealso [dist_quantile()], [stats::density()]
#'
#' @examples
#' # A distribution given by its density over a grid
#' at <- seq(-4, 4, by = 0.01)
#' dist <- dist_density(list(at), list(dnorm(at)))
#'
#' dist
#' mean(dist)
#' variance(dist)
#' skewness(dist)
#' kurtosis(dist)
#' density(dist, 0)
#' cdf(dist, 1.96)
#' quantile(dist, 0.975)
#'
#' # The density needn't be standardised, it is scaled to integrate to one
#' dist_density(list(c(0, 1)), list(c(2, 2)))
#'
#' # A kernel density estimate
#' kd <- density(rnorm(100))
#' dist_density(list(kd$x), list(kd$y))
#'
#' @export
dist_density <- function(x, density){
  x <- as_list_of(x, .ptype = double())
  density <- as_list_of(density, .ptype = double())
  par <- vec_recycle_common(x = x, density = density)
  tab <- Map(validate_tabulated_density, par$x, par$density)
  new_dist(
    x = as_list_of(lapply(tab, `[[`, "x"), .ptype = double()),
    density = as_list_of(lapply(tab, `[[`, "density"), .ptype = double()),
    class = "dist_pdf"
  )
}

# Check a tabulated density, sorting it by `x` and standardising it to
# integrate to one. The density is linearly interpolated between the given
# values, so the trapezoidal rule gives its mass exactly.
validate_tabulated_density <- function(x, density) {
  if(length(x) != length(density)) {
    abort("The `x` and `density` values must be the same length.")
  }
  if(length(x) < 2L) {
    abort("At least two values are needed to define a density.")
  }
  if(anyNA(x) || anyNA(density)) {
    abort("The `x` and `density` values must not be missing.")
  }
  if(any(density < 0)) {
    abort("The `density` values must not be negative.")
  }
  if(is.unsorted(x)) {
    i <- order(x)
    x <- x[i]
    density <- density[i]
  }
  if(anyDuplicated(x)) {
    abort("The `x` values must not contain duplicates.")
  }

  n <- length(x)
  total <- sum(diff(x) * (density[-1L] + density[-n]) / 2)
  if(total <= 0) {
    abort("The `density` values must not all be zero.")
  }
  if(abs(total - 1) > 0.01) {
    warn(sprintf(
      "The density integrates to %s, standardising it to integrate to 1.",
      format(total, digits = 3)
    ))
  }

  list(x = x, density = density / total)
}

# Interval widths, probabilities, and the cumulative distribution at the values
# of a tabulated density. The density is linearly interpolated between the
# values, so each interval's probability is exactly the area of a trapezoid.
density_intervals <- function(at, f) {
  n <- length(at)
  w <- diff(at)
  prob <- w * (f[-1L] + f[-n]) / 2
  list(x = at, f = f, w = w, slope = diff(f) / w, cdf = c(0, cumsum(prob)))
}

#' @export
format.dist_pdf <- function(x, ...){
  sprintf("density[%s]", lengths(vctrs::field(x, "x")))
}

# The intervals of the tabulated densities of many distributions, as in
# `density_intervals()`. The values of all distributions are together, except
# for `cdf` which is a list, and `last` is the position of each one's last value.
# The width `w` from the last value of a distribution isn't used.
pdf_intervals <- function(at, f) {
  size <- lengths(at)
  last <- cumsum(size)
  at <- as.double(unlist(at, use.names = FALSE))
  f <- as.double(unlist(f, use.names = FALSE))
  w <- diff(at)
  prob <- c(0, w * (f[-1L] + f[-length(f)]) / 2)[seq_along(at)]
  prob[last - size + 1L] <- 0
  cdf <- lapply(vctrs::vec_chop(prob, sizes = size), cumsum)
  list(x = at, f = f, w = w, cdf = cdf, last = last)
}

#' @export
density.dist_pdf <- function(x, at, ...){
  at <- vctrs::vec_recycle(as.double(at), vctrs::vec_size(x))
  out <- grid_interp(vctrs::field(x, "x"), vctrs::field(x, "density"), at)
  # The density is zero beyond the tabulated values
  out[is.na(out) & !is.na(at)] <- 0
  out
}

#' @export
cdf.dist_pdf <- function(x, q, ..., tail = "lower"){
  q <- vctrs::vec_recycle(as.double(q), vctrs::vec_size(x))
  at <- vctrs::field(x, "x")
  f <- vctrs::field(x, "density")
  runs <- grid_runs(at, f)
  at <- as.list(at[runs$first])
  d <- pdf_intervals(at, f[runs$first])
  j <- grid_interval(at, vctrs::vec_chop(q, sizes = runs$size))

  # Integrate the linear density from the start of the interval containing `q`
  h <- q - d$x[j]
  slope <- (d$f[j + 1L] - d$f[j]) / d$w[j]
  out <- as.double(unlist(d$cdf, use.names = FALSE))[j] + d$f[j] * h + slope * h^2 / 2
  out <- pmin(pmax(out, 0), 1)
  last <- rep(d$last, runs$size)
  out[is.na(j) & !is.na(q)] <- 0
  out[which(q >= d$x[last])] <- 1
  if (tail == "lower") out else 1 - out
}

#' @export
quantile.dist_pdf <- function(x, p, ..., tail = "lower"){
  if(tail == "upper") p <- 1 - p
  p <- vctrs::vec_recycle(as.double(p), vctrs::vec_size(x))
  at <- vctrs::field(x, "x")
  f <- vctrs::field(x, "density")
  runs <- grid_runs(at, f)
  pdf_quantile(at[runs$first], f[runs$first], p, runs$size)
}

# The quantiles of the `i`th density at `times[i]` of the probabilities `p`
pdf_quantile <- function(at, f, p, times) {
  d <- pdf_intervals(at, f)
  last <- rep(d$last, times)

  # Interval containing each probability. Intervals of zero probability are
  # skipped, as the search matches the last of any tied values. Rounding error
  # can give a total probability just below `p`.
  j <- grid_interval(d$cdf, vctrs::vec_chop(p, sizes = times))
  beyond <- which(is.na(j) & p >= 0 & p <= 1)
  j[beyond] <- last[beyond] - 1L

  # Solve target = f*h + slope*h^2/2 for the width h from the start of the
  # interval, in the form which is stable as the slope approaches zero (where
  # the solution is target/f).
  target <- p - as.double(unlist(d$cdf, use.names = FALSE))[j]
  f <- d$f[j]
  slope <- (d$f[j + 1L] - f) / d$w[j]
  denom <- f + sqrt(pmax(f^2 + 2 * slope * target, 0))
  h <- ifelse(denom > 0, 2 * target / denom, 0)
  out <- pmin(d$x[j] + h, d$x[last])

  # Probabilities outside [0,1] have no quantile
  out[which(p < 0 | p > 1)] <- NaN
  out
}

#' @export
generate.dist_pdf <- function(x, times, ...){
  times <- vctrs::vec_recycle(times, vctrs::vec_size(x))
  # Inverse transform sampling
  u <- stats::runif(sum(times))
  draws <- pdf_quantile(vctrs::field(x, "x"), vctrs::field(x, "density"), u, times)
  vctrs::vec_chop(draws, sizes = times)
}

# The mean and central moments E((X-mean)^2), ..., E((X-mean)^order) of a
# piecewise linear density, computed together in one pass up to the
# requested `order`. Using central moments for numerical stability.
density_moments <- function(x, f, order = 4L) {
  d <- density_intervals(x, f)
  n <- length(d$x)
  x1 <- d$x[-n]
  w <- d$w
  f1 <- d$f[-n]
  f2 <- d$f[-1L]
  m0 <- diff(d$cdf)

  a1 <- w^2 * (f1 + 2 * f2)
  mean <- sum(x1 * m0 + a1 / 6)
  if (order < 2L) {
    return(list(mean = mean))
  }

  xc <- x1 - mean
  a2 <- w^3 * (f1 + 3 * f2)
  m2 <- sum(xc^2 * m0 + xc * a1 / 3 + a2 / 12)
  if (order < 3L) {
    return(list(mean = mean, m2 = m2))
  }

  a3 <- w^4 * (f1 + 4 * f2)
  m3 <- sum(xc^3 * m0 + xc^2 * a1 / 2 + xc * a2 / 4 + a3 / 20)
  if (order < 4L) {
    return(list(mean = mean, m2 = m2, m3 = m3))
  }

  a4 <- w^5 * (f1 + 5 * f2)
  m4 <- sum(
    xc^4 * m0 + 2 * xc^3 * a1 / 3 + xc^2 * a2 / 2 + xc * a3 / 5 + a4 / 30
  )
  list(mean = mean, m2 = m2, m3 = m3, m4 = m4)
}

#' @export
mean.dist_pdf <- function(x, ...) {
  grid_map(vctrs::field(x, "x"), vctrs::field(x, "density"), NULL, function(x, f, at) density_moments(x, f, order = 1L)$mean)
}

#' @export
covariance.dist_pdf <- function(x, ...) {
  grid_map(vctrs::field(x, "x"), vctrs::field(x, "density"), NULL, function(x, f, at) density_moments(x, f, order = 2L)$m2)
}

#' @export
skewness.dist_pdf <- function(x, ...) {
  grid_map(vctrs::field(x, "x"), vctrs::field(x, "density"), NULL, function(x, f, at) {
    m <- density_moments(x, f, order = 3L)
    m$m3 / m$m2^1.5
  })
}

#' @export
kurtosis.dist_pdf <- function(x, ...) {
  grid_map(vctrs::field(x, "x"), vctrs::field(x, "density"), NULL, function(x, f, at) {
    m <- density_moments(x, f, order = 4L)
    m$m4 / m$m2^2 - 3
  })
}

#' @export
support.dist_pdf <- function(x, ...) {
  new_support_region(
    rep_len(list(double()), length(vctrs::field(x, "x"))),
    lapply(vctrs::field(x, "x"), range),
    lapply(vctrs::field(x, "density"), function(f) !near(f[c(1L, length(f))], 0))
  )
}
