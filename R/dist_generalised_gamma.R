#' The generalised Gamma distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The generalised Gamma distribution is the distribution of a power of a Gamma
#' random variable. It is a flexible distribution for positive data such as
#' survival times, which includes the Gamma, Weibull, exponential, half-normal,
#' Rayleigh, Maxwell and chi distributions as special cases.
#'
#' @param shape1 The positive shape parameter of the underlying Gamma
#'   distribution.
#' @param shape2 The positive power parameter. Larger values give lighter upper
#'   tails.
#' @param scale The positive scale parameter.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_generalised_gamma")`
#'
#'   In the following, let \eqn{X} be a generalised Gamma random variable with
#'   parameters `shape1` = \eqn{\alpha}, `shape2` = \eqn{\tau} and `scale` =
#'   \eqn{\theta}. This is the parameterisation of Stacy (1962), where
#'   \eqn{(X/\theta)^\tau} has a Gamma distribution with shape \eqn{\alpha} and
#'   rate 1.
#'
#'   **Support**: \eqn{(0, \infty)}{(0, Inf)}
#'
#'   **Raw moments**:
#'
#'   \deqn{
#'     E(X^k) = \theta^k \frac{\Gamma(\alpha + k/\tau)}{\Gamma(\alpha)}
#'   }{
#'     E(X^k) = theta^k Gamma(alpha + k / tau) / Gamma(alpha)
#'   }
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{\tau}{\theta\Gamma(\alpha)} \left(\frac{x}{\theta}\right)^{\alpha\tau - 1}
#'       \exp\left(-\left(\frac{x}{\theta}\right)^\tau\right)
#'   }{
#'     f(x) = tau / (theta Gamma(alpha)) (x / theta)^(alpha tau - 1) exp(-(x / theta)^tau)
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = P\left(\alpha, \left(\frac{x}{\theta}\right)^\tau\right)
#'   }{
#'     F(x) = P(alpha, (x / theta)^tau)
#'   }
#'
#'   where \eqn{P(a, x)} is the regularised lower incomplete gamma function (see
#'   [stats::pgamma()]).
#'
#'   **Special cases**:
#'
#'   | Distribution | shape1 | shape2 | scale |
#'   |---|---|---|---|
#'   | `dist_gamma(a, rate = 1 / s)` | `a` | 1 | `s` |
#'   | `dist_weibull(k, s)` | 1 | `k` | `s` |
#'   | Half-normal(sigma) | 1/2 | 2 | `sigma * sqrt(2)` |
#'   | Rayleigh(sigma) | 1 | 2 | `sigma * sqrt(2)` |
#'   | Maxwell(sigma) | 3/2 | 2 | `sigma * sqrt(2)` |
#'   | Chi(k) | `k / 2` | 2 | `sqrt(2)` |
#'
#' @references
#'   Stacy, E. W. (1962). A generalization of the gamma distribution.
#'   *The Annals of Mathematical Statistics*, 33(3), 1187-1192.
#'
#' @seealso [dist_gamma()], [dist_weibull()]
#'
#' @examples
#' dist <- dist_generalised_gamma(shape1 = c(1, 2, 0.5), shape2 = c(1, 1.5, 2), scale = 2)
#'
#' dist
#' mean(dist)
#' variance(dist)
#' skewness(dist)
#' kurtosis(dist)
#'
#' generate(dist, 10)
#'
#' density(dist, 2)
#' density(dist, 2, log = TRUE)
#'
#' cdf(dist, 4)
#'
#' quantile(dist, 0.7)
#'
#' @name dist_generalised_gamma
#' @export
dist_generalised_gamma <- function(shape1, shape2, scale = 1) {
  shape1 <- vec_cast(shape1, double())
  shape2 <- vec_cast(shape2, double())
  scale <- vec_cast(scale, double())
  if (any(shape1 <= 0, na.rm = TRUE)) {
    abort("The shape1 parameter of a generalised Gamma distribution must be positive.")
  }
  if (any(shape2 <= 0, na.rm = TRUE)) {
    abort("The shape2 parameter of a generalised Gamma distribution must be positive.")
  }
  if (any(scale <= 0, na.rm = TRUE)) {
    abort("The scale parameter of a generalised Gamma distribution must be positive.")
  }
  new_dist(s1 = shape1, s2 = shape2, scale = scale, class = "dist_generalised_gamma")
}

#' @export
format.dist_generalised_gamma <- function(x, digits = 2, ...) {
  sprintf(
    "GenGamma(%s, %s, %s)",
    format(x[["s1"]], digits = digits, ...),
    format(x[["s2"]], digits = digits, ...),
    format(x[["scale"]], digits = digits, ...)
  )
}

#' @export
density.dist_generalised_gamma <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_generalised_gamma <- function(x, at, ...) {
  at <- vec_recycle(at, vec_size(x))
  s1 <- x[["s1"]]
  s2 <- x[["s2"]]
  scale <- x[["scale"]]
  z <- log(pmax(at, 0) / scale)
  const <- log(s2 / scale) - lgamma(s1)
  # The power of x is 0 (rather than 0 * -Inf) when s1 * s2 = 1
  power <- ifelse(s1 * s2 == 1, 0, (s1 * s2 - 1) * z)
  out <- ifelse(z == Inf, -Inf, const + power - exp(s2 * z))
  ifelse(at < 0, -Inf, out)
}

#' @export
quantile.dist_generalised_gamma <- function(x, p, ..., tail = "lower") {
  x[["scale"]] * stats::qgamma(p, x[["s1"]], lower.tail = tail == "lower")^(1 / x[["s2"]])
}

#' @export
cdf.dist_generalised_gamma <- function(x, q, ..., tail = "lower") {
  stats::pgamma((pmax(q, 0) / x[["scale"]])^x[["s2"]], x[["s1"]], lower.tail = tail == "lower")
}

#' @export
log_cdf.dist_generalised_gamma <- function(x, q, ..., tail = "lower") {
  stats::pgamma((pmax(q, 0) / x[["scale"]])^x[["s2"]], x[["s1"]], lower.tail = tail == "lower", log.p = TRUE)
}

#' @export
generate.dist_generalised_gamma <- function(x, times, ...) {
  g <- stats::rgamma(sum(times), rep(x[["s1"]], times))
  vec_chop(rep(x[["scale"]], times) * g^rep(1 / x[["s2"]], times), sizes = times)
}

#' @export
support.dist_generalised_gamma <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(0, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

# The ratio E(X^k) / E(X)^k of a generalised Gamma distribution
gengamma_moment_ratio <- function(k, s1, s2) {
  exp(lgamma(s1 + k / s2) + (k - 1) * lgamma(s1) - k * lgamma(s1 + 1 / s2))
}

#' @export
mean.dist_generalised_gamma <- function(x, ...) {
  s1 <- x[["s1"]]
  x[["scale"]] * exp(lgamma(s1 + 1 / x[["s2"]]) - lgamma(s1))
}

#' @export
covariance.dist_generalised_gamma <- function(x, ...) {
  mean(x)^2 * (gengamma_moment_ratio(2, x[["s1"]], x[["s2"]]) - 1)
}

#' @export
skewness.dist_generalised_gamma <- function(x, ...) {
  r <- lapply(1:3, gengamma_moment_ratio, x[["s1"]], x[["s2"]])
  (r[[3]] - 3 * r[[2]] + 2) / (r[[2]] - 1)^1.5
}

#' @export
kurtosis.dist_generalised_gamma <- function(x, ...) {
  r <- lapply(1:4, gengamma_moment_ratio, x[["s1"]], x[["s2"]])
  (r[[4]] - 4 * r[[3]] + 6 * r[[2]] - 3) / (r[[2]] - 1)^2 - 3
}
