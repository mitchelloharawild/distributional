#' The Asymmetric Laplace distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The asymmetric Laplace distribution generalises [dist_laplace()] with a
#' parameter `kappa` which lets the left and right tails decay at different
#' rates. It is used in quantile regression, and for skewed data with heavier
#' tails than the normal distribution.
#'
#' @param location The location parameter, which is the mode of the
#'   distribution.
#' @param scale The positive scale parameter.
#' @param kappa The positive asymmetry parameter. The distribution is skewed to
#'   the right when `kappa < 1`, skewed to the left when `kappa > 1`, and
#'   symmetric when `kappa = 1`.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_asymmetric_laplace")`
#'
#'   In the following, let \eqn{X} be an asymmetric Laplace random variable
#'   with location `location` = \eqn{\mu}, scale `scale` = \eqn{\lambda} and
#'   asymmetry `kappa` = \eqn{\kappa}. The right tail decays at the rate
#'   \eqn{a = \sqrt{2}\kappa/\lambda}{a = sqrt(2) kappa / lambda}, and the left
#'   tail at the rate
#'   \eqn{b = \sqrt{2}/(\kappa\lambda)}{b = sqrt(2) / (kappa lambda)}.
#'
#'   **Support**: \eqn{R}, the set of all real numbers
#'
#'   **Mean**: \eqn{\mu + 1/a - 1/b}
#'
#'   **Variance**: \eqn{1/a^2 + 1/b^2}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{ab}{a + b} \begin{cases}
#'       \exp\left(-a(x - \mu)\right) & \text{if } x \geq \mu \\
#'       \exp\left(b(x - \mu)\right) & \text{if } x < \mu
#'     \end{cases}
#'   }{
#'     f(x) = a b / (a + b) * exp(-a (x - mu)) if x >= mu,
#'            a b / (a + b) * exp(b (x - mu)) if x < mu
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \begin{cases}
#'       1 - \frac{1}{1 + \kappa^2}\exp\left(-a(x - \mu)\right) & \text{if } x \geq \mu \\
#'       \frac{\kappa^2}{1 + \kappa^2}\exp\left(b(x - \mu)\right) & \text{if } x < \mu
#'     \end{cases}
#'   }{
#'     F(x) = 1 - 1 / (1 + kappa^2) * exp(-a (x - mu)) if x >= mu,
#'            kappa^2 / (1 + kappa^2) * exp(b (x - mu)) if x < mu
#'   }
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{2(1 - \kappa^6)}{(1 + \kappa^4)^{3/2}}
#'   }{
#'     2 (1 - kappa^6) / (1 + kappa^4)^(3/2)
#'   }
#'
#'   **Excess kurtosis**:
#'
#'   \deqn{
#'     \frac{6(1 + \kappa^8)}{(1 + \kappa^4)^2}
#'   }{
#'     6 (1 + kappa^8) / (1 + kappa^4)^2
#'   }
#'
#'   **Other parameterisations**: `dist_asymmetric_laplace(mu, lambda, 1)` is
#'   the same distribution as `dist_laplace(mu, lambda / sqrt(2))`. In quantile
#'   regression the location is the \eqn{\tau} quantile of the distribution,
#'   where \eqn{\tau = \kappa^2 / (1 + \kappa^2)}, so use
#'   `kappa = sqrt(tau / (1 - tau))`.
#'
#' @references
#'   Kotz, S., Kozubowski, T. J., and Podgorski, K. (2001).
#'   *The Laplace Distribution and Generalizations*. Birkhauser.
#'
#' @seealso [dist_laplace()]
#'
#' @examples
#' dist <- dist_asymmetric_laplace(location = 0, scale = 1, kappa = c(0.5, 1, 2))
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
#' @name dist_asymmetric_laplace
#' @export
dist_asymmetric_laplace <- function(location, scale, kappa) {
  location <- vec_cast(location, double())
  scale <- vec_cast(scale, double())
  kappa <- vec_cast(kappa, double())
  if (any(scale <= 0, na.rm = TRUE)) {
    abort("The scale parameter of an asymmetric Laplace distribution must be positive.")
  }
  if (any(kappa <= 0, na.rm = TRUE)) {
    abort("The kappa parameter of an asymmetric Laplace distribution must be positive.")
  }
  new_dist(location = location, scale = scale, kappa = kappa, class = "dist_asymmetric_laplace")
}

#' @export
format.dist_asymmetric_laplace <- function(x, digits = 2, ...) {
  sprintf(
    "ALaplace(%s, %s, %s)",
    format(x[["location"]], digits = digits, ...),
    format(x[["scale"]], digits = digits, ...),
    format(x[["kappa"]], digits = digits, ...)
  )
}

#' @export
density.dist_asymmetric_laplace <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_asymmetric_laplace <- function(x, at, ...) {
  scale <- x[["scale"]]
  kappa <- x[["kappa"]]
  z <- sqrt(2) * (at - x[["location"]]) / scale
  log(sqrt(2) / scale / (kappa + 1 / kappa)) - ifelse(z >= 0, kappa, -1 / kappa) * z
}

#' @export
quantile.dist_asymmetric_laplace <- function(x, p, ..., tail = "lower") {
  scale <- x[["scale"]] / sqrt(2)
  kappa <- x[["kappa"]]
  p_lower <- if (tail == "lower") p else 1 - p
  p_upper <- if (tail == "lower") 1 - p else p
  at_location <- kappa^2 / (1 + kappa^2)
  x[["location"]] + scale * ifelse(
    p_lower <= at_location,
    kappa * log(p_lower / at_location),
    -log(p_upper * (1 + kappa^2)) / kappa
  )
}

#' @export
cdf.dist_asymmetric_laplace <- function(x, q, ..., tail = "lower") {
  kappa <- x[["kappa"]]
  z <- sqrt(2) * (q - x[["location"]]) / x[["scale"]]
  # The probability of the tail on the same side of the location as `q`
  p <- ifelse(
    z >= 0,
    exp(-kappa * z) / (1 + kappa^2),
    exp(z / kappa) / (1 + 1 / kappa^2)
  )
  ifelse((z >= 0) == (tail == "upper"), p, 1 - p)
}

#' @export
generate.dist_asymmetric_laplace <- function(x, times, ...) {
  # The difference of two exponentials, one for each tail
  scale <- rep(x[["scale"]], times) / sqrt(2)
  kappa <- rep(x[["kappa"]], times)
  n <- sum(times)
  draws <- rep(x[["location"]], times) +
    scale * (stats::rexp(n) / kappa - stats::rexp(n) * kappa)
  vec_chop(draws, sizes = times)
}

#' @export
support.dist_asymmetric_laplace <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(-Inf, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

#' @export
mean.dist_asymmetric_laplace <- function(x, ...) {
  x[["location"]] + x[["scale"]] / sqrt(2) * (1 / x[["kappa"]] - x[["kappa"]])
}

#' @export
covariance.dist_asymmetric_laplace <- function(x, ...) {
  x[["scale"]]^2 / 2 * (1 / x[["kappa"]]^2 + x[["kappa"]]^2)
}

#' @export
skewness.dist_asymmetric_laplace <- function(x, ...) {
  kappa <- x[["kappa"]]
  2 * (1 - kappa^6) / (1 + kappa^4)^1.5
}

#' @export
kurtosis.dist_asymmetric_laplace <- function(x, ...) {
  kappa <- x[["kappa"]]
  6 * (1 + kappa^8) / (1 + kappa^4)^2
}

#' @export
is_dist_symmetric.dist_asymmetric_laplace <- function(x, ...) {
  x[["kappa"]] == 1
}
