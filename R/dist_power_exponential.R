#' The Power Exponential distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The power exponential distribution, also known as the generalised normal
#' distribution or the generalised error distribution (GED), is a symmetric
#' distribution with a parameter `kappa` that controls the weight of its tails.
#' It includes the Laplace distribution (`kappa = 1`) and the normal
#' distribution (`kappa = 2`), and approaches a uniform distribution as `kappa`
#' increases.
#'
#' @param mu The location parameter (mean) of the distribution.
#' @param sigma The positive scale parameter of the distribution. This is the
#'   standard deviation only when `kappa = 2`.
#' @param kappa The positive shape parameter of the distribution. Smaller
#'   values give heavier tails.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_power_exponential")`
#'
#'   In the following, let \eqn{X} be a power exponential random variable with
#'   location `mu` = \eqn{\mu}, scale `sigma` = \eqn{\sigma} and shape `kappa` =
#'   \eqn{\kappa}.
#'
#'   **Support**: \eqn{R}, the set of all real numbers
#'
#'   **Mean**: \eqn{\mu}
#'
#'   **Variance**:
#'
#'   \deqn{
#'     \sigma^2 \kappa^{2/\kappa} \frac{\Gamma(3/\kappa)}{\Gamma(1/\kappa)}
#'   }{
#'     sigma^2 kappa^(2/kappa) Gamma(3/kappa) / Gamma(1/kappa)
#'   }
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{1}{2\sigma\kappa^{1/\kappa}\Gamma(1 + 1/\kappa)}
#'       \exp\left(-\frac{1}{\kappa}\left|\frac{x - \mu}{\sigma}\right|^\kappa\right)
#'   }{
#'     f(x) = exp(-|(x - mu) / sigma|^kappa / kappa) /
#'       (2 sigma kappa^(1/kappa) Gamma(1 + 1/kappa))
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \frac{1}{2} + \frac{\textrm{sign}(x - \mu)}{2}
#'       P\left(\frac{1}{\kappa}, \frac{1}{\kappa}\left|\frac{x - \mu}{\sigma}\right|^\kappa\right)
#'   }{
#'     F(x) = 1/2 + sign(x - mu) / 2 * P(1/kappa, |(x - mu) / sigma|^kappa / kappa)
#'   }
#'
#'   where \eqn{P(a, x)} is the regularised lower incomplete gamma function (see
#'   [stats::pgamma()]).
#'
#'   **Skewness**: 0
#'
#'   **Excess kurtosis**:
#'
#'   \deqn{
#'     \frac{\Gamma(5/\kappa)\Gamma(1/\kappa)}{\Gamma(3/\kappa)^2} - 3
#'   }{
#'     Gamma(5/kappa) Gamma(1/kappa) / Gamma(3/kappa)^2 - 3
#'   }
#'
#' @references
#'   Box, G. E. P., and Tiao, G. C. (1973).
#'   *Bayesian Inference in Statistical Analysis*. Addison-Wesley.
#'
#' @seealso [dist_normal()], [dist_laplace()]
#'
#' @examples
#' dist <- dist_power_exponential(mu = 0, sigma = 1, kappa = c(1, 2, 4))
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
#' @name dist_power_exponential
#' @export
dist_power_exponential <- function(mu, sigma, kappa) {
  mu <- vec_cast(mu, double())
  sigma <- vec_cast(sigma, double())
  kappa <- vec_cast(kappa, double())
  if (any(sigma <= 0, na.rm = TRUE)) {
    abort("The scale parameter of a power exponential distribution must be positive.")
  }
  if (any(kappa <= 0, na.rm = TRUE)) {
    abort("The shape parameter of a power exponential distribution must be positive.")
  }
  new_dist(mu = mu, sigma = sigma, kappa = kappa, class = "dist_power_exponential")
}

#' @export
format.dist_power_exponential <- function(x, digits = 2, ...) {
  sprintf(
    "PE(%s, %s, %s)",
    format(x[["mu"]], digits = digits, ...),
    format(x[["sigma"]], digits = digits, ...),
    format(x[["kappa"]], digits = digits, ...)
  )
}

#' @export
density.dist_power_exponential <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_power_exponential <- function(x, at, ...) {
  sigma <- x[["sigma"]]
  kappa <- x[["kappa"]]
  z <- abs(at - x[["mu"]]) / sigma
  -z^kappa / kappa - log(2 * sigma) - log(kappa) / kappa - lgamma(1 + 1 / kappa)
}

#' @export
quantile.dist_power_exponential <- function(x, p, ..., tail = "lower") {
  kappa <- x[["kappa"]]
  s <- if (tail == "lower") 1 else -1
  # Twice the probability of the tail on the same side of the mean
  g <- stats::qgamma(2 * pmin(p, 1 - p), 1 / kappa, lower.tail = FALSE)
  x[["mu"]] + s * sign(p - 0.5) * x[["sigma"]] * (kappa * g)^(1 / kappa)
}

#' @export
cdf.dist_power_exponential <- function(x, q, ..., tail = "lower") {
  kappa <- x[["kappa"]]
  z <- (q - x[["mu"]]) / x[["sigma"]]
  # The probability of the tail on the same side of the mean as `q`
  p <- stats::pgamma(abs(z)^kappa / kappa, 1 / kappa, lower.tail = FALSE) / 2
  ifelse((z >= 0) == (tail == "upper"), p, 1 - p)
}

#' @export
generate.dist_power_exponential <- function(x, times, ...) {
  n <- sum(times)
  kappa <- rep(x[["kappa"]], times)
  z <- (kappa * stats::rgamma(n, 1 / kappa))^(1 / kappa)
  s <- sample(c(-1, 1), n, replace = TRUE)
  vec_chop(rep(x[["mu"]], times) + rep(x[["sigma"]], times) * s * z, sizes = times)
}

#' @export
support.dist_power_exponential <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(-Inf, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

#' @export
mean.dist_power_exponential <- function(x, ...) {
  x[["mu"]]
}

#' @export
covariance.dist_power_exponential <- function(x, ...) {
  kappa <- x[["kappa"]]
  x[["sigma"]]^2 * exp(2 * log(kappa) / kappa + lgamma(3 / kappa) - lgamma(1 / kappa))
}

#' @export
skewness.dist_power_exponential <- function(x, ...) rep_len(0, vec_size(x))

#' @export
kurtosis.dist_power_exponential <- function(x, ...) {
  kappa <- x[["kappa"]]
  exp(lgamma(5 / kappa) + lgamma(1 / kappa) - 2 * lgamma(3 / kappa)) - 3
}

#' @export
is_dist_symmetric.dist_power_exponential <- function(x, ...) rep_len(TRUE, vec_size(x))
