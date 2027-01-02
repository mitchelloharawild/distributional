#' The skew normal distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The skew normal distribution generalises the normal distribution with a
#' parameter `alpha` for skewness. It suits data and forecast errors that are
#' mildly asymmetric, without heavy tails. See [dist_skew_t()] for heavier
#' tails.
#'
#' @param xi The location parameter. This is not the mean, unless `alpha = 0`.
#' @param omega The positive scale parameter. This is not the standard
#'   deviation, unless `alpha = 0`.
#' @param alpha The slant parameter. The distribution is skewed to the right when
#'   `alpha > 0`, skewed to the left when `alpha < 0`, and is the normal
#'   distribution when `alpha = 0`.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_skew_normal")`
#'
#'   In the following, let \eqn{X} be a skew normal random variable with location
#'   `xi` = \eqn{\xi}, scale `omega` = \eqn{\omega} and slant `alpha` =
#'   \eqn{\alpha}. Let \eqn{\delta = \alpha / \sqrt{1 + \alpha^2}}{delta = alpha / sqrt(1 + alpha^2)}
#'   and \eqn{\mu_z = \delta\sqrt{2/\pi}}{mu_z = delta sqrt(2 / pi)}.
#'
#'   **Support**: \eqn{R}, the set of all real numbers
#'
#'   **Mean**: \eqn{\xi + \omega\mu_z}
#'
#'   **Variance**: \eqn{\omega^2(1 - \mu_z^2)}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{2}{\omega} \phi\left(\frac{x - \xi}{\omega}\right)
#'       \Phi\left(\alpha\frac{x - \xi}{\omega}\right)
#'   }{
#'     f(x) = 2 / omega * phi((x - xi) / omega) * Phi(alpha (x - xi) / omega)
#'   }
#'
#'   where \eqn{\phi} and \eqn{\Phi} are the density and c.d.f. of the standard
#'   normal distribution.
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \Phi\left(\frac{x - \xi}{\omega}\right) -
#'       2 T\left(\frac{x - \xi}{\omega}, \alpha\right)
#'   }{
#'     F(x) = Phi((x - xi) / omega) - 2 T((x - xi) / omega, alpha)
#'   }
#'
#'   where \eqn{T} is Owen's T function. It is computed by numerical integration,
#'   and `quantile()` by inverting it.
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{4 - \pi}{2} \frac{\mu_z^3}{(1 - \mu_z^2)^{3/2}}
#'   }{
#'     (4 - pi) / 2 * mu_z^3 / (1 - mu_z^2)^(3/2)
#'   }
#'
#'   which is always between -0.9953 and 0.9953.
#'
#'   **Excess kurtosis**:
#'
#'   \deqn{
#'     2(\pi - 3) \frac{\mu_z^4}{(1 - \mu_z^2)^2}
#'   }{
#'     2 (pi - 3) mu_z^4 / (1 - mu_z^2)^2
#'   }
#'
#'   Adding a number to a skew normal distribution, or multiplying it by one,
#'   gives another skew normal distribution.
#'
#' @references
#'   Azzalini, A. (1985). A class of distributions which includes the normal
#'   ones. *Scandinavian Journal of Statistics*, 12(2), 171-178.
#'
#' @seealso [dist_normal()], [dist_skew_t()]
#'
#' @examples
#' dist <- dist_skew_normal(xi = 0, omega = 1, alpha = c(-2, 0, 5))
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
#' @name dist_skew_normal
#' @export
dist_skew_normal <- function(xi = 0, omega = 1, alpha = 0) {
  xi <- vec_cast(xi, double())
  omega <- vec_cast(omega, double())
  alpha <- vec_cast(alpha, double())
  if (any(omega <= 0, na.rm = TRUE)) {
    abort("The scale parameter of a skew normal distribution must be positive.")
  }
  if (any(is.infinite(alpha))) {
    abort("The slant parameter of a skew normal distribution must be finite.")
  }
  new_dist(xi = xi, omega = omega, alpha = alpha, class = "dist_skew_normal")
}

#' @export
format.dist_skew_normal <- function(x, digits = 2, ...) {
  sprintf(
    "SN(%s, %s, %s)",
    format(x[["xi"]], digits = digits, ...),
    format(x[["omega"]], digits = digits, ...),
    format(x[["alpha"]], digits = digits, ...)
  )
}

#' @export
density.dist_skew_normal <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_skew_normal <- function(x, at, ...) {
  skew_log_density((at - x[["xi"]]) / x[["omega"]], x[["alpha"]]) - log(x[["omega"]])
}

#' @export
quantile.dist_skew_normal <- function(x, p, ..., tail = "lower") {
  x[["xi"]] + x[["omega"]] * skew_quantile(p, x[["alpha"]], tail = tail)
}

#' @export
cdf.dist_skew_normal <- function(x, q, ..., tail = "lower") {
  skew_cdf((q - x[["xi"]]) / x[["omega"]], x[["alpha"]], tail = tail)
}

# Draws from the standardised skew normal, for each `alpha`
skew_normal_draws <- function(alpha) {
  n <- length(alpha)
  (alpha * abs(stats::rnorm(n)) + stats::rnorm(n)) / sqrt(1 + alpha^2)
}

#' @export
generate.dist_skew_normal <- function(x, times, ...) {
  z <- skew_normal_draws(rep(x[["alpha"]], times))
  vec_chop(rep(x[["xi"]], times) + rep(x[["omega"]], times) * z, sizes = times)
}

#' @export
support.dist_skew_normal <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(-Inf, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

# The mean of the standardised skew normal
skew_normal_mean <- function(alpha) {
  sqrt(2 / pi) * alpha / sqrt(1 + alpha^2)
}

#' @export
mean.dist_skew_normal <- function(x, ...) {
  x[["xi"]] + x[["omega"]] * skew_normal_mean(x[["alpha"]])
}

#' @export
covariance.dist_skew_normal <- function(x, ...) {
  x[["omega"]]^2 * (1 - skew_normal_mean(x[["alpha"]])^2)
}

#' @export
skewness.dist_skew_normal <- function(x, ...) {
  mu <- skew_normal_mean(x[["alpha"]])
  (4 - pi) / 2 * mu^3 / (1 - mu^2)^1.5
}

#' @export
kurtosis.dist_skew_normal <- function(x, ...) {
  mu <- skew_normal_mean(x[["alpha"]])
  2 * (pi - 3) * mu^4 / (1 - mu^2)^2
}

#' @export
is_dist_symmetric.dist_skew_normal <- function(x, ...) {
  x[["alpha"]] == 0
}

# Shifting and scaling skew normal and skew t distributions by numbers only
# changes their parameters
skew_affine <- function(op, x, const, dist_first) {
  args <- vctrs::vec_recycle_common(x = x, const = unname(const))
  x <- args$x
  const <- args$const
  scale <- switch(op, `*` = const, `/` = 1 / const, `-` = if (dist_first) 1 else -1, `+` = 1)
  shift <- switch(op, `+` = const, `-` = if (dist_first) -const else const, 0)
  # The distribution is degenerate when scaled by 0
  if (any(scale == 0 | is.infinite(scale) | is.infinite(const), na.rm = TRUE)) {
    return(transform_constant(op, x, const, dist_first))
  }
  x$xi <- x$xi * scale + shift
  x$omega <- x$omega * abs(scale)
  x$alpha <- x$alpha * sign(scale)
  wrap_dist(list(x))
}

for (op in c("+", "-", "*", "/")) local({
  op <- op
  S7::`method<-`(get(op, baseenv()), list(class_dist_skew_normal, S7::class_numeric),
    value = function(e1, e2) skew_affine(op, e1, e2, TRUE))
  if (op != "/") {
    S7::`method<-`(get(op, baseenv()), list(S7::class_numeric, class_dist_skew_normal),
      value = function(e1, e2) skew_affine(op, e2, e1, FALSE))
  }
})
rm(op)
