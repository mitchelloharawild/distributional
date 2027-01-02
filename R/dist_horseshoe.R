#' The Horseshoe distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The horseshoe distribution (Carvalho et al., 2008) is a heavy-tailed
#' continuous distribution defined as a scale mixture of normals. It is
#' primarily used as a shrinkage prior in sparse Bayesian regression, where
#' it concentrates mass near zero while retaining heavy tails that leave
#' large signals unshrunk.
#'
#' @param tau A positive numeric vector of global scale parameters
#'   \eqn{\tau > 0}.
#' @param lambda `r lifecycle::badge("deprecated")` Local scale parameters. A
#'   horseshoe distribution with a known local scale is a normal distribution, so
#'   this returns `dist_normal(0, lambda * tau)`.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_horseshoe")`
#'
#'   In the following, let \eqn{X} be a horseshoe random variable with global
#'   scale parameter `tau` = \eqn{\tau > 0}. It is a normal distribution with a
#'   random local scale \eqn{\lambda}, which has a half-Cauchy distribution:
#'
#'   \deqn{
#'     X \mid \lambda \sim \mathcal{N}(0,\, \lambda^2 \tau^2), \quad
#'     \lambda \sim C^+(0, 1)
#'   }{
#'     X | lambda ~ N(0, lambda^2 * tau^2), lambda ~ C+(0, 1)
#'   }
#'
#'   For a known local scale, use `dist_normal(0, lambda * tau)`.
#'
#'   **Support**: \eqn{x \in \mathbb{R}}, the set of all real numbers.
#'
#'   **Mean**: Undefined.
#'
#'   **Variance**: Undefined.
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{1}{\tau \sqrt{2 \pi^3}} \exp\left(\frac{x^2}{2 \tau^2}\right)
#'       E_1\left(\frac{x^2}{2 \tau^2}\right)
#'   }{
#'     f(x) = exp(x^2 / (2 * tau^2)) * E1(x^2 / (2 * tau^2)) / (tau * sqrt(2 * pi^3))
#'   }
#'
#'   where \eqn{E_1(u) = \int_u^\infty e^{-t} / t \, dt}{E1(u)} is the
#'   exponential integral. The density is infinite at \eqn{x = 0}.
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \frac{2}{\pi} \int_0^\infty
#'       \frac{\Phi(x / (\lambda \tau))}{1 + \lambda^2} \, d\lambda
#'   }{
#'     F(x) = 2 / pi * integral_0^Inf Phi(x / (lambda * tau)) / (1 + lambda^2) dlambda
#'   }
#'
#'   where \eqn{\Phi} is the c.d.f. of a standard normal. This is evaluated
#'   numerically, as are the quantiles.
#'
#' @references
#'   Carvalho, C.M., Polson, N.G., and Scott, J.G. (2008).
#'   "The Horseshoe Estimator for Sparse Signals".
#'   *Discussion Paper 2008-31*. Duke University Department of Statistical
#'   Science.
#'
#'   Carvalho, C.M., Polson, N.G., and Scott, J.G. (2009).
#'   "Handling Sparsity via the Horseshoe".
#'   *Journal of Machine Learning Research*, 5, p. 73–80.
#'
#' @examples
#' dist <- dist_horseshoe(tau = c(0.5, 1, 2))
#' dist
#'
#' mean(dist)
#' variance(dist)
#' support(dist)
#'
#' generate(dist, 10)
#'
#' density(dist, 2)
#' density(dist, 2, log = TRUE)
#'
#' cdf(dist, 1)
#'
#' quantile(dist, 0.7)
#'
#' @name dist_horseshoe
#' @export
dist_horseshoe <- function(tau, lambda = lifecycle::deprecated()) {
  tau <- vec_cast(tau, double())
  if (any(tau <= 0, na.rm = TRUE)) {
    abort("The global scale parameter `tau` of a horseshoe distribution must be positive.")
  }
  if (lifecycle::is_present(lambda)) {
    lifecycle::deprecate_warn(
      "0.10.0", "dist_horseshoe(lambda)",
      details = "Use `dist_normal(0, lambda * tau)` for a known local scale."
    )
    lambda <- vec_cast(lambda, double())
    if (any(lambda <= 0, na.rm = TRUE)) {
      abort("The local scale parameter `lambda` of a horseshoe distribution must be positive.")
    }
    scale <- vec_recycle_common(lambda = lambda, tau = tau)
    return(dist_normal(0, scale$lambda * scale$tau))
  }
  new_dist(tau = tau, class = "dist_horseshoe")
}

#' @export
format.dist_horseshoe <- function(x, digits = 2, ...) {
  sprintf("HS(%s)", format(x[["tau"]], digits = digits, ...))
}

#' @export
density.dist_horseshoe <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_horseshoe <- function(x, at, ...) {
  z <- abs(at / x[["tau"]])
  u <- z^2 / 2
  # The upper incomplete gamma function with a shape near 0 is E1(u)
  out <- u + stats::pgamma(u, 1e-300, lower.tail = FALSE, log.p = TRUE) + lgamma(1e-300)
  # Limits of exp(u) * E1(u) for small and large values
  i <- which(z < 1e-8)
  out[i] <- log(digamma(1) + log(2) - 2 * log(z[i]))
  i <- which(u > 50)
  series <- 1
  for (k in 25:1) series <- 1 - k / u[i] * series
  out[i] <- log(series) + log(2) - 2 * log(z[i])
  out - log(2 * pi^3) / 2 - log(x[["tau"]])
}

# P(X > z) for `z >= 0` and `tau = 1`, by the trapezoidal rule over log(1 / lambda)
horseshoe_upper <- function(z) {
  from <- pmin(0, -log(z))
  out <- numeric(length(z))
  h <- 1 / 6
  for (step in seq(-30, 30, by = h)) {
    v <- from + step
    out <- out + stats::pnorm(z * exp(v), lower.tail = FALSE) / cosh(v)
  }
  out <- out * h / pi
  out[z == 0] <- 0.5
  out[z == Inf] <- 0
  out
}

# The `z >= 0` with P(X > z) = p for `p <= 0.5` and `tau = 1`, by Newton's method on
# the log scale within a bracket
horseshoe_upper_quantile <- function(p) {
  out <- ifelse(p == 0, Inf, ifelse(p == 0.5, 0, NA_real_))
  i <- which(p > 0 & p < 0.5)
  if (!length(i)) return(out)
  p <- p[i]
  tail <- p < 0.25
  target <- log(ifelse(tail, p, 0.5 - p))
  # The upper bound is from exp(u) * E1(u) < 1 / u
  hi <- log(2 / sqrt(2 * pi^3)) - log(p)
  lo <- rep(-745, length(p))
  at <- ifelse(tail, hi, pmin(target, hi))
  for (iter in seq_len(100L)) {
    z <- exp(at)
    upper <- horseshoe_upper(z)
    above <- upper < p
    hi[above] <- at[above]
    lo[!above] <- at[!above]
    value <- ifelse(tail, upper, 0.5 - upper)
    slope <- ifelse(tail, -1, 1) * density(dist_horseshoe(1), z)[[1L]] * z / value
    new <- at - (log(value) - target) / slope
    outside <- !is.finite(new) | new < lo | new > hi
    new[outside] <- (lo + hi)[outside] / 2
    done <- all(abs(new - at) < 1e-13 * pmax(1, abs(at)))
    at <- new
    if (done) break
  }
  out[i] <- exp(at)
  out
}

#' @export
quantile.dist_horseshoe <- function(x, p, ..., tail = "lower") {
  z <- horseshoe_upper_quantile(pmin(p, 1 - p))
  side <- if (tail == "lower") 1 else -1
  side * ifelse(p < 0.5, -z, z) * x[["tau"]]
}

#' @export
cdf.dist_horseshoe <- function(x, q, ..., tail = "lower") {
  z <- if (tail == "lower") q / x[["tau"]] else -q / x[["tau"]]
  upper <- horseshoe_upper(abs(z))
  ifelse(z < 0, upper, 1 - upper)
}

#' @export
generate.dist_horseshoe <- function(x, times, ...) {
  n <- sum(times)
  vec_chop(
    stats::rnorm(n) * abs(stats::rcauchy(n)) * rep(x[["tau"]], times),
    sizes = times
  )
}

#' @export
support.dist_horseshoe <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(-Inf, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

#' @export
modes.dist_horseshoe <- function(x, ...) as.list(ifelse(is.na(x[["tau"]]), NA_real_, 0))

#' @export
is_dist_unimodal.dist_horseshoe <- function(x, ...) rep_len(TRUE, vec_size(x))

#' @export
is_dist_symmetric.dist_horseshoe <- function(x, ...) rep_len(TRUE, vec_size(x))

#' @export
mean.dist_horseshoe <- function(x, ...) rep_len(NA_real_, vec_size(x))

#' @export
covariance.dist_horseshoe <- function(x, ...) rep_len(NA_real_, vec_size(x))

#' @export
skewness.dist_horseshoe <- function(x, ...) rep_len(NA_real_, vec_size(x))

#' @export
kurtosis.dist_horseshoe <- function(x, ...) rep_len(NA_real_, vec_size(x))
