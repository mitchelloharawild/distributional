#' The Gompertz distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The Gompertz distribution describes lifetimes whose hazard (risk of failure)
#' grows exponentially with age. It is used for adult human mortality in
#' demography and actuarial science, and in survival analysis.
#'
#' @param shape The positive shape parameter, which is the growth rate of the
#'   hazard.
#' @param rate The positive rate parameter, which is the hazard at 0.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_gompertz")`
#'
#'   In the following, let \eqn{X} be a Gompertz random variable with shape
#'   `shape` = \eqn{b} and rate `rate` = \eqn{a}.
#'
#'   **Support**: \eqn{[0, \infty)}{[0, Inf)}
#'
#'   **Hazard**: \eqn{a e^{bx}}{a exp(b x)}
#'
#'   **Mean**:
#'
#'   \deqn{
#'     \frac{1}{b} e^{a/b} \int_{a/b}^\infty \frac{e^{-t}}{t} dt
#'   }{
#'     exp(a / b) E1(a / b) / b, where E1 is the exponential integral
#'   }
#'
#'   The mean, variance, skewness and kurtosis are computed by numerical
#'   integration.
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = a \exp\left(bx - \frac{a}{b}\left(e^{bx} - 1\right)\right)
#'   }{
#'     f(x) = a exp(b x - (a / b) (exp(b x) - 1))
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = 1 - \exp\left(-\frac{a}{b}\left(e^{bx} - 1\right)\right)
#'   }{
#'     F(x) = 1 - exp(-(a / b) (exp(b x) - 1))
#'   }
#'
#'   The distribution approaches `dist_exponential(rate)` as `shape` decreases
#'   to 0.
#'
#' @seealso [dist_exponential()], [dist_weibull()], [dist_gumbel()]
#'
#' @examples
#' dist <- dist_gompertz(shape = c(0.1, 0.5, 1), rate = c(0.01, 0.1, 1))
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
#' @name dist_gompertz
#' @export
dist_gompertz <- function(shape, rate) {
  shape <- vec_cast(shape, double())
  rate <- vec_cast(rate, double())
  if (any(shape <= 0, na.rm = TRUE)) {
    abort("The shape parameter of a Gompertz distribution must be positive.")
  }
  if (any(rate <= 0, na.rm = TRUE)) {
    abort("The rate parameter of a Gompertz distribution must be positive.")
  }
  new_dist(shape = shape, rate = rate, class = "dist_gompertz")
}

#' @export
format.dist_gompertz <- function(x, digits = 2, ...) {
  sprintf(
    "Gompertz(%s, %s)",
    format(x[["shape"]], digits = digits, ...),
    format(x[["rate"]], digits = digits, ...)
  )
}

#' @export
density.dist_gompertz <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_gompertz <- function(x, at, ...) {
  at <- vec_recycle(at, vec_size(x))
  shape <- x[["shape"]]
  rate <- x[["rate"]]
  out <- log(rate) + shape * at - rate / shape * expm1(shape * at)
  ifelse(at < 0 | at == Inf, -Inf, out)
}

#' @export
quantile.dist_gompertz <- function(x, p, ..., tail = "lower") {
  shape <- x[["shape"]]
  log_upper <- if (tail == "lower") log1p(-p) else log(p)
  log1p(-shape / x[["rate"]] * log_upper) / shape
}

#' @export
cdf.dist_gompertz <- function(x, q, ..., tail = "lower") {
  log_upper <- log_cdf(x, q, tail = "upper")
  if (tail == "lower") -expm1(log_upper) else exp(log_upper)
}

#' @export
log_cdf.dist_gompertz <- function(x, q, ..., tail = "lower") {
  shape <- x[["shape"]]
  log_upper <- -x[["rate"]] / shape * expm1(shape * pmax(q, 0))
  if (tail == "lower") log(-expm1(log_upper)) else log_upper
}

#' @export
generate.dist_gompertz <- function(x, times, ...) {
  shape <- rep(x[["shape"]], times)
  draws <- log1p(shape / rep(x[["rate"]], times) * stats::rexp(sum(times))) / shape
  vec_chop(draws, sizes = times)
}

#' @export
support.dist_gompertz <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(0, Inf)), n),
    rep_len(list(c(TRUE, FALSE)), n)
  )
}

# The mean and the central moments up to order `k` of `shape * X`, as a list.
# The cumulative hazard of X is a standard exponential E, so that
# shape * X = log1p(shape / rate * E). Its moments are integrated over E with
# the double exponential rule for integrands that decay as exp(-E).
gompertz_moments <- function(x, k) {
  h <- 0.05
  t <- seq(-5, 6, by = h)
  e <- exp(t - exp(-t))
  w <- h * e * (1 + exp(-t)) * exp(-e)
  y <- log1p(outer(x[["shape"]] / x[["rate"]], e))
  mean <- drop(y %*% w)
  c(list(mean), lapply(seq_len(k)[-1L], function(k) drop((y - mean)^k %*% w)))
}

#' @export
mean.dist_gompertz <- function(x, ...) {
  gompertz_moments(x, 1)[[1L]] / x[["shape"]]
}

#' @export
covariance.dist_gompertz <- function(x, ...) {
  gompertz_moments(x, 2)[[2L]] / x[["shape"]]^2
}

#' @export
skewness.dist_gompertz <- function(x, ...) {
  m <- gompertz_moments(x, 3)
  m[[3L]] / m[[2L]]^1.5
}

#' @export
kurtosis.dist_gompertz <- function(x, ...) {
  m <- gompertz_moments(x, 4)
  m[[4L]] / m[[2L]]^2 - 3
}
