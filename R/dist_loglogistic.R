#' The log-logistic distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The log-logistic distribution (also known as the Fisk distribution) is the
#' distribution of a positive random variable whose logarithm follows a logistic
#' distribution. It resembles the log-normal distribution but has heavier tails,
#' and is used for survival times, income and stream flow.
#'
#' @param shape The positive shape parameter. Larger values give lighter tails.
#' @param scale The positive scale parameter, which is the median of the
#'   distribution.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_loglogistic")`
#'
#'   In the following, let \eqn{X} be a log-logistic random variable with shape
#'   `shape` = \eqn{\beta} and scale `scale` = \eqn{\alpha}.
#'
#'   **Support**: \eqn{(0, \infty)}{(0, Inf)}
#'
#'   **Raw moments**:
#'
#'   \deqn{
#'     E(X^k) = \alpha^k \frac{k\pi/\beta}{\sin(k\pi/\beta)}, \quad k < \beta
#'   }{
#'     E(X^k) = alpha^k (k pi / beta) / sin(k pi / beta), for k < beta
#'   }
#'
#'   The mean is infinite when \eqn{\beta \le 1}. The variance is infinite when
#'   \eqn{1 < \beta \le 2}, and undefined when \eqn{\beta \le 1}. Skewness and
#'   kurtosis need \eqn{\beta > 3} and \eqn{\beta > 4}.
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{(\beta/\alpha)(x/\alpha)^{\beta - 1}}{\left(1 + (x/\alpha)^\beta\right)^2}
#'   }{
#'     f(x) = (beta / alpha) (x / alpha)^(beta - 1) / (1 + (x / alpha)^beta)^2
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \frac{1}{1 + (x/\alpha)^{-\beta}}
#'   }{
#'     F(x) = 1 / (1 + (x / alpha)^(-beta))
#'   }
#'
#'   **Relationships**: if \eqn{X} is log-logistic then \eqn{\log(X)} is logistic
#'   with location \eqn{\log(\alpha)} and scale \eqn{1/\beta}. So `log()` of this
#'   distribution gives a [dist_logistic()], and `exp()` of a [dist_logistic()]
#'   gives this distribution.
#'
#' @seealso [dist_logistic()], [dist_lognormal()]
#'
#' @examples
#' dist <- dist_loglogistic(shape = c(2, 5, 8), scale = 1:3)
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
#' # The logarithm of a log-logistic distribution is logistic
#' log(dist)
#' exp(dist_logistic(0, 0.2))
#'
#' @name dist_loglogistic
#' @export
dist_loglogistic <- function(shape, scale = 1) {
  shape <- vec_cast(shape, double())
  scale <- vec_cast(scale, double())
  if (any(shape <= 0, na.rm = TRUE)) {
    abort("The shape parameter of a log-logistic distribution must be positive.")
  }
  if (any(scale <= 0, na.rm = TRUE)) {
    abort("The scale parameter of a log-logistic distribution must be positive.")
  }
  new_dist(shape = shape, scale = scale, class = "dist_loglogistic")
}

#' @export
format.dist_loglogistic <- function(x, digits = 2, ...) {
  sprintf(
    "LLogis(%s, %s)",
    format(x[["shape"]], digits = digits, ...),
    format(x[["scale"]], digits = digits, ...)
  )
}

#' @export
density.dist_loglogistic <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_loglogistic <- function(x, at, ...) {
  at <- vec_recycle(at, vec_size(x))
  shape <- x[["shape"]]
  scale <- x[["scale"]]
  z <- log(pmax(at, 0) / scale)
  # The logistic density of log(x), with 1 / x = exp(-z) / scale combined into
  # its exponent
  out <- log(shape / scale) + (shape - 1) * z + 2 * stats::plogis(-shape * z, log.p = TRUE)
  # Limits at 0 and Inf, where the terms above are infinite
  zero <- ifelse(shape == 1, -log(scale), ifelse(shape > 1, -Inf, Inf))
  out <- ifelse(z == -Inf, zero, ifelse(z == Inf, -Inf, out))
  ifelse(at < 0, -Inf, out)
}

#' @export
quantile.dist_loglogistic <- function(x, p, ..., tail = "lower") {
  exp(stats::qlogis(p, log(x[["scale"]]), 1 / x[["shape"]], lower.tail = tail == "lower"))
}

#' @export
log_quantile.dist_loglogistic <- function(x, p, ..., tail = "lower") {
  exp(stats::qlogis(p, log(x[["scale"]]), 1 / x[["shape"]], lower.tail = tail == "lower", log.p = TRUE))
}

#' @export
cdf.dist_loglogistic <- function(x, q, ..., tail = "lower") {
  stats::plogis(log(pmax(q, 0)), log(x[["scale"]]), 1 / x[["shape"]], lower.tail = tail == "lower")
}

#' @export
log_cdf.dist_loglogistic <- function(x, q, ..., tail = "lower") {
  stats::plogis(log(pmax(q, 0)), log(x[["scale"]]), 1 / x[["shape"]], lower.tail = tail == "lower", log.p = TRUE)
}

#' @export
generate.dist_loglogistic <- function(x, times, ...) {
  draws <- stats::rlogis(sum(times), rep(log(x[["scale"]]), times), rep(1 / x[["shape"]], times))
  vec_chop(exp(draws), sizes = times)
}

#' @export
support.dist_loglogistic <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(0, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

# The raw moment E(X^k) of a log-logistic distribution with a scale of 1, for
# the distributions where it is finite
loglogistic_moment <- function(k, shape) {
  a <- k * pi / ifelse(shape > k, shape, NA_real_)
  a / sin(a)
}

#' @export
mean.dist_loglogistic <- function(x, ...) {
  shape <- x[["shape"]]
  ifelse(shape <= 1, Inf, x[["scale"]] * loglogistic_moment(1, shape))
}

#' @export
covariance.dist_loglogistic <- function(x, ...) {
  shape <- x[["shape"]]
  out <- x[["scale"]]^2 * (loglogistic_moment(2, shape) - loglogistic_moment(1, shape)^2)
  ifelse(shape > 1 & shape <= 2, Inf, out)
}

#' @export
skewness.dist_loglogistic <- function(x, ...) {
  m <- lapply(1:3, loglogistic_moment, x[["shape"]])
  (m[[3]] - 3 * m[[1]] * m[[2]] + 2 * m[[1]]^3) / (m[[2]] - m[[1]]^2)^1.5
}

#' @export
kurtosis.dist_loglogistic <- function(x, ...) {
  m <- lapply(1:4, loglogistic_moment, x[["shape"]])
  (m[[4]] - 4 * m[[1]] * m[[3]] + 6 * m[[1]]^2 * m[[2]] - 3 * m[[1]]^4) /
    (m[[2]] - m[[1]]^2)^2 - 3
}

#' @method Math dist_loglogistic
#' @export
Math.dist_loglogistic <- function(x, ...) {
  # Shortcuts to get the logistic distribution from log-logistic.
  base <- switch(.Generic,
    log = if (...length()) ..1 else exp(1),
    log2 = 2,
    log10 = 10
  )
  if (is.null(base) || length(base) != 1L || is.na(base) || base <= 1) return(NextMethod())
  dist_record(dist_logistic(log(x[["scale"]]) / log(base), 1 / (x[["shape"]] * log(base))))
}
