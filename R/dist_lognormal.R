#' The log-normal distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The log-normal distribution is a commonly used transformation of the Normal
#' distribution. If \eqn{X} follows a log-normal distribution, then \eqn{\ln{X}}
#' would be characterised by a Normal distribution.
#'
#' @param mu The mean (location parameter) of the distribution, which is the
#'   mean of the associated Normal distribution. Can be any real number.
#' @param sigma The standard deviation (scale parameter) of the distribution.
#'   Can be any positive number.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_lognormal")`
#'
#'   In the following, let \eqn{X} be a log-normal random variable with
#'   `mu` = \eqn{\mu} and `sigma` = \eqn{\sigma}.
#'
#'   **Support**: \eqn{R^+}, the set of positive real numbers.
#'
#'   **Mean**: \eqn{e^{\mu + \sigma^2/2}}{exp(\mu + \sigma^2/2)}
#'
#'   **Variance**: \eqn{(e^{\sigma^2} - 1) e^{2\mu + \sigma^2}}{(exp(\sigma^2) - 1) exp(2\mu + \sigma^2)}
#'
#'   **Skewness**: \eqn{(e^{\sigma^2} + 2) \sqrt{e^{\sigma^2} - 1}}{(exp(\sigma^2) + 2) sqrt(exp(\sigma^2) - 1)}
#'
#'   **Excess Kurtosis**: \eqn{e^{4\sigma^2} + 2 e^{3\sigma^2} + 3 e^{2\sigma^2} - 6}{exp(4\sigma^2) + 2 exp(3\sigma^2) + 3 exp(2\sigma^2) - 6}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{1}{x\sqrt{2 \pi \sigma^2}} e^{-(\ln{x} - \mu)^2 / (2 \sigma^2)}
#'   }{
#'     f(x) = 1 / (x sqrt(2 \pi \sigma^2)) exp(-(\log(x) - \mu)^2 / (2 \sigma^2))
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \Phi\left(\frac{\ln{x} - \mu}{\sigma}\right)
#'   }{
#'     F(x) = \Phi((\log(x) - \mu) / \sigma)
#'   }
#'
#'   where \eqn{\Phi} is the c.d.f. of the standard Normal distribution.
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   Does not exist in closed form.
#'
#' @seealso [stats::Lognormal]
#'
#' @examples
#' dist <- dist_lognormal(mu = 1:5, sigma = 0.1)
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
#' # A log-normal distribution X is exp(Y), where Y is a Normal distribution of
#' # the same parameters. So log(X) will produce the Normal distribution Y.
#' log(dist)
#' @name dist_lognormal
#' @export
dist_lognormal <- function(mu = 0, sigma = 1){
  mu <- vec_cast(mu, double())
  sigma <- vec_cast(sigma, double())
  if(any(sigma[!is.na(sigma)] < 0)){
    abort("Standard deviation of a log-normal distribution must be non-negative")
  }
  new_dist(mu = mu, sigma = sigma, class = "dist_lognormal")
}

#' @export
format.dist_lognormal <- function(x, digits = 2, ...){
  sprintf(
    "lN(%s, %s)",
    format(x[["mu"]], digits = digits, ...),
    format(x[["sigma"]]^2, digits = digits, ...)
  )
}

#' @export
density.dist_lognormal <- function(x, at, ...){
  stats::dlnorm(at, x[["mu"]], x[["sigma"]])
}

#' @export
log_density.dist_lognormal <- function(x, at, ...){
  stats::dlnorm(at, x[["mu"]], x[["sigma"]], log = TRUE)
}

#' @export
quantile.dist_lognormal <- function(x, p, ..., tail = "lower"){
  stats::qlnorm(p, x[["mu"]], x[["sigma"]], lower.tail = tail == "lower")
}
#' @export
log_quantile.dist_lognormal <- function(x, p, ..., tail = "lower"){
  stats::qlnorm(p, x[["mu"]], x[["sigma"]], log.p = TRUE, lower.tail = tail == "lower")
}

#' @export
cdf.dist_lognormal <- function(x, q, ..., tail = "lower"){
  stats::plnorm(q, x[["mu"]], x[["sigma"]], lower.tail = tail == "lower")
}
#' @export
log_cdf.dist_lognormal <- function(x, q, ..., tail = "lower"){
  stats::plnorm(q, x[["mu"]], x[["sigma"]], log.p = TRUE, lower.tail = tail == "lower")
}

#' @export
generate.dist_lognormal <- function(x, times, ...){
  vec_chop(stats::rlnorm(sum(times), rep(x[["mu"]], times), rep(x[["sigma"]], times)), sizes = times)
}

#' @export
support.dist_lognormal <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    rep_len(list(c(0, Inf)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

#' @export
mean.dist_lognormal <- function(x, ...){
  exp(x[["mu"]] + x[["sigma"]]^2/2)
}

#' @export
covariance.dist_lognormal <- function(x, ...){
  s2 <- x[["sigma"]]^2
  (exp(s2)-1)*exp(2*x[["mu"]] + s2)
}

#' @export
skewness.dist_lognormal <- function(x, ...) {
  es2 <- exp(x[["sigma"]]^2)
  (es2+2)*sqrt(es2-1)
}

#' @export
kurtosis.dist_lognormal <- function(x, ...) {
  s2 <- x[["sigma"]]^2
  exp(4*s2) + 2*exp(3*s2) + 3*exp(2*s2) - 6
}

# make a normal distribution from a lognormal distribution using the
# specified base
normal_dist_with_base <- function(x, base = exp(1)) {
  dist_record(dist_normal(x[["mu"]], x[["sigma"]])) / log(base)
}

#' @method Math dist_lognormal
#' @export
Math.dist_lognormal <- function(x, ...) {
  switch(.Generic,
    # Shortcuts to get Normal distribution from log-normal.
    log = normal_dist_with_base(x, ...),
    log2 = normal_dist_with_base(x, 2),
    log10 = normal_dist_with_base(x, 10),

    NextMethod()
  )
}

#' @method Ops dist_lognormal
#' @export
Ops.dist_lognormal <- function(e1, e2){
  ok <- switch(.Generic, `+` = , `-` = , `*` = , `/` = TRUE, FALSE)
  if (!ok) {
    return(NextMethod())
  }

  # Ops  plus log-normal and missing e2
  if(inherits(e1, "dist_lognormal") && missing(e2) && .Generic == "+" ) {
    return(e1)
  }

  # Ops minus log-normal and missing e2
  if(inherits(e1, "dist_lognormal") && missing(e2) && .Generic == "-" ) {
    return(NextMethod())
  }

  # Ops multiplication between two log-normals
  if(inherits(e1, "dist_lognormal") && inherits(e2, "dist_lognormal") && .Generic == "*" ) {
    e1$mu <- e1$mu + e2$mu
    e1$sigma <- sqrt(e1$sigma^2 + e2$sigma^2)
    return(e1)
  }

  # Ops division between two log-normals
  if(inherits(e1, "dist_lognormal") && inherits(e2, "dist_lognormal") && .Generic == "/" ) {
    e1$mu <- e1$mu - e2$mu
    e1$sigma <- sqrt(e1$sigma^2 + e2$sigma^2)
    return(e1)
  }

  # Ops multiplication log-normal and scalar
  if(inherits(e1, "dist_lognormal") && is.numeric(e2) && .Generic == "*" ) {
    e1$mu <- e1$mu + log(e2)
    return(e1)
  }

  # Ops division log-normal and scalar
  if(inherits(e1, "dist_lognormal") && is.numeric(e2) && .Generic == "/" ) {
    e1$mu <- e1$mu - log(e2)
    return(e1)
  }

  # Ops  multiplication scalar and log-normal
  if(is.numeric(e1) && inherits(e2, "dist_lognormal") && .Generic == "*" ) {
    e2$mu <- log(e1) + e2$mu
    return(e2)
  }

  # Ops division scalar and log-normal
  if(is.numeric(e1) && inherits(e2, "dist_lognormal") && .Generic == "/" ) {
    e2$mu <- log(e1) - e2$mu
    return(e2)
  }

  return(NextMethod())
}
