#' The Normal distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The Normal distribution is ubiquitous in statistics, partially because
#' of the central limit theorem, which states that sums of i.i.d. random
#' variables eventually become Normal. Linear transformations of Normal
#' random variables result in new random variables that are also Normal. If
#' you are taking an intro stats course, you'll likely use the Normal
#' distribution for Z-tests and in simple linear regression. Under
#' regularity conditions, maximum likelihood estimators are
#' asymptotically Normal. The Normal distribution is also called the
#' gaussian distribution.
#'
#' @param mu,mean The mean (location parameter) of the distribution, which is also
#'   the mean of the distribution. Can be any real number.
#' @param sigma,sd The standard deviation (scale parameter) of the distribution.
#'   Can be any positive number. If you would like a Normal distribution with
#'   **variance** \eqn{\sigma^2}, be sure to take the square root, as this is a
#'   common source of errors.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_normal")`
#'
#'
#'   In the following, let \eqn{X} be a Normal random variable with mean
#'   `mu` = \eqn{\mu} and standard deviation `sigma` = \eqn{\sigma}.
#'
#'   **Support**: \eqn{R}, the set of all real numbers
#'
#'   **Mean**: \eqn{\mu}
#'
#'   **Variance**: \eqn{\sigma^2}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \frac{1}{\sqrt{2 \pi \sigma^2}} e^{-(x - \mu)^2 / 2 \sigma^2}
#'   }{
#'     f(x) = 1 / sqrt(2 \pi \sigma^2) exp(-(x - \mu)^2 / (2 \sigma^2))
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(t) = \int_{-\infty}^t \frac{1}{\sqrt{2 \pi \sigma^2}} e^{-(x - \mu)^2 / 2 \sigma^2} dx
#'   }{
#'     F(t) = integral_{-\infty}^t 1 / sqrt(2 \pi \sigma^2) exp(-(x - \mu)^2 / (2 \sigma^2)) dx
#'   }
#'
#'   This integral does not have a closed form solution and is
#'   approximated numerically. The c.d.f. of a standard Normal is sometimes
#'   called the "error function". The notation \eqn{\Phi(t)} also stands
#'   for the c.d.f. of a standard Normal evaluated at \eqn{t}. Z-tables
#'   list the value of \eqn{\Phi(t)} for various \eqn{t}.
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     E(e^{tX}) = e^{\mu t + \sigma^2 t^2 / 2}
#'   }{
#'     E(e^(tX)) = e^(\mu t + \sigma^2 t^2 / 2)
#'   }
#'
#' @seealso [stats::Normal]
#'
#' @examples
#' dist <- dist_normal(mu = 1:5, sigma = 3)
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
#' @name dist_normal
#' @export
dist_normal <- function(mu = 0, sigma = 1, mean = mu, sd = sigma){
  mean <- vec_cast(mean, double())
  sd <- vec_cast(sd, double())
  if(any(sd[!is.na(sd)] < 0)){
    abort("Standard deviation of a normal distribution must be non-negative")
  }
  new_dist(mu = mean, sigma = sd, class = "dist_normal")
}

#' @export
format.dist_normal <- function(x, digits = 2, ...){
  sprintf(
    "N(%s, %s)",
    format(x[["mu"]], digits = digits, ...),
    format(x[["sigma"]]^2, digits = digits, ...)
  )
}

#' @export
density.dist_normal <- function(x, at, ...){
  stats::dnorm(at, x[["mu"]], x[["sigma"]])
}

#' @export
log_density.dist_normal <- function(x, at, ...){
  stats::dnorm(at, x[["mu"]], x[["sigma"]], log = TRUE)
}

#' @export
quantile.dist_normal <- function(x, p, ..., tail = "lower"){
  stats::qnorm(p, x[["mu"]], x[["sigma"]], lower.tail = tail == "lower")
}
#' @export
log_quantile.dist_normal <- function(x, p, ..., tail = "lower"){
  stats::qnorm(p, x[["mu"]], x[["sigma"]], log.p = TRUE, lower.tail = tail == "lower")
}

#' @export
cdf.dist_normal <- function(x, q, ..., tail = "lower"){
  stats::pnorm(q, x[["mu"]], x[["sigma"]], lower.tail = tail == "lower")
}
#' @export
log_cdf.dist_normal <- function(x, q, ..., tail = "lower"){
  stats::pnorm(q, x[["mu"]], x[["sigma"]], log.p = TRUE, lower.tail = tail == "lower")
}

#' @export
generate.dist_normal <- function(x, times, ...){
  vctrs::vec_chop(
    stats::rnorm(sum(times), rep(x[["mu"]], times), rep(x[["sigma"]], times)),
    sizes = times
  )
}

#' @export
support.dist_normal <- function(x, ...) {
  # Degenerate at mu when sigma = 0
  degenerate <- x[["sigma"]] == 0
  lims <- Map(function(mu, d) if (isTRUE(d)) c(mu, mu) else c(-Inf, Inf), x[["mu"]], degenerate)
  closed <- lapply(degenerate, function(d) rep(isTRUE(d), 2L))
  new_support_region(
    rep_len(list(numeric()), vctrs::vec_size(x)),
    unname(lims),
    closed
  )
}

#' @export
mean.dist_normal <- function(x, ...){
  x[["mu"]]
}

#' @export
covariance.dist_normal <- function(x, ...){
  x[["sigma"]]^2
}

#' @export
skewness.dist_normal <- function(x, ...) rep_len(0, vctrs::vec_size(x))

#' @export
kurtosis.dist_normal <- function(x, ...) rep_len(0, vctrs::vec_size(x))

#' @export
modes.dist_normal <- function(x, ...) as.list(x[["mu"]])

#' @export
is_dist_unimodal.dist_normal <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))

#' @export
is_dist_symmetric.dist_normal <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))

S7::method(`+`, list(class_dist_normal, class_dist_normal)) <- function(e1, e2) {
  dist_normal(e1$mu + e2$mu, sqrt(e1$sigma^2 + e2$sigma^2))
}
S7::method(`+`, list(class_dist_normal, S7::class_numeric)) <- function(e1, e2) {
  dist_normal(e1$mu + e2, e1$sigma)
}
S7::method(`-`, list(class_dist_normal, class_dist_normal)) <- function(e1, e2) {
  dist_normal(e1$mu - e2$mu, sqrt(e1$sigma^2 + e2$sigma^2))
}
S7::method(`-`, list(S7::class_numeric, class_dist_normal)) <- function(e1, e2) {
  dist_normal(e1 - e2$mu, e2$sigma)
}
S7::method(`*`, list(class_dist_normal, S7::class_numeric)) <- function(e1, e2) {
  dist_normal(e1$mu * e2, e1$sigma * abs(e2))
}
S7::method(`/`, list(class_dist_normal, S7::class_numeric)) <- function(e1, e2) {
  e1 * (1 / e2)
}
S7::method(`/`, list(S7::class_numeric, class_dist_normal)) <- function(e1, e2) {
  abort("Cannot divide by a normal distribution", call = NULL)
}

#' @method Math dist_normal
#' @export
Math.dist_normal <- function(x, ...) {
  # Shortcut to get log-normal distribution from Normal.
  if(.Generic == "exp") return(dist_record(dist_lognormal(x[["mu"]], x[["sigma"]])))
  NextMethod()
}
