#' The Logarithmic distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The Logarithmic distribution is a discrete probability distribution
#' derived from the logarithmic series. It is useful in modeling the
#' abundance of species and other phenomena where the frequency of
#' an event follows a logarithmic pattern.
#'
#' @inheritParams actuar::dlogarithmic
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_logarithmic")`
#'
#'   In the following, let \eqn{X} be a Logarithmic random variable with
#'   parameter `prob` = \eqn{p}.
#'
#'   **Support**: \eqn{\{1, 2, 3, ...\}}{{1, 2, 3, ...}}
#'
#'   **Mean**: \eqn{\frac{-1}{\log(1-p)} \cdot \frac{p}{1-p}}{-1/log(1-p) * p/(1-p)}
#'
#'   **Variance**: \eqn{\frac{-(p^2 + p\log(1-p))}{[(1-p)\log(1-p)]^2}}{-(p^2 + p*log(1-p))/((1-p)*log(1-p))^2}
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X = k) = \frac{-1}{\log(1-p)} \cdot \frac{p^k}{k}
#'   }{
#'     P(X = k) = -1/log(1-p) * p^k/k
#'   }
#'
#'   for \eqn{k = 1, 2, 3, \ldots}{k = 1, 2, 3, ...}
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   The c.d.f. does not have a simple closed form. It is computed
#'   using the recurrence relationship
#'   \eqn{P(X = k+1) = \frac{p \cdot k}{k+1} \cdot P(X = k)}{P(X = k+1) = (p*k)/(k+1) * P(X = k)}
#'   starting from \eqn{P(X = 1) = \frac{-p}{\log(1-p)}}{P(X = 1) = -p/log(1-p)}.
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     E(e^{tX}) = \frac{\log(1 - pe^t)}{\log(1-p)}
#'   }{
#'     E(e^(tX)) = log(1 - p*e^t)/log(1-p)
#'   }
#'
#'   for \eqn{pe^t < 1}{p*e^t < 1}
#'
#' @seealso [actuar::Logarithmic]
#'
#' @examples
#' dist <- dist_logarithmic(prob = c(0.33, 0.66, 0.99))
#' dist
#'
#' @examplesIf requireNamespace("actuar", quietly = TRUE)
#' mean(dist)
#' variance(dist)
#' support(dist)
#' generate(dist, 10)
#'
#' density(dist, 2)
#' density(dist, 2, log = TRUE)
#'
#' cdf(dist, 4)
#'
#' quantile(dist, 0.7)
#' @name dist_logarithmic
#' @export
dist_logarithmic <- function(prob){
  prob <- vec_cast(prob, double())
  if(any((prob < 0) | (prob > 1), na.rm = TRUE)){
    abort("The prob parameter of a Logarithmic distribution must be between 0 and 1.")
  }
  new_dist(p = prob, class = "dist_logarithmic")
}

#' @export
format.dist_logarithmic <- function(x, digits = 2, ...){
  sprintf(
    "Logarithmic(%s)",
    format(x[["p"]], digits = digits, ...)
  )
}

#' @export
density.dist_logarithmic <- function(x, at, ...){
  require_package("actuar")
  actuar::dlogarithmic(at, x[["p"]])
}

#' @export
log_density.dist_logarithmic <- function(x, at, ...){
  require_package("actuar")
  actuar::dlogarithmic(at, x[["p"]], log = TRUE)
}

#' @export
quantile.dist_logarithmic <- function(x, p, ..., tail = "lower"){
  require_package("actuar")
  n <- vec_size(x)
  prob <- x[["p"]]
  p <- vec_recycle(p, n)
  # `actuar::qlogarithmic()` steps through a c.d.f. summed from 1, and never
  # returns when the upper tail is smaller than the rounding error of that sum
  p_upper <- if (tail == "lower") 1 - p else p
  far <- (p_upper > 0 & p_upper < 1e-9 & prob > 0 & prob < 1) %in% TRUE
  out <- numeric(n)
  out[!far] <- actuar::qlogarithmic(p[!far], prob[!far], lower.tail = tail == "lower")
  if (any(far)) out[far] <- logarithmic_tail_quantile(p_upper[far], prob[far])
  out
}

#' @export
cdf.dist_logarithmic <- function(x, q, ..., tail = "lower"){
  require_package("actuar")
  prob <- x[["p"]]
  out <- actuar::plogarithmic(q, prob, lower.tail = tail == "lower")
  if (tail == "upper") {
    # The complement of a sum from 1 has no precision when it is small
    small <- which(out < 1e-3 & is.finite(q) & prob > 0 & prob < 1)
    q <- vec_recycle(q, length(out))
    out[small] <- logarithmic_tail(floor(q[small] + 1e-7), prob[small])
  }
  out
}

# The upper tail P(X > k) = -1/log(1-p) * integral of u^k / (1-u) over (0, p),
# which is the limit of an incomplete beta function as its second shape goes to 0
logarithmic_tail <- function(k, prob, b = 1e-14) {
  exp(stats::pbeta(prob, k + 1, b, log.p = TRUE) + lbeta(k + 1, b)) / -log1p(-prob)
}

# The smallest integer k with P(X > k) <= p, found by bisection
logarithmic_tail_quantile <- function(p, prob) {
  p <- p * (1 + 1e-12)
  above <- function(k) logarithmic_tail(k, prob) > p
  lo <- rep_len(0, length(p))
  hi <- rep_len(1, length(p))
  while (any(up <- above(hi))) {
    lo[up] <- hi[up]
    hi[up] <- 2 * hi[up]
  }
  # `mid` reaches `lo` when they are adjacent integers (or doubles)
  while (any((mid <- floor((lo + hi) / 2)) > lo & mid < hi)) {
    up <- above(mid)
    lo[up] <- mid[up]
    hi[!up] <- mid[!up]
  }
  hi
}

#' @export
generate.dist_logarithmic <- function(x, times, ...){
  require_package("actuar")
  vctrs::vec_chop(actuar::rlogarithmic(sum(times), rep(x[["p"]], times)), sizes = times)
}

#' @export
support.dist_logarithmic <- function(x, ...) {
  # Degenerate at 1 when p = 0
  degenerate <- !is.na(x[["p"]]) & x[["p"]] == 0
  new_support_region(
    rep_len(list(integer()), vctrs::vec_size(x)),
    lapply(degenerate, function(d) c(1, if (d) 1 else Inf)),
    lapply(degenerate, function(d) c(TRUE, d))
  )
}

#' @export
mean.dist_logarithmic <- function(x, ...){
  p <- x[["p"]]
  (-1/(log(1-p)))*(p/(1-p))
}

#' @export
covariance.dist_logarithmic <- function(x, ...){
  p <- x[["p"]]
  -(p^2 + p*log(1-p))/((1-p)*log(1-p))^2
}

#' @export
is_dist_unimodal.dist_logarithmic <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))
