#' The Geometric Distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The Geometric distribution can be thought of as a generalization
#' of the [dist_bernoulli()] distribution where we ask: "if I keep flipping a
#' coin with probability `p` of heads, what is the probability I need
#' \eqn{k} flips before I get my first heads?" The Geometric
#' distribution is a special case of Negative Binomial distribution.
#'
#' @inheritParams stats::dgeom
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_geometric")`
#'
#'   In the following, let \eqn{X} be a Geometric random variable with
#'   success probability `prob` = \eqn{p}. Note that there are multiple
#'   parameterizations of the Geometric distribution.
#'
#'   **Support**: \eqn{\{0, 1, 2, 3, ...\}}{{0, 1, 2, 3, ...}}
#'
#'   **Mean**: \eqn{\frac{1-p}{p}}
#'
#'   **Variance**: \eqn{\frac{1-p}{p^2}}
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X = k) = p(1-p)^k
#'   }{
#'     P(X = k) = p(1-p)^k
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     P(X \le k) = 1 - (1-p)^{k+1}
#'   }{
#'     P(X \le k) = 1 - (1-p)^(k+1)
#'   }
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     E(e^{tX}) = \frac{pe^t}{1 - (1-p)e^t}
#'   }{
#'     E(e^(tX)) = pe^t / (1 - (1-p)e^t)
#'   }
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{2 - p}{\sqrt{1 - p}}
#'   }{
#'     (2 - p) / sqrt(1 - p)
#'   }
#'
#'   **Excess Kurtosis**:
#'
#'   \deqn{
#'     6 + \frac{p^2}{1 - p}
#'   }{
#'     6 + p^2 / (1 - p)
#'   }
#'
#' @seealso [stats::Geometric]
#'
#' @examples
#' dist <- dist_geometric(prob = c(0.2, 0.5, 0.8))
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
#' @name dist_geometric
#' @export
dist_geometric <- function(prob){
  prob <- vec_cast(prob, double())
  if(any((prob < 0) | (prob > 1), na.rm = TRUE)){
    abort("The prob parameter of an Geometric distribution must be between 0 and 1.")
  }
  new_dist(p = prob, class = "dist_geometric")
}

#' @export
format.dist_geometric <- function(x, digits = 2, ...){
  sprintf(
    "Geometric(%s)",
    format(x[["p"]], digits = digits, ...)
  )
}

#' @export
density.dist_geometric <- function(x, at, ...){
  stats::dgeom(at, x[["p"]])
}

#' @export
log_density.dist_geometric <- function(x, at, ...){
  stats::dgeom(at, x[["p"]], log = TRUE)
}

#' @export
quantile.dist_geometric <- function(x, p, ..., tail = "lower"){
  stats::qgeom(p, x[["p"]], lower.tail = tail == "lower")
}

#' @export
cdf.dist_geometric <- function(x, q, ..., tail = "lower"){
  stats::pgeom(q, x[["p"]], lower.tail = tail == "lower")
}

#' @export
generate.dist_geometric <- function(x, times, ...){
  vctrs::vec_chop(stats::rgeom(sum(times), rep(x[["p"]], times)), sizes = times)
}

#' @export
support.dist_geometric <- function(x, ...) {
  # Degenerate at 0 when p = 1
  degenerate <- !is.na(x[["p"]]) & x[["p"]] == 1
  new_support_region(
    rep_len(list(integer()), vctrs::vec_size(x)),
    lapply(degenerate, function(d) c(0, if (d) 0 else Inf)),
    lapply(degenerate, function(d) c(TRUE, d))
  )
}

#' @export
mean.dist_geometric <- function(x, ...){
  1/x[["p"]] - 1
}

#' @export
covariance.dist_geometric <- function(x, ...){
  (1 - x[["p"]])/x[["p"]]^2
}

#' @export
skewness.dist_geometric <- function(x, ...) (2 - x[["p"]]) / sqrt(1 - x[["p"]])

#' @export
kurtosis.dist_geometric <- function(x, ...) 6 + (x[["p"]]^2 / (1 - x[["p"]]))

#' @export
is_dist_unimodal.dist_geometric <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))
