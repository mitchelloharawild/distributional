#' The Binomial distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Binomial distributions are used to represent situations can that can
#' be thought as the result of \eqn{n} Bernoulli experiments (here the
#' \eqn{n} is defined as the `size` of the experiment). The classical
#' example is \eqn{n} independent coin flips, where each coin flip has
#' probability `p` of success. In this case, the individual probability of
#' flipping heads or tails is given by the  Bernoulli(p) distribution,
#' and the probability of having \eqn{x} equal results (\eqn{x} heads,
#' for example), in \eqn{n} trials is given by the Binomial(n, p) distribution.
#' The equation of the Binomial distribution is directly derived from
#' the equation of the Bernoulli distribution.
#'
#' @param size The number of trials. Must be an integer greater than or equal
#'   to one. When `size = 1L`, the Binomial distribution reduces to the
#'   Bernoulli distribution. Often called `n` in textbooks.
#' @param prob The probability of success on each trial, `prob` can be any
#'   value in `[0, 1]`.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_binomial")`
#'
#'   The Binomial distribution comes up when you are interested in the portion
#'   of people who do a thing. The Binomial distribution
#'   also comes up in the sign test, sometimes called the Binomial test
#'   (see [stats::binom.test()]), where you may need the Binomial C.D.F. to
#'   compute p-values.
#'
#'   In the following, let \eqn{X} be a Binomial random variable with parameter
#'   `size` = \eqn{n} and `p` = \eqn{p}. Some textbooks define \eqn{q = 1 - p},
#'   or called \eqn{\pi} instead of \eqn{p}.
#'
#'   **Support**: \eqn{\{0, 1, 2, ..., n\}}{{0, 1, 2, ..., n}}
#'
#'   **Mean**: \eqn{np}
#'
#'   **Variance**: \eqn{np \cdot (1 - p) = np \cdot q}{np (1 - p)}
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X = k) = {n \choose k} p^k (1 - p)^{n-k}
#'   }{
#'     P(X = k) = choose(n, k) p^k (1 - p)^(n - k)
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     P(X \le k) = \sum_{i=0}^{\lfloor k \rfloor} {n \choose i} p^i (1 - p)^{n-i}
#'   }{
#'     P(X \le k) = \sum_{i=0}^k choose(n, i) p^i (1 - p)^(n-i)
#'   }
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     E(e^{tX}) = (1 - p + p e^t)^n
#'   }{
#'     E(e^(tX)) = (1 - p + p e^t)^n
#'   }
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{1 - 2p}{\sqrt{np(1-p)}}
#'   }{
#'     (1 - 2p) / sqrt(np(1-p))
#'   }
#'
#'   **Excess kurtosis**:
#'
#'   \deqn{
#'     \frac{1 - 6p(1-p)}{np(1-p)}
#'   }{
#'     (1 - 6p(1-p)) / (np(1-p))
#'   }
#'
#' @seealso [stats::Binomial]
#'
#' @examples
#' dist <- dist_binomial(size = 1:5, prob = c(0.05, 0.5, 0.3, 0.9, 0.1))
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
#' @name dist_binomial
#' @export
dist_binomial <- function(size, prob){
  size <- vec_cast(size, integer())
  prob <- vec_cast(prob, double())
  if(any(size < 0, na.rm = TRUE)){
    abort("The number of observations cannot be negative.")
  }
  if(any((prob < 0) | (prob > 1), na.rm = TRUE)){
    abort("The probability of success must be between 0 and 1.")
  }
  new_dist(n = size, p = prob, class = "dist_binomial")
}

#' @export
format.dist_binomial <- function(x, digits = 2, ...){
  sprintf(
    "B(%s, %s)",
    format(x[["n"]], digits = digits, ...),
    format(x[["p"]], digits = digits, ...)
  )
}

#' @export
density.dist_binomial <- function(x, at, ...){
  stats::dbinom(at, x[["n"]], x[["p"]])
}

#' @export
log_density.dist_binomial <- function(x, at, ...){
  stats::dbinom(at, x[["n"]], x[["p"]], log = TRUE)
}

#' @export
quantile.dist_binomial <- function(x, p, ..., tail = "lower"){
  as.integer(stats::qbinom(p, x[["n"]], x[["p"]], lower.tail = tail == "lower"))
}

#' @export
cdf.dist_binomial <- function(x, q, ..., tail = "lower"){
  stats::pbinom(q, x[["n"]], x[["p"]], lower.tail = tail == "lower")
}

#' @export
generate.dist_binomial <- function(x, times, ...){
  vctrs::vec_chop(
    as.integer(stats::rbinom(sum(times), rep(x[["n"]], times), rep(x[["p"]], times))),
    sizes = times
  )
}

#' @export
support.dist_binomial <- function(x, ...) {
  # Degenerate at 0 (p = 0) or n (p = 1)
  n <- vctrs::vec_size(x)
  new_support_region(
    rep_len(list(integer()), n),
    unname(Map(
      function(size, p) if (is.na(p)) c(0L, size) else if (p == 0) c(0L, 0L) else if (p == 1) c(size, size) else c(0L, size),
      x[["n"]], x[["p"]]
    )),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_binomial <- function(x, ...){
  x[["n"]]*x[["p"]]
}

#' @export
covariance.dist_binomial <- function(x, ...){
  x[["n"]]*x[["p"]]*(1-x[["p"]])
}

#' @export
skewness.dist_binomial <- function(x, ...) {
  n <- x[["n"]]
  p <- x[["p"]]
  q <- 1 - p
  (1 - (2 * p)) / sqrt(n * p * q)
}

#' @export
kurtosis.dist_binomial <- function(x, ...) {
  n <- x[["n"]]
  p <- x[["p"]]
  q <- 1 - p
  (1 - (6 * p * q)) / (n * p * q)
}

#' @export
is_dist_unimodal.dist_binomial <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))

#' @export
is_dist_symmetric.dist_binomial <- function(x, ...) x[["p"]] == 0.5

S7::method(`+`, list(class_dist_binomial, class_dist_binomial)) <- function(e1, e2) {
  same <- near(e1$p, e2$p, 1e-12) %|% FALSE
  out <- dist_binomial(e1$n[same] + e2$n[same], e1$p[same])
  if (all(same)) return(out)
  res <- dist_missing(length(same))
  res[same] <- out
  res[!same] <- S7::super(vctrs::vec_slice(e1, !same), class_dist_default) +
    vctrs::vec_slice(e2, !same)
  res
}
