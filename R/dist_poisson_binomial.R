#' The Poisson-Binomial distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The Poisson-Binomial distribution is the number of successes in independent
#' trials that each have their own probability of success. It generalises the
#' Binomial distribution, whose trials all have the same probability, and
#' describes totals such as the number of forecast events that occur.
#'
#' @param prob A list with the probabilities of success for each distribution.
#'   Each element is a numeric vector with one probability in `[0, 1]` for each
#'   trial, and these can have different lengths.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_poisson_binomial")`
#'
#'   In the following, let \eqn{X} be a Poisson-Binomial random variable for
#'   \eqn{n} trials with probabilities `prob` = \eqn{p_1, ..., p_n}.
#'
#'   **Support**: \eqn{\{0, 1, 2, ..., n\}}{{0, 1, 2, ..., n}}
#'
#'   **Mean**: \eqn{\sum_i p_i}{sum(p)}
#'
#'   **Variance**: \eqn{\sigma^2 = \sum_i p_i (1 - p_i)}{sigma^2 = sum(p (1 - p))}
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X = k) = \sum_{A \in F_k} \prod_{i \in A} p_i \prod_{j \notin A} (1 - p_j)
#'   }{
#'     P(X = k) = sum over A in F_k of prod(p[A]) prod(1 - p[-A])
#'   }
#'
#'   where \eqn{F_k} is all subsets of \eqn{k} trials. This is computed by adding
#'   one trial at a time, which takes time proportional to \eqn{n^2}.
#'
#'   **Cumulative distribution function (c.d.f)**: computed by summing the
#'   probability mass function.
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{1}{\sigma^3} \sum_i p_i (1 - p_i)(1 - 2p_i)
#'   }{
#'     sum(p (1 - p) (1 - 2 p)) / sigma^3
#'   }
#'
#'   **Excess kurtosis**:
#'
#'   \deqn{
#'     \frac{1}{\sigma^4} \sum_i p_i (1 - p_i)(1 - 6p_i(1 - p_i))
#'   }{
#'     sum(p (1 - p) (1 - 6 p (1 - p))) / sigma^4
#'   }
#'
#' @seealso [dist_binomial()], [dist_bernoulli()]
#'
#' @examples
#' dist <- dist_poisson_binomial(list(c(0.1, 0.4, 0.7, 0.9), c(0.5, 0.2)))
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
#' cdf(dist, 1)
#'
#' quantile(dist, 0.7)
#'
#' @name dist_poisson_binomial
#' @export
dist_poisson_binomial <- function(prob) {
  if (!is.list(prob)) {
    abort("The `prob` of a Poisson-Binomial distribution must be a list with a vector of probabilities for each distribution.")
  }
  prob <- as_list_of(prob, .ptype = double())
  p <- unlist(prob)
  if (any(p < 0 | p > 1, na.rm = TRUE)) {
    abort("The probability of success must be between 0 and 1.")
  }
  new_dist(p = prob, class = "dist_poisson_binomial")
}

#' @export
format.dist_poisson_binomial <- function(x, ...) {
  sprintf("PoisBinom(%s)", lengths(x[["p"]]))
}

# The probability masses at 0, 1, ..., n of each unique distribution in `x`, and
# the unique distribution (`group`) that each distribution in `x` has
poisson_binomial_mass <- function(x) {
  p <- x[["p"]]
  group <- vec_group_id(p)
  mass <- lapply(p[!duplicated(group)], function(p) {
    # Add one trial at a time
    Reduce(function(m, p) c(m * (1 - p), 0) + c(0, m * p), p, 1)
  })
  list(mass = mass, group = as.integer(group))
}

#' @export
density.dist_poisson_binomial <- function(x, at, ...) {
  m <- poisson_binomial_mass(x)
  at <- vec_recycle(at, vec_size(x))
  n <- lengths(m$mass)
  # The position of each point's mass in the combined masses
  valid <- which(at >= 0 & at < n[m$group] & at == round(at))
  out <- ifelse(is.na(at), NA_real_, 0)
  offset <- cumsum(c(0, n))[m$group]
  out[valid] <- unlist(m$mass)[(offset + at + 1)[valid]]
  out
}

#' @export
quantile.dist_poisson_binomial <- function(x, p, ..., tail = "lower") {
  m <- poisson_binomial_mass(x)
  mass_quantile(m$mass, m$group, p, tail = tail)
}

#' @export
cdf.dist_poisson_binomial <- function(x, q, ..., tail = "lower") {
  m <- poisson_binomial_mass(x)
  mass_cdf(m$mass, m$group, q, tail = tail)
}

#' @export
generate.dist_poisson_binomial <- function(x, times, ...) {
  m <- poisson_binomial_mass(x)
  unname(.mapply(function(group, times) {
    mass <- m$mass[[group]]
    if (anyNA(mass)) return(rep(NA_integer_, times))
    sample.int(length(mass), times, replace = TRUE, prob = mass) - 1L
  }, list(m$group, times), NULL))
}

#' @export
support.dist_poisson_binomial <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(integer()), n),
    # Trials which are certain to succeed or fail narrow the support
    lapply(x[["p"]], function(p) c(sum(p == 1), sum(p > 0))),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_poisson_binomial <- function(x, ...) {
  vapply(x[["p"]], sum, numeric(1L))
}

#' @export
covariance.dist_poisson_binomial <- function(x, ...) {
  vapply(x[["p"]], function(p) sum(p * (1 - p)), numeric(1L))
}

#' @export
skewness.dist_poisson_binomial <- function(x, ...) {
  vapply(x[["p"]], function(p) {
    v <- p * (1 - p)
    sum(v * (1 - 2 * p)) / sum(v)^1.5
  }, numeric(1L))
}

#' @export
kurtosis.dist_poisson_binomial <- function(x, ...) {
  vapply(x[["p"]], function(p) {
    v <- p * (1 - p)
    sum(v * (1 - 6 * v)) / sum(v)^2
  }, numeric(1L))
}
