#' The Beta-Binomial distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The Beta-Binomial distribution is a Binomial distribution whose probability of
#' success is random, and follows a Beta distribution. It is used for the number
#' of successes in `size` trials when the counts vary more than a Binomial
#' distribution allows, and is the posterior predictive distribution of a
#' Binomial with a Beta prior.
#'
#' @param size The number of trials. Must be a non-negative integer.
#' @param shape1,shape2 The positive shape parameters of the Beta distribution
#'   for the probability of success.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_beta_binomial")`
#'
#'   In the following, let \eqn{X} be a Beta-Binomial random variable with
#'   parameters `size` = \eqn{n}, `shape1` = \eqn{\alpha} and `shape2` =
#'   \eqn{\beta}, and let \eqn{s = \alpha + \beta}.
#'
#'   **Support**: \eqn{\{0, 1, 2, ..., n\}}{{0, 1, 2, ..., n}}
#'
#'   **Mean**: \eqn{n\alpha/s}
#'
#'   **Variance**:
#'
#'   \deqn{
#'     \frac{n\alpha\beta(s + n)}{s^2(s + 1)}
#'   }{
#'     n alpha beta (s + n) / (s^2 (s + 1))
#'   }
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X = k) = {n \choose k} \frac{B(k + \alpha, n - k + \beta)}{B(\alpha, \beta)}
#'   }{
#'     P(X = k) = choose(n, k) B(k + alpha, n - k + beta) / B(alpha, beta)
#'   }
#'
#'   where \eqn{B} is the beta function (see [base::beta()]).
#'
#'   **Cumulative distribution function (c.d.f)**: computed by summing the
#'   probability mass function, so `cdf()` and `quantile()` take longer for a
#'   larger `size`.
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{(s + 2n)(\beta - \alpha)}{s + 2} \sqrt{\frac{1 + s}{n\alpha\beta(n + s)}}
#'   }{
#'     (s + 2n) (beta - alpha) / (s + 2) sqrt((1 + s) / (n alpha beta (n + s)))
#'   }
#'
#' @seealso [dist_binomial()], [dist_beta()]
#'
#' @examples
#' dist <- dist_beta_binomial(size = 10, shape1 = c(1, 2, 20), shape2 = c(1, 3, 30))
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
#' @name dist_beta_binomial
#' @export
dist_beta_binomial <- function(size, shape1, shape2) {
  size <- vec_cast(size, integer())
  shape1 <- vec_cast(shape1, double())
  shape2 <- vec_cast(shape2, double())
  if (any(size < 0, na.rm = TRUE)) {
    abort("The number of observations cannot be negative.")
  }
  if (any(shape1 <= 0, na.rm = TRUE) || any(shape2 <= 0, na.rm = TRUE)) {
    abort("The shape parameters of a Beta-Binomial distribution must be positive.")
  }
  new_dist(n = size, s1 = shape1, s2 = shape2, class = "dist_beta_binomial")
}

#' @export
format.dist_beta_binomial <- function(x, digits = 2, ...) {
  sprintf(
    "BetaBin(%s, %s, %s)",
    format(x[["n"]], digits = digits, ...),
    format(x[["s1"]], digits = digits, ...),
    format(x[["s2"]], digits = digits, ...)
  )
}

#' @export
density.dist_beta_binomial <- function(x, at, ...) {
  exp(log_density(x, at))
}

#' @export
log_density.dist_beta_binomial <- function(x, at, ...) {
  n <- x[["n"]]
  s1 <- x[["s1"]]
  s2 <- x[["s2"]]
  # The distribution of one negative binomial count given the sum of two, which
  # is accurate for large shapes and is the same for any `prob`
  prob <- (s1 + s2) / (s1 + s2 + n)
  stats::dnbinom(at, s1, prob, log = TRUE) + stats::dnbinom(n - at, s2, prob, log = TRUE) -
    stats::dnbinom(n, s1 + s2, prob, log = TRUE)
}

# The probability masses at 0, 1, ..., size of each unique distribution in `x`,
# and the unique distribution (`group`) that each distribution in `x` has
beta_binomial_mass <- function(x) {
  group <- vec_group_id(x)
  unique <- vec_slice(x, !duplicated(group))
  mass <- lapply(vec_seq_along(unique), function(i) {
    d <- vec_slice(unique, i)
    if (anyNA(c(d[["n"]], d[["s1"]], d[["s2"]]))) NA_real_ else density(d, seq(0, d[["n"]]))
  })
  list(mass = mass, group = as.integer(group))
}

#' @export
quantile.dist_beta_binomial <- function(x, p, ..., tail = "lower") {
  m <- beta_binomial_mass(x)
  mass_quantile(m$mass, m$group, p, tail = tail)
}

#' @export
cdf.dist_beta_binomial <- function(x, q, ..., tail = "lower") {
  m <- beta_binomial_mass(x)
  mass_cdf(m$mass, m$group, q, tail = tail)
}

#' @export
generate.dist_beta_binomial <- function(x, times, ...) {
  n <- sum(times)
  prob <- stats::rbeta(n, rep(x[["s1"]], times), rep(x[["s2"]], times))
  vec_chop(as.integer(stats::rbinom(n, rep(x[["n"]], times), prob)), sizes = times)
}

#' @export
support.dist_beta_binomial <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(integer()), n),
    lapply(x[["n"]], function(size) c(0L, size)),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_beta_binomial <- function(x, ...) {
  x[["n"]] * x[["s1"]] / (x[["s1"]] + x[["s2"]])
}

#' @export
covariance.dist_beta_binomial <- function(x, ...) {
  n <- x[["n"]]
  s <- x[["s1"]] + x[["s2"]]
  n * x[["s1"]] / s * x[["s2"]] / s * (s + n) / (s + 1)
}

#' @export
skewness.dist_beta_binomial <- function(x, ...) {
  n <- x[["n"]]
  a <- x[["s1"]]
  b <- x[["s2"]]
  s <- a + b
  (s + 2 * n) * (b - a) / (s + 2) * sqrt((1 + s) / (n * a * b * (n + s)))
}

#' @export
kurtosis.dist_beta_binomial <- function(x, ...) {
  n <- as.double(x[["n"]])
  a <- x[["s1"]]
  b <- x[["s2"]]
  s <- a + b
  s^2 * (1 + s) / (n * a * b * (s + 2) * (s + 3) * (s + n)) * (
    s * (s - 1 + 6 * n) + 3 * a * b * (n - 2) + 6 * n^2 -
      3 * a * b * n * (6 - n) / s - 18 * a * b * n^2 / s^2
  ) - 3
}

#' @export
is_dist_symmetric.dist_beta_binomial <- function(x, ...) {
  x[["s1"]] == x[["s2"]]
}
