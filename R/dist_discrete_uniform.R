#' The discrete uniform distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The discrete uniform distribution gives the same probability to every integer
#' from `min` to `max`, such as the result of rolling a fair die.
#'
#' @param min,max The smallest and largest values of the distribution. Must be
#'   integers.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_discrete_uniform")`
#'
#'   In the following, let \eqn{X} be a discrete uniform random variable with
#'   parameters `min` = \eqn{a} and `max` = \eqn{b}, which has
#'   \eqn{n = b - a + 1} possible values.
#'
#'   **Support**: \eqn{\{a, a + 1, ..., b\}}{{a, a + 1, ..., b}}
#'
#'   **Mean**: \eqn{(a + b) / 2}
#'
#'   **Variance**: \eqn{(n^2 - 1) / 12}
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X = k) = \frac{1}{n}
#'   }{
#'     P(X = k) = 1 / n
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     P(X \le k) = \frac{\lfloor k \rfloor - a + 1}{n}
#'   }{
#'     P(X <= k) = (floor(k) - a + 1) / n
#'   }
#'
#'   **Skewness**: 0
#'
#'   **Excess kurtosis**:
#'
#'   \deqn{
#'     -\frac{6(n^2 + 1)}{5(n^2 - 1)}
#'   }{
#'     -6 (n^2 + 1) / (5 (n^2 - 1))
#'   }
#'
#' @seealso [dist_uniform()], [dist_categorical()]
#'
#' @examples
#' dist <- dist_discrete_uniform(min = 1, max = c(6, 20))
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
#' @name dist_discrete_uniform
#' @export
dist_discrete_uniform <- function(min, max) {
  min <- vec_cast(min, integer())
  max <- vec_cast(max, integer())
  if (any(min > max, na.rm = TRUE)) {
    abort("The min of a discrete uniform distribution must not be greater than max.")
  }
  new_dist(l = min, u = max, class = "dist_discrete_uniform")
}

#' @export
format.dist_discrete_uniform <- function(x, digits = 2, ...) {
  sprintf(
    "DU(%s, %s)",
    format(x[["l"]], digits = digits, ...),
    format(x[["u"]], digits = digits, ...)
  )
}

# The number of values, as a double since it can exceed the largest integer
discrete_uniform_n <- function(x) as.double(x[["u"]]) - x[["l"]] + 1

#' @export
density.dist_discrete_uniform <- function(x, at, ...) {
  ifelse(at >= x[["l"]] & at <= x[["u"]] & at == round(at), 1 / discrete_uniform_n(x), 0)
}

#' @export
quantile.dist_discrete_uniform <- function(x, p, ..., tail = "lower") {
  p[p < 0 | p > 1] <- NaN
  n <- discrete_uniform_n(x)
  # Allow for rounding error in `p`, as in `stats::qbinom()`
  fuzz <- 64 * .Machine$double.eps
  q <- if (tail == "lower") {
    x[["l"]] + ceiling(n * p * (1 - fuzz)) - 1
  } else {
    x[["u"]] - floor(n * p * (1 + fuzz))
  }
  as.integer(pmin(pmax(q, x[["l"]]), x[["u"]]))
}

#' @export
cdf.dist_discrete_uniform <- function(x, q, ..., tail = "lower") {
  l <- as.double(x[["l"]])
  u <- as.double(x[["u"]])
  # Allow for rounding error in `q`, as in `stats::pbinom()`
  q <- pmin(pmax(floor(q + 1e-7), l - 1), u)
  (if (tail == "lower") q - l + 1 else u - q) / discrete_uniform_n(x)
}

#' @export
generate.dist_discrete_uniform <- function(x, times, ...) {
  draws <- rep(x[["l"]], times) + floor(stats::runif(sum(times)) * rep(discrete_uniform_n(x), times))
  vec_chop(as.integer(draws), sizes = times)
}

#' @export
support.dist_discrete_uniform <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(integer()), n),
    unname(Map(c, x[["l"]], x[["u"]])),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_discrete_uniform <- function(x, ...) {
  (as.double(x[["l"]]) + x[["u"]]) / 2
}

#' @export
covariance.dist_discrete_uniform <- function(x, ...) {
  (discrete_uniform_n(x)^2 - 1) / 12
}

#' @export
skewness.dist_discrete_uniform <- function(x, ...) {
  ifelse(x[["l"]] == x[["u"]], NaN, 0)
}

#' @export
kurtosis.dist_discrete_uniform <- function(x, ...) {
  n2 <- discrete_uniform_n(x)^2
  ifelse(n2 == 1, NaN, -6 * (n2 + 1) / (5 * (n2 - 1)))
}

#' @export
is_dist_symmetric.dist_discrete_uniform <- function(x, ...) rep_len(TRUE, vec_size(x))
