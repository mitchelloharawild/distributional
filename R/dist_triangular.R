#' The triangular distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The triangular distribution has a density which rises linearly from a minimum
#' to a mode, then falls linearly to a maximum. It is often used in simulation
#' and risk analysis, when only the range and the most likely value are known.
#'
#' @param min,max The minimum and maximum of the distribution.
#' @param mode The most likely value, between `min` and `max`. The default is
#'   the midpoint, which gives a symmetric distribution.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_triangular")`
#'
#'   In the following, let \eqn{X} be a triangular random variable with
#'   parameters `min` = \eqn{a}, `max` = \eqn{b} and `mode` = \eqn{c}.
#'
#'   **Support**: \eqn{[a, b]}
#'
#'   **Mean**: \eqn{(a + b + c) / 3}
#'
#'   **Variance**: \eqn{(a^2 + b^2 + c^2 - ab - ac - bc) / 18}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \begin{cases}
#'       \frac{2(x - a)}{(b - a)(c - a)} & \text{if } a \leq x < c \\
#'       \frac{2}{b - a} & \text{if } x = c \\
#'       \frac{2(b - x)}{(b - a)(b - c)} & \text{if } c < x \leq b
#'     \end{cases}
#'   }{
#'     f(x) = 2 (x - a) / ((b - a) (c - a)) if a <= x < c,
#'            2 / (b - a) if x = c,
#'            2 (b - x) / ((b - a) (b - c)) if c < x <= b
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \begin{cases}
#'       \frac{(x - a)^2}{(b - a)(c - a)} & \text{if } a \leq x \leq c \\
#'       1 - \frac{(b - x)^2}{(b - a)(b - c)} & \text{if } c < x \leq b
#'     \end{cases}
#'   }{
#'     F(x) = (x - a)^2 / ((b - a) (c - a)) if a <= x <= c,
#'            1 - (b - x)^2 / ((b - a) (b - c)) if c < x <= b
#'   }
#'
#'   **Skewness**:
#'
#'   \deqn{
#'     \frac{\sqrt{2}(a + b - 2c)(2a - b - c)(a - 2b + c)}{5(a^2 + b^2 + c^2 - ab - ac - bc)^{3/2}}
#'   }{
#'     sqrt(2) (a + b - 2c) (2a - b - c) (a - 2b + c) / (5 (a^2 + b^2 + c^2 - ab - ac - bc)^(3/2))
#'   }
#'
#'   **Excess kurtosis**: \eqn{-3/5}
#'
#' @seealso [dist_uniform()], [dist_beta()]
#'
#' @examples
#' dist <- dist_triangular(min = 0, max = c(2, 4, 6), mode = c(1, 1, 6))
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
#' @name dist_triangular
#' @export
dist_triangular <- function(min, max, mode = (min + max) / 2) {
  min <- vec_cast(min, double())
  max <- vec_cast(max, double())
  mode <- vec_cast(mode, double())
  if (any(min >= max, na.rm = TRUE)) {
    abort("The min of a triangular distribution must be less than max.")
  }
  if (any(mode < min | mode > max, na.rm = TRUE)) {
    abort("The mode of a triangular distribution must be between min and max.")
  }
  new_dist(l = min, u = max, mode = mode, class = "dist_triangular")
}

#' @export
format.dist_triangular <- function(x, digits = 2, ...) {
  sprintf(
    "Tri(%s, %s, %s)",
    format(x[["l"]], digits = digits, ...),
    format(x[["u"]], digits = digits, ...),
    format(x[["mode"]], digits = digits, ...)
  )
}

#' @export
density.dist_triangular <- function(x, at, ...) {
  l <- x[["l"]]
  u <- x[["u"]]
  mode <- x[["mode"]]
  # The height relative to the peak
  height <- ifelse(at < mode, (at - l) / (mode - l), ifelse(at > mode, (u - at) / (u - mode), 1))
  ifelse(at < l | at > u, 0, 2 / (u - l) * height)
}

#' @export
quantile.dist_triangular <- function(x, p, ..., tail = "lower") {
  l <- x[["l"]]
  u <- x[["u"]]
  mode <- x[["mode"]]
  p_lower <- if (tail == "lower") p else 1 - p
  p_upper <- if (tail == "lower") 1 - p else p
  ifelse(
    p_lower <= (mode - l) / (u - l),
    l + sqrt(p_lower * (u - l) * (mode - l)),
    u - sqrt(p_upper * (u - l) * (u - mode))
  )
}

#' @export
cdf.dist_triangular <- function(x, q, ..., tail = "lower") {
  l <- x[["l"]]
  u <- x[["u"]]
  mode <- x[["mode"]]
  q <- pmin(pmax(q, l), u)
  below <- q < mode | q == l
  # The probability of the tail on the same side of the mode as `q`
  p <- ifelse(
    below,
    ifelse(q == l, 0, (q - l)^2 / ((u - l) * (mode - l))),
    ifelse(q == u, 0, (u - q)^2 / ((u - l) * (u - mode)))
  )
  ifelse(below == (tail == "lower"), p, 1 - p)
}

#' @export
generate.dist_triangular <- function(x, times, ...) {
  x_rep <- vec_slice(x, rep(vec_seq_along(x), times))
  vec_chop(quantile(x_rep, stats::runif(sum(times))), sizes = times)
}

#' @export
support.dist_triangular <- function(x, ...) {
  n <- vec_size(x)
  new_support_region(
    rep_len(list(numeric()), n),
    unname(Map(c, x[["l"]], x[["u"]])),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_triangular <- function(x, ...) {
  (x[["l"]] + x[["u"]] + x[["mode"]]) / 3
}

#' @export
covariance.dist_triangular <- function(x, ...) {
  # As in the documented formula, from distances which avoid cancellation
  a <- x[["mode"]] - x[["l"]]
  b <- x[["u"]] - x[["mode"]]
  (a^2 + a * b + b^2) / 18
}

#' @export
skewness.dist_triangular <- function(x, ...) {
  a <- x[["mode"]] - x[["l"]]
  b <- x[["u"]] - x[["mode"]]
  sqrt(2) * (b - a) * (2 * a + b) * (a + 2 * b) / (5 * (a^2 + a * b + b^2)^1.5)
}

#' @export
kurtosis.dist_triangular <- function(x, ...) rep_len(-3 / 5, vec_size(x))

#' @export
is_dist_symmetric.dist_triangular <- function(x, ...) {
  x[["mode"]] == (x[["l"]] + x[["u"]]) / 2
}
