#' The degenerate distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The degenerate distribution takes a single value which is certain to be
#' observed. It takes a single parameter, which is the value that is observed
#' by the distribution.
#'
#' @param x The value of the distribution: a vector of any type (e.g. numeric
#'   or character).
#'
#' @section Types of values:
#' The mean (and median and quantiles) of a degenerate distribution is its
#' value, whatever the type, and its variance is zero. The c.d.f is only defined
#' for ordered values (numeric, logical, date-time and ordered factors), and is
#' an error for others such as character values.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_degenerate")`
#'
#'   In the following, let \eqn{X} be a degenerate random variable with value
#'   `x` = \eqn{k_0}.
#'
#'   **Support**: \eqn{\{k_0\}}, a single point
#'
#'   **Mean**: \eqn{\mu = k_0}
#'
#'   **Variance**: \eqn{\sigma^2 = 0}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = 1 \textrm{ for } x = k_0
#'   }{
#'     f(x) = 1 for x = k_0
#'   }
#'   \deqn{
#'     f(x) = 0 \textrm{ for } x \neq k_0
#'   }{
#'     f(x) = 0 for x != k_0
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(t) = 0 \textrm{ for } t < k_0
#'   }{
#'     F(t) = 0 for t < k_0
#'   }
#'   \deqn{
#'     F(t) = 1 \textrm{ for } t \ge k_0
#'   }{
#'     F(t) = 1 for t >= k_0
#'   }
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     E(e^{tX}) = e^{k_0 t}
#'   }{
#'     E(e^(tX)) = e^(k_0 t)
#'   }
#'
#'   **Skewness**: Undefined (NA)
#'
#'   **Excess Kurtosis**: Undefined (NA)
#'
#' @seealso [stats::Distributions]
#'
#' @examples
#' dist <- dist_degenerate(x = 1:5)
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
#' @export
dist_degenerate <- function(x){
  new_dist(x = x, class = "dist_degenerate")
}

# Whether the value has a numeric interpretation (so has a mean and variance)
degen_is_numeric <- function(x){
  is.numeric(x) || is.logical(x) || inherits(x, c("Date", "POSIXct", "difftime"))
}

# Whether the value has an ordering (so has a c.d.f)
degen_is_ordered <- function(x){
  degen_is_numeric(x) || is.ordered(x)
}

#' @export
format.dist_degenerate <- function(x, ...){
  val <- x[["x"]]
  if (is.character(val) || is.factor(val)) {
    return(as.character(ifelse(is.na(val), "NA", as.character(val))))
  }
  format(val, ...)
}

#' @export
density.dist_degenerate <- function(x, at, ...){
  at <- vctrs::vec_recycle(at, vctrs::vec_size(x))
  ifelse(at == x[["x"]], 1, 0)
}

#' @export
quantile.dist_degenerate <- function(x, p, ..., tail = "lower"){
  # Every quantile is the point mass, in either tail
  n <- vctrs::vec_size(x)
  p <- vctrs::vec_recycle(p, n)
  out <- x[["x"]]
  # Out of range probabilities are undefined (`NaN` for numbers)
  out_of_range <- !is.na(p) & (p < 0 | p > 1)
  if (any(out_of_range)) {
    out <- if (is.double(out)) {
      vctrs::vec_assign(out, out_of_range, NaN)
    } else {
      vctrs::vec_assign(out, out_of_range, vctrs::vec_init(out))
    }
  }
  out
}

#' @export
cdf.dist_degenerate <- function(x, q, ..., tail = "lower"){
  n <- vctrs::vec_size(x)
  q <- vctrs::vec_recycle(q, n)
  if (!degen_is_ordered(x[["x"]])) {
    abort("The c.d.f of a degenerate distribution is only defined for ordered values (numeric, logical, date-time or ordered factor).")
  }
  if(tail == "upper") return(ifelse(q >= x[["x"]], 0, 1))
  ifelse(q >= x[["x"]], 1, 0)
}

# The whole mass is at the point. Equality is exact, as in `cdf()`.
#' @export
point_mass.dist_degenerate <- function(x, at, ...){
  density.dist_degenerate(x, at)
}

#' @export
generate.dist_degenerate <- function(x, times, ...){
  times <- vctrs::vec_recycle(times, vctrs::vec_size(x))
  vctrs::vec_chop(rep(x[["x"]], times), sizes = times)
}

#' @export
support.dist_degenerate <- function(x, ...) {
  n <- vctrs::vec_size(x)
  new_support_region(
    rep_len(list(vctrs::vec_init(x[["x"]], n = 0L)), n),
    lapply(x[["x"]], function(z) c(z, z)),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_degenerate <- function(x, ...){
  x[["x"]]
}

#' @export
median.dist_degenerate <- function(x, ...){
  x[["x"]]
}

#' @export
covariance.dist_degenerate <- function(x, ...){
  rep(0, vctrs::vec_size(x))
}

#' @export
skewness.dist_degenerate <- function(x, ...) rep(NA_real_, vctrs::vec_size(x))

#' @export
kurtosis.dist_degenerate <- function(x, ...) rep(NA_real_, vctrs::vec_size(x))
