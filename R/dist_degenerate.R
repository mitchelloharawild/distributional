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
#'   or character), or for multivariate distributions a matrix with one row
#'   (or a list with one atomic vector) for each distribution.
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
#' # Multivariate degenerate distributions from a list of vectors
#' dist_degenerate(list(c(a = 1, b = 2), c(a = 3, b = 4)))
#' mean(dist_degenerate(list(c(a = "x", b = "y"))))
#'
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
  # A plain list or matrix gives multivariate distributions, as `mu` of
  # `dist_multivariate_normal()`
  if ((is.list(x) || length(dim(x)) > 1L) && !is.object(x)) {
    return(dist_degenerate_mv(x))
  }
  new_dist(x = x, class = "dist_degenerate")
}

# Multivariate degenerate distributions are stored as an n x k matrix of the
# points. The points can be of any atomic type that can be held in an array.
dist_degenerate_mv <- function(x){
  x <- as_param_array(x, 1L, ragged = "list")
  if (is.list(x)) return(dist_by_shape(dist_degenerate_mv, x = x))
  new_dist(x = unname(x), dimnames = param_variates(x = x), class = "dist_degenerate_mv")
}

# The c.d.f is defined for values with an ordering
degen_mv_ordered <- function(x){
  is.numeric(x) || is.logical(x)
}

#' @export
format.dist_degenerate_mv <- function(x, digits = 3, ...){
  pts <- x[["x"]]
  if (ncol(pts) > 3L) return(rep_len(sprintf("Degen[%i]", ncol(pts)), nrow(pts)))
  vapply(seq_len(nrow(pts)), function(i) {
    z <- pts[i, ]
    z <- if (is.character(z)) ifelse(is.na(z), "NA", z) else format(z, digits = digits, trim = TRUE, ...)
    paste0("(", paste(z, collapse = ", "), ")")
  }, character(1L))
}

#' @export
density.dist_degenerate_mv <- function(x, at, ...){
  pts <- x[["x"]]
  at <- mv_arg_rows(at, nrow(pts))
  vapply(seq_len(nrow(pts)), function(i) {
    if (anyNA(pts[i, ]) || anyNA(at[[i]])) return(NA_real_)
    as.numeric(all(at[[i]] == pts[i, ]))
  }, numeric(1L))
}

#' @export
cdf.dist_degenerate_mv <- function(x, q, ..., tail = "lower"){
  pts <- x[["x"]]
  if (!degen_mv_ordered(pts)) {
    abort("The c.d.f of a multivariate degenerate distribution is only defined for numeric or logical values.")
  }
  q <- mv_arg_rows(q, nrow(pts))
  p <- vapply(seq_len(nrow(pts)), function(i) {
    if (anyNA(pts[i, ]) || anyNA(q[[i]])) return(NA_real_)
    as.numeric(all(q[[i]] >= pts[i, ]))
  }, numeric(1L))
  # The upper tail of a multivariate distribution is the complement 1 - F(q)
  if (tail == "lower") p else 1 - p
}

#' @export
quantile.dist_degenerate_mv <- function(x, p, kind = c("marginal", "equicoordinate"),
                                        ..., tail = "lower"){
  kind <- match.arg(kind)
  out <- x[["x"]]
  if (kind == "equicoordinate") {
    if (!degen_mv_ordered(out)) {
      abort("Equicoordinate quantiles of a multivariate degenerate distribution are only defined for numeric or logical values.")
    }
    # The smallest value which all variates are at or below
    out[] <- apply(out, 1L, max)
  }
  p <- rep_len(p, nrow(out))
  # Out of range probabilities are undefined (`NaN` for numbers)
  out[!is.na(p) & (p < 0 | p > 1), ] <- if (is.double(out)) NaN else NA
  out
}

#' @export
generate.dist_degenerate_mv <- function(x, times, ...){
  pts <- x[["x"]]
  times <- rep_len(times, nrow(pts))
  lapply(seq_len(nrow(pts)), function(i) {
    pts[rep(i, times[i]), , drop = FALSE]
  })
}

#' @export
support.dist_degenerate_mv <- function(x, ...) {
  pts <- x[["x"]]
  n <- nrow(pts)
  new_support_region(
    rep_len(list(pts[0L, , drop = FALSE]), n),
    lapply(seq_len(n), function(i) pts[c(i, i), , drop = FALSE]),
    rep(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_degenerate_mv <- function(x, ...){
  x[["x"]]
}

#' @export
median.dist_degenerate_mv <- mean.dist_degenerate_mv

#' @export
modes.dist_degenerate_mv <- function(x, ...){
  pts <- x[["x"]]
  pts <- if (is.numeric(pts) || is.logical(pts)) pts + 0 else matrix(NA_real_, nrow(pts), ncol(pts))
  lapply(seq_len(nrow(pts)), function(i) pts[i, , drop = FALSE])
}

#' @export
covariance.dist_degenerate_mv <- function(x, ...){
  k <- ncol(x[["x"]])
  rep_len(list(matrix(0, k, k)), nrow(x[["x"]]))
}

#' @export
variance.dist_degenerate_mv <- function(x, ...){
  pts <- x[["x"]]
  matrix(0, nrow(pts), ncol(pts))
}

#' @export
skewness.dist_degenerate_mv <- function(x, ...) {
  out <- variance.dist_degenerate_mv(x)
  out[] <- NA_real_
  out
}

#' @export
is_dist_discrete.dist_degenerate_mv <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))

#' @export
is_dist_degenerate.dist_degenerate_mv <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))

#' @export
kurtosis.dist_degenerate_mv <- skewness.dist_degenerate_mv

#' @export
n_variates.dist_degenerate_mv <- function(x, ...){
  rep_len(ncol(x[["x"]]), nrow(x[["x"]]))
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
modes.dist_degenerate <- function(x, ...){
  pts <- x[["x"]]
  if (!is.numeric(pts) && !is.logical(pts)) return(rep_len(list(NA_real_), vctrs::vec_size(x)))
  as.list(as.double(pts))
}

#' @export
covariance.dist_degenerate <- function(x, ...){
  rep(0, vctrs::vec_size(x))
}

#' @export
skewness.dist_degenerate <- function(x, ...) rep(NA_real_, vctrs::vec_size(x))

#' @export
kurtosis.dist_degenerate <- function(x, ...) rep(NA_real_, vctrs::vec_size(x))

#' @export
is_dist_discrete.dist_degenerate <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))

#' @export
is_dist_degenerate.dist_degenerate <- function(x, ...) rep_len(TRUE, vctrs::vec_size(x))
