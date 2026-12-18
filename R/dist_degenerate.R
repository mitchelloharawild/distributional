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
#'   or character), or a list of equal-length atomic vectors for multivariate
#'   distributions (variates are named by the first vector).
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
  # A plain list gives multivariate distributions, as `mu` of
  # `dist_multivariate_normal()`
  if (is.list(x) && !is.object(x)) {
    return(dist_degenerate_mv(x))
  }
  new_dist(x = x, class = "dist_degenerate")
}

# Multivariate degenerate distributions are stored with each point as a vector
# in a list field, as `mu` of `dist_multivariate_normal()`. The points can be
# of any atomic type that can be held in an array, but share a single type.
dist_degenerate_mv <- function(x){
  type_ok <- function(z) is.atomic(z) && !is.object(z) && !is.null(z) && !is.raw(z)
  if (!all(vapply(x, type_ok, logical(1L)))) {
    abort("The values of a multivariate degenerate distribution must be atomic vectors (such as numeric, logical, character or complex), not factors, dates or other classes.")
  }
  if (length(unique(lengths(x))) > 1L) {
    abort("All values of a multivariate degenerate distribution must have the same length.")
  }
  vars <- if (length(x)) names(x[[1L]])
  common <- vctrs::vec_ptype_common(!!!unname(x))
  x <- lapply(unname(x), function(z) {
    z <- vctrs::vec_cast(z, common)
    names(z) <- NULL
    z
  })
  new_dist(x = x, dimnames = vars, class = "dist_degenerate_mv")
}

# Stack vectors as the rows of a matrix of their common type
degen_stack <- function(rows){
  k <- max(lengths(rows), 0L)
  ptype <- vctrs::vec_ptype_common(!!!rows, .ptype = logical())
  out <- matrix(vctrs::vec_init(ptype), nrow = length(rows), ncol = k)
  for (i in seq_along(rows)) out[i, ] <- rows[[i]]
  out
}

# The c.d.f is defined for values with an ordering
degen_mv_ordered <- function(x){
  is.numeric(x) || is.logical(x)
}

#' @export
format.dist_degenerate_mv <- function(x, digits = 3, ...){
  pts <- mv_field(x, "x")
  vapply(pts, function(z) {
    if (length(z) <= 3L) {
      z <- if (is.character(z)) ifelse(is.na(z), "NA", z) else format(z, digits = digits, trim = TRUE, ...)
      paste0("(", paste(z, collapse = ", "), ")")
    } else {
      sprintf("Degen[%i]", length(z))
    }
  }, character(1L))
}

#' @export
density.dist_degenerate_mv <- function(x, at, ...){
  pts <- mv_field(x, "x")
  at <- mv_arg_rows(at, length(pts))
  vapply(seq_along(pts), function(i) {
    if (anyNA(pts[[i]]) || anyNA(at[[i]])) return(NA_real_)
    as.numeric(all(at[[i]] == pts[[i]]))
  }, numeric(1L))
}

#' @export
cdf.dist_degenerate_mv <- function(x, q, ..., tail = "lower"){
  pts <- mv_field(x, "x")
  if (length(pts) && !degen_mv_ordered(pts[[1L]])) {
    abort("The c.d.f of a multivariate degenerate distribution is only defined for numeric or logical values.")
  }
  q <- mv_arg_rows(q, length(pts))
  p <- vapply(seq_along(pts), function(i) {
    if (anyNA(pts[[i]]) || anyNA(q[[i]])) return(NA_real_)
    as.numeric(all(q[[i]] >= pts[[i]]))
  }, numeric(1L))
  # The upper tail of a multivariate distribution is the complement 1 - F(q)
  if (tail == "lower") p else 1 - p
}

#' @export
quantile.dist_degenerate_mv <- function(x, p, kind = c("marginal", "equicoordinate"),
                                        ..., tail = "lower"){
  kind <- match.arg(kind)
  out <- degen_stack(mv_field(x, "x"))
  p <- rep_len(p, nrow(out))
  # Out of range probabilities are undefined (`NaN` for numbers)
  out[!is.na(p) & (p < 0 | p > 1), ] <- if (is.double(out)) NaN else NA
  out
}

#' @export
generate.dist_degenerate_mv <- function(x, times, ...){
  pts <- mv_field(x, "x")
  times <- rep_len(times, length(pts))
  lapply(seq_along(pts), function(i) {
    matrix(pts[[i]], nrow = times[i], ncol = length(pts[[i]]), byrow = TRUE)
  })
}

#' @export
support.dist_degenerate_mv <- function(x, ...) {
  pts <- mv_field(x, "x")
  new_support_region(
    lapply(pts, function(m) matrix(m[0L], nrow = 0L, ncol = length(m))),
    lapply(pts, function(m) matrix(rep(m, each = 2L), nrow = 2L, ncol = length(m))),
    rep(list(c(TRUE, TRUE)), length(pts))
  )
}

#' @export
mean.dist_degenerate_mv <- function(x, ...){
  degen_stack(mv_field(x, "x"))
}

#' @export
median.dist_degenerate_mv <- mean.dist_degenerate_mv

#' @export
covariance.dist_degenerate_mv <- function(x, ...){
  lapply(mv_field(x, "x"), function(z) matrix(0, length(z), length(z)))
}

#' @export
variance.dist_degenerate_mv <- function(x, ...){
  out <- degen_stack(mv_field(x, "x"))
  matrix(0, nrow(out), ncol(out))
}

#' @export
skewness.dist_degenerate_mv <- function(x, ...) {
  out <- variance.dist_degenerate_mv(x)
  out[] <- NA_real_
  out
}

#' @export
kurtosis.dist_degenerate_mv <- skewness.dist_degenerate_mv

#' @export
dim.dist_degenerate_mv <- function(x){
  length(mv_field(x, "x")[[1L]])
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

# The list of `n` parameter vectors of a multivariate degenerate distribution.
mv_field <- function(x, name){
  as.list(vctrs::field(x, name))
}
