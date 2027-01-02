#' The multivariate normal distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The multivariate normal distribution is a generalization of the univariate
#' normal distribution to higher dimensions. It is widely used in multivariate
#' statistics and describes the joint distribution of multiple correlated
#' continuous random variables.
#'
#' @param mu The mean vector of each distribution: a vector for one
#'   distribution, or a matrix with one row (or a list with one vector) for
#'   each distribution. Defaults to zero for each variate of `sigma`.
#' @param sigma The variance-covariance matrix of each distribution: a matrix
#'   for one distribution, or an n x k x k array (or a list of matrices) for n
#'   distributions.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_multivariate_normal")`
#'
#'   In the following, let \eqn{\mathbf{X}} be a \eqn{k}-dimensional multivariate
#'   normal random variable with mean vector `mu` = \eqn{\boldsymbol{\mu}} and
#'   variance-covariance matrix `sigma` = \eqn{\boldsymbol{\Sigma}}.
#'
#'   **Support**: \eqn{\mathbf{x} \in \mathbb{R}^k}
#'
#'   **Mean**: \eqn{\boldsymbol{\mu}}
#'
#'   **Variance-covariance matrix**: \eqn{\boldsymbol{\Sigma}}
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(\mathbf{x}) = \frac{1}{(2\pi)^{k/2} |\boldsymbol{\Sigma}|^{1/2}}
#'     \exp\left(-\frac{1}{2}(\mathbf{x} - \boldsymbol{\mu})^T
#'     \boldsymbol{\Sigma}^{-1}(\mathbf{x} - \boldsymbol{\mu})\right)
#'   }{
#'     f(x) = 1 / ((2\pi)^(k/2) |\Sigma|^(1/2))
#'     exp(-1/2 (x - \mu)^T \Sigma^(-1) (x - \mu))
#'   }
#'
#'   where \eqn{|\boldsymbol{\Sigma}|}{|\Sigma|} is the determinant of
#'   \eqn{\boldsymbol{\Sigma}}{\Sigma}.
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     P(\mathbf{X} \le \mathbf{q}) = P(X_1 \le q_1, \ldots, X_k \le q_k)
#'   }{
#'     P(X \le q) = P(X_1 \le q_1, ..., X_k \le q_k)
#'   }
#'
#'   The c.d.f. does not have a closed-form expression and is computed numerically.
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     M(\mathbf{t}) = E(e^{\mathbf{t}^T \mathbf{X}}) =
#'     \exp\left(\mathbf{t}^T \boldsymbol{\mu} + \frac{1}{2}\mathbf{t}^T
#'     \boldsymbol{\Sigma} \mathbf{t}\right)
#'   }{
#'     M(t) = E(e^(t^T X)) = exp(t^T \mu + 1/2 t^T \Sigma t)
#'   }
#'
#' @seealso [mvtnorm::dmvnorm()], [mvtnorm::pmvnorm()], [mvtnorm::qmvnorm()],
#'   [mvtnorm::rmvnorm()]
#'
#' @examples
#' dist <- dist_multivariate_normal(mu = list(c(1,2)), sigma = list(matrix(c(4,2,2,3), ncol=2)))
#' dimnames(dist) <- c("x", "y")
#' dist
#'
#' @examplesIf requireNamespace("mvtnorm", quietly = TRUE)
#' mean(dist)
#' variance(dist)
#' support(dist)
#' generate(dist, 10)
#'
#' density(dist, cbind(2, 1))
#' density(dist, cbind(2, 1), log = TRUE)
#'
#' cdf(dist, cbind(4, 4))
#'
#' quantile(dist, 0.7, kind = "equicoordinate")
#' quantile(dist, 0.7, kind = "marginal")
#'
#' @export
dist_multivariate_normal <- function(mu = 0, sigma){
  check_required(sigma)
  sigma <- as_param_array(sigma, 2L, double(), ragged = "list")
  mu <- if (missing(mu)) mv_default_mu(sigma) else as_param_array(mu, 1L, double(), ragged = "list")
  if (is.list(mu) || is.list(sigma)) {
    return(dist_by_shape(dist_multivariate_normal, mu = mu, sigma = sigma))
  }
  args <- vec_recycle_common(mu = mu, sigma = sigma)
  vars <- inject(param_variates(!!!args))
  new_dist(!!!lapply(args, unname), dimnames = vars, class = "dist_mvnorm")
}

#' @export
format.dist_mvnorm <- function(x, digits = 2, ...){
  mu <- x[["mu"]]
  sprintf("MVN[%i]", rep_len(ncol(mu), nrow(mu)))
}

# The default `mu` is zero for each variate of `sigma`, which is an n x k x k
# array or a ragged list (see `as_param_array()`)
mv_default_mu <- function(sigma) {
  if (is.list(sigma)) {
    return(lapply(sigma, function(s) if (!is.null(s)) numeric(ncol(s))))
  }
  matrix(0, nrow(sigma), ncol(sigma))
}

# Rows of a recycled argument (`n` rows, or 1 row to be shared by all)
mv_arg_rows <- function(arg, n){
  arg <- as.matrix(arg)
  lapply(if (nrow(arg) == 1L) rep_len(1L, n) else seq_len(n), function(i) arg[i, ])
}

# The density at one point for each of `n` distributions, whose parameters are
# arrays with `n` rows. `.f(at, i)` gives the density of the `i`-th distribution
# at the rows of `at`, and is called once for the points of each distinct
# distribution (which are repeated to evaluate them at many points).
mv_density <- function(at, params, .f){
  n <- nrow(params[[1L]])
  at <- as.matrix(at)
  loc <- list(1L)
  if (n != 1L) {
    loc <- vctrs::vec_group_loc(do.call(cbind, lapply(params, matrix, nrow = n)))$loc
  }
  out <- numeric(n)
  for (i in loc) {
    rows <- if (nrow(at) == 1L) rep_len(1L, length(i)) else i
    out[i] <- .f(at[rows, , drop = FALSE], i[1L])
  }
  out
}

mv_support <- function(mu){
  n <- nrow(mu)
  k <- ncol(mu)
  new_support_region(
    rep_len(list(matrix(numeric(), nrow = 0L, ncol = k)), n),
    rep_len(list(matrix(c(-Inf, Inf), nrow = 2L, ncol = k)), n),
    rep_len(list(c(FALSE, FALSE)), n)
  )
}

#' @export
density.dist_mvnorm <- function(x, at, ..., na.rm = FALSE){
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  mv_density(at, list(mu, sigma), function(at, i) {
    mvtnorm::dmvnorm(at, mu[i, ], param_slice(sigma, i))
  })
}

#' @export
log_density.dist_mvnorm <- function(x, at, ..., na.rm = FALSE){
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  mv_density(at, list(mu, sigma), function(at, i) {
    mvtnorm::dmvnorm(at, mu[i, ], param_slice(sigma, i), log = TRUE)
  })
}

#' @export
quantile.dist_mvnorm <- function(x, p, kind = c("marginal", "equicoordinate"),
                                 ..., type = lifecycle::deprecated(), na.rm = FALSE,
                                 tail = "lower"){
  if (lifecycle::is_present(type)) {
    lifecycle::deprecate_warn(
      "0.6.0", "quantile.dist_mvnorm(type)", "quantile.dist_mvnorm(kind)",
      # Force removal of the 'contact author' footer since it doesn't work here.
      user_env = .GlobalEnv
    )
    kind <- type
  }
  kind <- match.arg(kind)
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  n <- nrow(mu)
  if (kind == "marginal") {
    return(stats::qnorm(
      p, mean = mu, sd = sqrt(param_diag(sigma)), ...,
      lower.tail = tail == "lower"
    ))
  }
  require_package("mvtnorm")
  if (tail == "upper") p <- 1 - p
  p <- rep_len(p, n)
  q <- vapply(seq_len(n), function(i) {
    if (is.na(p[i])) return(NA_real_)
    if (p[i] == 0) return(-Inf) else if (p[i] == 1) return(Inf)
    mvtnorm::qmvnorm(p[i], mean = mu[i, ], sigma = param_slice(sigma, i), ...)$quantile
  }, numeric(1L))
  matrix(q, n, ncol(mu))
}

#' @export
cdf.dist_mvnorm <- function(x, q, ..., na.rm = FALSE, tail = "lower"){
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  q <- mv_arg_rows(q, nrow(mu))
  p <- vapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::pmvnorm(upper = as.numeric(q[[i]]), mean = mu[i, ], sigma = param_slice(sigma, i), ...)[1]
  }, numeric(1L))
  # The upper tail of a multivariate distribution is the complement 1 - F(q)
  if (tail == "lower") p else 1 - p
}

#' @export
generate.dist_mvnorm <- function(x, times, ..., method = c("eigen", "svd", "chol"), na.rm = FALSE){
  mu <- x[["mu"]]
  times <- vctrs::vec_recycle(times, nrow(mu))
  z <- matrix(stats::rnorm(sum(times) * ncol(mu)), ncol = ncol(mu), byrow = TRUE)
  id <- rep(seq_len(nrow(mu)), times)
  draws <- mv_correlate(z, x[["sigma"]], id, match.arg(method)) + mu[id, , drop = FALSE]
  vctrs::vec_chop(draws, sizes = times)
}

# Give the rows of independent standard normal draws `z` the covariance matrix
# `sigma[id, , ]`. Each distinct matrix is factorised once, as in
# `mvtnorm::rmvnorm()`.
mv_correlate <- function(z, sigma, id, method) {
  k <- ncol(z)
  flat <- matrix(sigma, nrow(sigma), k * k)
  asym <- rowSums(abs(flat - flat[, t(matrix(seq_len(k * k), k)), drop = FALSE]))
  if (any(asym > sqrt(.Machine$double.eps) * rowSums(abs(flat)), na.rm = TRUE)) {
    abort("`sigma` must be a symmetric matrix.")
  }
  loc <- vctrs::vec_group_loc(vctrs::vec_group_id(flat)[id])$loc
  for (i in loc) {
    s <- matrix(flat[id[i[1L]], ], k, k)
    z[i, ] <- z[i, , drop = FALSE] %*% mv_factor(s, method)
  }
  z
}

# A matrix `R` where `crossprod(R)` is `sigma`
mv_factor <- function(sigma, method) {
  if (method == "chol") {
    R <- chol(sigma, pivot = TRUE)
    return(R[, order(attr(R, "pivot")), drop = FALSE])
  }
  if (method == "svd") {
    s <- svd(sigma)
    return(t(s$v %*% (t(s$u) * sqrt(pmax(s$d, 0)))))
  }
  ev <- eigen(sigma, symmetric = TRUE)
  if (!all(ev$values >= -sqrt(.Machine$double.eps) * abs(ev$values[1L]))) {
    warn("`sigma` is numerically not positive semidefinite.")
  }
  t(ev$vectors %*% (t(ev$vectors) * sqrt(pmax(ev$values, 0))))
}

#' @export
support.dist_mvnorm <- function(x, ...) {
  mv_support(x[["mu"]])
}

#' @export
mean.dist_mvnorm <- function(x, ...){
  x[["mu"]]
}

#' @export
median.dist_mvnorm <- mean.dist_mvnorm

#' @export
modes.dist_mvnorm <- function(x, ...) {
  mu <- x[["mu"]]
  lapply(seq_len(nrow(mu)), function(i) mu[i, , drop = FALSE])
}

#' @export
covariance.dist_mvnorm <- function(x, ...){
  sigma <- x[["sigma"]]
  lapply(seq_len(nrow(sigma)), param_slice, x = sigma)
}

#' @export
is_dist_degenerate.dist_mvnorm <- function(x, ...) rowSums(param_diag(x[["sigma"]]) != 0) == 0

#' @export
variance.dist_mvnorm <- function(x, ...){
  param_diag(x[["sigma"]])
}

#' @export
n_variates.dist_mvnorm <- function(x, ...){
  rep_len(ncol(x[["mu"]]), nrow(x[["mu"]]))
}

#' @export
hdr.dist_mvnorm <- function(x, size = 95, ...){
  k <- ncol(x[["mu"]])
  threshold <- -(k * log(2 * pi) + mv_log_det(x[["sigma"]]) + stats::qchisq(size / 100, k)) / 2
  threshold[!is.finite(rowSums(x[["mu"]]))] <- NA_real_
  new_hdr(wrap_dist(list(x)), threshold, rep_len(size, nrow(x[["mu"]])))
}

# The log determinant of each `sigma`, which is `NA` if there is no density
mv_log_det <- function(sigma) {
  out <- vapply(seq_len(nrow(sigma)), function(i) {
    s <- param_slice(sigma, i)
    if (anyNA(s)) return(NA_real_)
    R <- tryCatch(chol(s), error = function(e) NULL)
    if (is.null(R)) NaN else 2 * sum(log(diag(R)))
  }, numeric(1L))
  if (any(is.nan(out))) {
    warn("Cannot compute the highest density region if `sigma` is not positive definite, returning `NA`.")
  }
  out[is.nan(out)] <- NA_real_
  out
}
