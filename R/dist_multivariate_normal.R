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
#'   each distribution.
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
dist_multivariate_normal <- function(mu = 0, sigma = diag(1)){
  mu <- as_param_array(mu, 1L, double(), ragged = "list")
  sigma <- as_param_array(sigma, 2L, double(), ragged = "list")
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

# Rows of a recycled argument (`n` rows, or 1 row to be shared by all)
mv_arg_rows <- function(arg, n){
  arg <- as.matrix(arg)
  lapply(if (nrow(arg) == 1L) rep_len(1L, n) else seq_len(n), function(i) arg[i, ])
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

# The list of `n` parameter vectors/matrices of a multivariate distribution.
# `x[["mu"]]` unwraps a size 1 list field, so the field is read directly.
mv_field <- function(x, name){
  as.list(vctrs::field(x, name))
}

# Stack vectors as the rows of a matrix. Distributions of different
# dimensionality are padded with `NA` up to the largest dimension.
mv_stack <- function(rows){
  k <- max(lengths(rows), 0L)
  out <- matrix(NA_real_, nrow = length(rows), ncol = k)
  for (i in seq_along(rows)) out[i, seq_along(rows[[i]])] <- rows[[i]]
  out
}

#' @export
density.dist_mvnorm <- function(x, at, ..., na.rm = FALSE){
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  at <- mv_arg_rows(at, nrow(mu))
  vapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::dmvnorm(at[[i]], mu[i, ], param_slice(sigma, i))
  }, numeric(1L))
}

#' @export
log_density.dist_mvnorm <- function(x, at, ..., na.rm = FALSE){
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  at <- mv_arg_rows(at, nrow(mu))
  vapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::dmvnorm(at[[i]], mu[i, ], param_slice(sigma, i), log = TRUE)
  }, numeric(1L))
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
generate.dist_mvnorm <- function(x, times, ..., na.rm = FALSE){
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  times <- rep_len(times, nrow(mu))
  lapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::rmvnorm(times[i], mu[i, ], param_slice(sigma, i), ...)
  })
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
covariance.dist_mvnorm <- function(x, ...){
  sigma <- x[["sigma"]]
  lapply(seq_len(nrow(sigma)), param_slice, x = sigma)
}

#' @export
variance.dist_mvnorm <- function(x, ...){
  param_diag(x[["sigma"]])
}

#' @export
dim.dist_mvnorm <- function(x){
  ncol(x[["mu"]])
}
