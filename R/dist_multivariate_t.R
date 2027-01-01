#' The multivariate t-distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The multivariate t-distribution is a generalization of the univariate
#' Student's t-distribution to multiple dimensions. It is commonly used for
#' modeling heavy-tailed multivariate data and in robust statistics.
#'
#' @param df A numeric vector of degrees of freedom (must be positive).
#' @param mu The location vector of each distribution: a vector for one
#'   distribution, or a matrix with one row (or a list with one vector) for
#'   each distribution. Defaults to zero for each variate of `sigma`.
#' @param sigma The scale matrix of each distribution: a matrix for one
#'   distribution, or an n x k x k array (or a list of matrices) for n
#'   distributions.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_multivariate_t")`
#'
#'   In the following, let \eqn{\mathbf{X}} be a multivariate t random vector
#'   with degrees of freedom `df` = \eqn{\nu}, location parameter
#'   `mu` = \eqn{\boldsymbol{\mu}}, and scale matrix
#'   `sigma` = \eqn{\boldsymbol{\Sigma}}.
#'
#'   **Support**: \eqn{\mathbf{x} \in \mathbb{R}^k}, where \eqn{k} is the
#'   dimension of the distribution
#'
#'   **Mean**: \eqn{\boldsymbol{\mu}} for \eqn{\nu > 1}, undefined otherwise
#'
#'   **Covariance matrix**: 
#'   
#'   \deqn{
#'     \text{Cov}(\mathbf{X}) = \frac{\nu}{\nu - 2} \boldsymbol{\Sigma}
#'   }{
#'     Cov(X) = \nu / (\nu - 2) \Sigma
#'   }
#'   
#'   for \eqn{\nu > 2}, undefined otherwise
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(\mathbf{x}) = \frac{\Gamma\left(\frac{\nu + k}{2}\right)}
#'     {\Gamma\left(\frac{\nu}{2}\right) \nu^{k/2} \pi^{k/2}
#'     |\boldsymbol{\Sigma}|^{1/2}}
#'     \left[1 + \frac{1}{\nu}(\mathbf{x} - \boldsymbol{\mu})^T
#'     \boldsymbol{\Sigma}^{-1} (\mathbf{x} - \boldsymbol{\mu})\right]^{-\frac{\nu + k}{2}}
#'   }{
#'     f(x) = \Gamma((\nu + k)/2) / (\Gamma(\nu/2) \nu^(k/2) \pi^(k/2) |\Sigma|^(1/2))
#'     [1 + 1/\nu (x - \mu)^T \Sigma^(-1) (x - \mu)]^(-(\nu + k)/2)
#'   }
#'
#'   where \eqn{k} is the dimension of the distribution and \eqn{\Gamma(\cdot)} is
#'   the gamma function.
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(\mathbf{t}) = \int_{-\infty}^{t_1} \cdots \int_{-\infty}^{t_k} f(\mathbf{x}) \, d\mathbf{x}
#'   }{
#'     F(t) = integral_{-\infty}^{t_1} ... integral_{-\infty}^{t_k} f(x) dx
#'   }
#'
#'   This integral does not have a closed form solution and is approximated numerically.
#'
#'   **Quantile function**:
#'
#'   The equicoordinate quantile function finds \eqn{q} such that:
#'
#'   \deqn{
#'     P(X_1 \leq q, \ldots, X_k \leq q) = p
#'   }{
#'     P(X_1 <= q, ..., X_k <= q) = p
#'   }
#'
#'   This does not have a closed form solution and is approximated numerically.
#'
#'   The marginal quantile function for each dimension \eqn{i} is:
#'
#'   \deqn{
#'     Q_i(p) = \mu_i + \sqrt{\Sigma_{ii}} \cdot t_{\nu}^{-1}(p)
#'   }{
#'     Q_i(p) = \mu_i + sqrt(\Sigma_{ii}) * t_\nu^(-1)(p)
#'   }
#'
#'   where \eqn{t_{\nu}^{-1}(p)} is the quantile function of the univariate
#'   Student's t-distribution with \eqn{\nu} degrees of freedom, and
#'   \eqn{\Sigma_{ii}} is the \eqn{i}-th diagonal element of `sigma`.
#'
#' @seealso [mvtnorm::dmvt], [mvtnorm::pmvt], [mvtnorm::qmvt], [mvtnorm::rmvt]
#'
#' @examples
#' dist <- dist_multivariate_t(
#'   df = 5,
#'   mu = list(c(1, 2)),
#'   sigma = list(matrix(c(4, 2, 2, 3), ncol = 2))
#' )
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
#' @name dist_multivariate_t
#' @export
dist_multivariate_t <- function(df = 1, mu = 0, sigma) {
  check_required(sigma)
  df <- as_param_array(df, 0L, double())
  if (any(df <= 0, na.rm = TRUE)) {
    abort("Degrees of freedom must be positive.")
  }
  sigma <- as_param_array(sigma, 2L, double(), ragged = "list")
  mu <- if (missing(mu)) mv_default_mu(sigma) else as_param_array(mu, 1L, double(), ragged = "list")
  if (is.list(mu) || is.list(sigma)) {
    return(dist_by_shape(dist_multivariate_t, df = df, mu = mu, sigma = sigma))
  }
  args <- vec_recycle_common(df = df, mu = mu, sigma = sigma)
  vars <- inject(param_variates(!!!args[-1L]))
  new_dist(!!!lapply(args, unname), dimnames = vars, class = "dist_mvt")
}

#' @export
format.dist_mvt <- function(x, digits = 2, ...) {
  sprintf(
    "MVT[%i](%s)",
    rep_len(ncol(x[["mu"]]), nrow(x[["mu"]])),
    format(x[["df"]], digits = digits, ...)
  )
}

#' @export
density.dist_mvt <- function(x, at, ..., na.rm = FALSE) {
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  df <- x[["df"]]
  at <- mv_arg_rows(at, nrow(mu))
  vapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::dmvt(at[[i]], delta = mu[i, ], sigma = param_slice(sigma, i), df = df[i], log = FALSE, ...)
  }, numeric(1L))
}

#' @export
log_density.dist_mvt <- function(x, at, ..., na.rm = FALSE) {
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  df <- x[["df"]]
  at <- mv_arg_rows(at, nrow(mu))
  vapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::dmvt(at[[i]], delta = mu[i, ], sigma = param_slice(sigma, i), df = df[i], log = TRUE, ...)
  }, numeric(1L))
}

# `density()` and `generate()` have location `mu`, which is `type = "shifted"` for
# the probabilities and quantiles of mvtnorm (the default is a noncentral t)
#' @export
quantile.dist_mvt <- function(x, p, kind = c("marginal", "equicoordinate"),
                               ..., na.rm = FALSE, tail = "lower") {
  kind <- match.arg(kind)
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  df <- x[["df"]]
  n <- nrow(mu)
  if (kind == "marginal") {
    scale <- sqrt(param_diag(sigma))
    return(stats::qt(p, df = df, lower.tail = tail == "lower") * scale + mu)
  }
  require_package("mvtnorm")
  if (tail == "upper") p <- 1 - p
  p <- rep_len(p, n)
  q <- vapply(seq_len(n), function(i) {
    if (is.na(p[i])) return(NA_real_)
    if (p[i] == 0) return(-Inf) else if (p[i] == 1) return(Inf)
    mvtnorm::qmvt(p[i], delta = mu[i, ], sigma = param_slice(sigma, i), df = df[i], type = "shifted", ...)$quantile
  }, numeric(1L))
  matrix(q, n, ncol(mu))
}

#' @export
cdf.dist_mvt <- function(x, q, ..., na.rm = FALSE, tail = "lower") {
  require_package("mvtnorm")
  mu <- x[["mu"]]
  sigma <- x[["sigma"]]
  df <- x[["df"]]
  q <- mv_arg_rows(q, nrow(mu))
  p <- vapply(seq_len(nrow(mu)), function(i) {
    mvtnorm::pmvt(upper = as.numeric(q[[i]]), delta = mu[i, ], sigma = param_slice(sigma, i), df = df[i], type = "shifted", ...)[1]
  }, numeric(1L))
  # The upper tail of a multivariate distribution is the complement 1 - F(q)
  if (tail == "lower") p else 1 - p
}

#' @export
generate.dist_mvt <- function(x, times, ..., method = c("eigen", "svd", "chol"), na.rm = FALSE) {
  mu <- x[["mu"]]
  df <- x[["df"]]
  k <- ncol(mu)
  times <- vctrs::vec_recycle(times, nrow(mu))
  # The normal and chi-squared draws of each distribution are made in turn, for
  # the same draws as `mvtnorm::rmvt()` with a given seed. An infinite `df` is
  # the multivariate normal.
  w <- rep(1, sum(times))
  last <- cumsum(times)
  z <- vector("list", nrow(mu))
  for (i in which(times > 0L)) {
    z[[i]] <- stats::rnorm(times[i] * k)
    if (!is.infinite(df[i])) {
      w[seq.int(to = last[i], length.out = times[i])] <- stats::rchisq(times[i], df[i]) / df[i]
    }
  }
  z <- matrix(as.double(unlist(z)), ncol = k, byrow = TRUE)
  id <- rep(seq_len(nrow(mu)), times)
  draws <- mv_correlate(z, x[["sigma"]], id, match.arg(method)) / sqrt(w) + mu[id, , drop = FALSE]
  vctrs::vec_chop(draws, sizes = times)
}

#' @export
support.dist_mvt <- function(x, ...) {
  mv_support(x[["mu"]])
}

#' @export
mean.dist_mvt <- function(x, ...) {
  out <- x[["mu"]]
  undefined <- x[["df"]] <= 1
  if (any(undefined, na.rm = TRUE)) {
    warning("Mean is undefined for df <= 1")
    out[which(undefined), ] <- NA_real_
  }
  out
}

#' @export
median.dist_mvt <- function(x, ...) {
  x[["mu"]]
}

#' @export
modes.dist_mvt <- function(x, ...) {
  mu <- x[["mu"]]
  lapply(seq_len(nrow(mu)), function(i) mu[i, , drop = FALSE])
}

#' @export
covariance.dist_mvt <- function(x, ...) {
  df <- x[["df"]]
  if (any(df <= 2, na.rm = TRUE)) {
    warning("Covariance is undefined for df <= 2")
  }
  sigma <- x[["sigma"]]
  lapply(seq_along(df), function(i) {
    sigma <- param_slice(sigma, i)
    if (is.na(df[i]) || df[i] <= 2) sigma[] <- NA_real_ else sigma <- df[i] / (df[i] - 2) * sigma
    sigma
  })
}

#' @export
variance.dist_mvt <- function(x, ...) {
  df <- x[["df"]]
  if (any(df <= 2, na.rm = TRUE)) {
    warning("Covariance is undefined for df <= 2")
  }
  scale <- ifelse(is.na(df) | df <= 2, NA_real_, df / (df - 2))
  param_diag(x[["sigma"]]) * scale
}

#' @export
n_variates.dist_mvt <- function(x, ...) {
  rep_len(ncol(x[["mu"]]), nrow(x[["mu"]]))
}

#' @export
hdr.dist_mvt <- function(x, size = 95, ...) {
  df <- x[["df"]]
  k <- ncol(x[["mu"]])
  # The squared radius of the region, which is chi-squared for infinite `df`
  radius <- k * stats::qf(size / 100, k, df)
  threshold <- ifelse(
    is.infinite(df),
    -(k * log(2 * pi) + radius) / 2,
    lgamma((df + k) / 2) - lgamma(df / 2) - k / 2 * log(df * pi) - (df + k) / 2 * log1p(radius / df)
  ) - mv_log_det(x[["sigma"]]) / 2
  threshold[!is.finite(rowSums(x[["mu"]]))] <- NA_real_
  new_hdr(wrap_dist(list(x)), threshold, rep_len(size, length(df)))
}
