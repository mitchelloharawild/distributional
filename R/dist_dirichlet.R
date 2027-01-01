#' The Dirichlet distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The Dirichlet distribution is a multivariate generalisation of the Beta
#' distribution. It is the conjugate prior of the Categorical and Multinomial
#' distributions, and describes a probability distribution over the
#' \eqn{(k-1)}-simplex — the set of \eqn{k}-dimensional vectors whose
#' components are non-negative and sum to one.
#'
#' @param alpha The concentration vector of each distribution: a vector for
#'   one distribution, or a matrix with one row (or a list with one vector) for
#'   each distribution.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_dirichlet")`
#'
#'   In the following, let \eqn{\mathbf{X} = (X_1, \ldots, X_k)} be a
#'   Dirichlet random variable with concentration parameter
#'   `alpha` = \eqn{\boldsymbol{\alpha} = (\alpha_1, \ldots, \alpha_k)},
#'   where each \eqn{\alpha_i > 0}.
#'
#'   **Support**: \eqn{\mathbf{x}} on the \eqn{(k-1)}-simplex,
#'   i.e. \eqn{x_i \geq 0} and \eqn{\sum_{i=1}^k x_i = 1}.
#'
#'   **Mean**: \eqn{E(X_i) = \frac{\alpha_i}{\alpha_0}} where
#'   \eqn{\alpha_0 = \sum_{i=1}^k \alpha_i}.
#'
#'   **Variance**:
#'
#'   \deqn{
#'     \mathrm{Var}(X_i) = \frac{\alpha_i(\alpha_0 - \alpha_i)}{\alpha_0^2(\alpha_0 + 1)}
#'   }{
#'     Var(X_i) = alpha_i * (alpha_0 - alpha_i) / (alpha_0^2 * (alpha_0 + 1))
#'   }
#'
#'   **Covariance**:
#'
#'   \deqn{
#'     \mathrm{Cov}(X_i, X_j) = \frac{-\alpha_i \alpha_j}{\alpha_0^2(\alpha_0 + 1)}, \quad i \neq j
#'   }{
#'     Cov(X_i, X_j) = -alpha_i * alpha_j / (alpha_0^2 * (alpha_0 + 1)), i != j
#'   }
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(\mathbf{x}) = \frac{1}{B(\boldsymbol{\alpha})}
#'     \prod_{i=1}^k x_i^{\alpha_i - 1}
#'   }{
#'     f(x) = 1 / B(alpha) * prod(x_i^(alpha_i - 1))
#'   }
#'
#'   where \eqn{B(\boldsymbol{\alpha}) = \frac{\prod_{i=1}^k \Gamma(\alpha_i)}{\Gamma(\alpha_0)}}
#'   is the multivariate Beta function.
#'
#' @seealso [LaplacesDemon::ddirichlet()], [LaplacesDemon::rdirichlet()]
#'
#' @examples
#' dist <- dist_dirichlet(alpha = list(c(2, 5, 3)))
#' dist
#'
#' @examplesIf requireNamespace("LaplacesDemon", quietly = TRUE)
#' mean(dist)
#' variance(dist)
#' support(dist)
#' generate(dist, 10)
#'
#' density(dist, cbind(0.2, 0.5, 0.3))
#' density(dist, cbind(0.2, 0.5, 0.3), log = TRUE)
#'
#' @name dist_dirichlet
#' @export
dist_dirichlet <- function(alpha) {
  alpha <- as_param_array(alpha, 1L, double(), ragged = "list")
  if (is.list(alpha)) return(dist_by_shape(dist_dirichlet, alpha = alpha))
  vars <- param_variates(alpha = alpha)
  new_dist(alpha = unname(alpha), dimnames = vars, class = "dist_dirichlet")
}

#' @export
format.dist_dirichlet <- function(x, digits = 2, ...) {
  alpha <- x[["alpha"]]
  sprintf("Dirichlet[%i]", rep_len(ncol(alpha), nrow(alpha)))
}

#' @export
density.dist_dirichlet <- function(x, at, ..., na.rm = FALSE) {
  require_package("LaplacesDemon")
  if (is.list(at)) return(vapply(at, density, numeric(1L), x = x, ...))
  alpha <- x[["alpha"]]
  vapply(seq_len(nrow(alpha)), function(i) {
    LaplacesDemon::ddirichlet(as.numeric(multi_row(at, i)), alpha[i, ])
  }, numeric(1L))
}

#' @export
log_density.dist_dirichlet <- function(x, at, ..., na.rm = FALSE) {
  require_package("LaplacesDemon")
  if (is.list(at)) return(vapply(at, log_density, numeric(1L), x = x, ...))
  alpha <- x[["alpha"]]
  vapply(seq_len(nrow(alpha)), function(i) {
    LaplacesDemon::ddirichlet(as.numeric(multi_row(at, i)), alpha[i, ], log = TRUE)
  }, numeric(1L))
}

#' @export
generate.dist_dirichlet <- function(x, times, ..., na.rm = FALSE) {
  alpha <- x[["alpha"]]
  n <- nrow(alpha)
  k <- ncol(alpha)
  # Normalised gamma draws, made for each category of a distribution in turn
  size <- rep(times, each = k)
  g <- stats::rgamma(sum(size), rep(as.vector(t(alpha)), size))
  first <- cumsum(times) - times + 1L
  row <- sequence(size, from = rep(first, each = k))
  col <- rep(rep(seq_len(k), n), size)
  draws <- matrix(0, sum(times), k)
  draws[cbind(row, col)] <- g
  vctrs::vec_chop(draws / rowSums(draws), sizes = times)
}

#' @export
mean.dist_dirichlet <- function(x, ...) {
  alpha <- x[["alpha"]]
  alpha / rowSums(alpha)
}

#' @export
quantile.dist_dirichlet <- function(x, p, kind = c("marginal", "equicoordinate"), ..., tail = "lower") {
  if (match.arg(kind) == "equicoordinate") {
    abort("Equicoordinate quantiles of the Dirichlet distribution are not supported.")
  }
  # Marginal quantiles, as each component is Beta(alpha[i], alpha_0 - alpha[i])
  alpha <- x[["alpha"]]
  p <- vec_recycle(p, nrow(alpha))
  out <- alpha
  out[] <- stats::qbeta(p, alpha, rowSums(alpha) - alpha, lower.tail = tail == "lower")
  out
}

#' @export
modes.dist_dirichlet <- function(x, ...) {
  alpha <- x[["alpha"]]
  if (any(alpha <= 1, na.rm = TRUE)) {
    abort("The modes of a Dirichlet distribution are only supported if all `alpha` are above 1.")
  }
  out <- (alpha - 1) / (rowSums(alpha) - ncol(alpha))
  lapply(seq_len(nrow(out)), function(i) out[i, , drop = FALSE])
}

#' @export
variance.dist_dirichlet <- function(x, ...) {
  alpha <- x[["alpha"]]
  alpha_0 <- rowSums(alpha)
  alpha * (alpha_0 - alpha) / (alpha_0^2 * (alpha_0 + 1))
}

#' @export
covariance.dist_dirichlet <- function(x, ...) {
  alpha <- x[["alpha"]]
  lapply(seq_len(nrow(alpha)), function(i) {
    alpha <- alpha[i, ]
    alpha_0 <- sum(alpha)
    sigma <- -tcrossprod(alpha) / (alpha_0^2 * (alpha_0 + 1))
    diag(sigma) <- alpha * (alpha_0 - alpha) / (alpha_0^2 * (alpha_0 + 1))
    sigma
  })
}

#' @export
support.dist_dirichlet <- function(x, ...) {
  alpha <- x[["alpha"]]
  n <- nrow(alpha)
  new_support_region(
    rep_len(list(matrix(0, nrow = 1, ncol = ncol(alpha))), n),
    rep_len(list(c(0, 1)), n),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
n_variates.dist_dirichlet <- function(x, ...) {
  rep_len(ncol(x[["alpha"]]), nrow(x[["alpha"]]))
}
