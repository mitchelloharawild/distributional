# Chains of normal distributions with linear dependence
#
# The shared methods of the ARIMA and additive ETS distributions. A chain is one
# multivariate distribution with a variate for each step, where each step is
#
#   y_t = mu_t + e_t + psi_1 e_{t-1} + psi_2 e_{t-2} + ..., e_t ~ N(0, sigma^2)
#
# with the parameters:
#
# * `mu`: the mean of each step (n x h).
# * `psi`: the effect of an innovation after 0, ..., h - 1 steps (n x h, with
#   `psi[, 1] = 1`).
# * `sigma`: the standard deviation of the innovations.
# * `model`: the name of the model, for `format()`.

# Build chains from lists with the `mu` and `psi` of each distribution (`NULL`
# for missing distributions), which can have different numbers of steps. A chain
# of one step is a normal distribution.
new_linear_chain <- function(mu, psi, sigma, model, class) {
  dist_by_shape(function(mu, psi, sigma, model) {
    mu <- do.call(rbind, mu)
    if (ncol(mu) == 1L) return(dist_normal(mu[, 1L], sigma))
    new_dist(
      mu = mu, psi = do.call(rbind, psi), sigma = sigma, model = model,
      class = c(class, "dist_linear_chain")
    )
  }, mu = mu, psi = psi, sigma = sigma, model = model)
}

# The h x h matrix of the effects of the innovations (columns) on each step
# (rows) of the `i`-th chain
chain_psi <- function(x, i) {
  psi <- x[["psi"]][i, ]
  h <- length(psi)
  lag <- outer(seq_len(h), seq_len(h), `-`)
  matrix(ifelse(lag >= 0, psi[abs(lag) + 1L], 0), h, h)
}

# The standard deviation of each step, as an n x h matrix
chain_sd <- function(x) {
  psi <- x[["psi"]]
  matrix(sqrt(t(apply(psi^2, 1L, cumsum))), nrow(psi), ncol(psi)) * x[["sigma"]]
}

# The multivariate normal distributions of the chains, as a family record
chain_as_mvnorm <- function(x) {
  dist_multivariate_normal(x[["mu"]], covariance(x))@x[[1L]]
}

#' @export
format.dist_linear_chain <- function(x, ...) {
  sprintf("%s[%i]", x[["model"]], ncol(x[["mu"]]))
}

#' @export
n_variates.dist_linear_chain <- function(x, ...) {
  rep_len(ncol(x[["mu"]]), nrow(x[["mu"]]))
}

#' @export
log_density.dist_linear_chain <- function(x, at, ...) {
  mu <- x[["mu"]]
  at <- mv_arg_rows(at, nrow(mu))
  vapply(seq_len(nrow(mu)), function(i) {
    e <- forwardsolve(chain_psi(x, i), at[[i]] - mu[i, ])
    sum(stats::dnorm(e, sd = x[["sigma"]][i], log = TRUE))
  }, numeric(1L))
}

#' @export
density.dist_linear_chain <- function(x, at, ...) {
  exp(log_density(x, at, ...))
}

#' @export
cdf.dist_linear_chain <- function(x, q, ...) {
  cdf(chain_as_mvnorm(x), q, ...)
}

#' @export
quantile.dist_linear_chain <- function(x, p, kind = c("marginal", "equicoordinate"), ..., tail = "lower") {
  kind <- match.arg(kind)
  if (kind == "equicoordinate") {
    return(quantile(chain_as_mvnorm(x), p, kind = kind, ..., tail = tail))
  }
  stats::qnorm(p, mean = x[["mu"]], sd = chain_sd(x), lower.tail = tail == "lower")
}

#' @export
generate.dist_linear_chain <- function(x, times, ...) {
  mu <- x[["mu"]]
  h <- ncol(mu)
  times <- vctrs::vec_recycle(times, nrow(mu))
  lapply(seq_len(nrow(mu)), function(i) {
    e <- matrix(stats::rnorm(times[[i]] * h, sd = x[["sigma"]][i]), ncol = h)
    sweep(tcrossprod(e, chain_psi(x, i)), 2L, mu[i, ], `+`)
  })
}

#' @export
support.dist_linear_chain <- function(x, ...) {
  mv_support(x[["mu"]])
}

#' @export
mean.dist_linear_chain <- function(x, ...) {
  x[["mu"]]
}

#' @export
median.dist_linear_chain <- mean.dist_linear_chain

#' @export
covariance.dist_linear_chain <- function(x, ...) {
  lapply(seq_len(nrow(x[["mu"]])), function(i) {
    tcrossprod(chain_psi(x, i)) * x[["sigma"]][i]^2
  })
}

#' @export
variance.dist_linear_chain <- function(x, ...) {
  chain_sd(x)^2
}

#' @export
record_marginals.dist_linear_chain <- function(x, j, ...) {
  dist_normal(x[["mu"]][1L, j], chain_sd(x)[1L, j])
}

#' @export
joint_marginal.dist_linear_chain <- function(x, j, ...) {
  joint_marginal(chain_as_mvnorm(x), j, ...)
}

#' @export
gaussian_moments.dist_linear_chain <- function(x) {
  list(mu = x[["mu"]][1L, ], sigma = covariance(x)[[1L]])
}
