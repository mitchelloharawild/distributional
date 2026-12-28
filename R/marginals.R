# The marginal distribution of each variate `j` of a single multivariate
# distribution (a family record of size 1), as a distribution vector of
# univariate distributions with the size of `j`.
marginals <- function(x, j, ...) {
  UseMethod("marginals")
}

#' @export
marginals.dist_default <- function(x, j, ...) {
  cli::cli_abort(
    "The marginal distributions of {.val {format(x)}} are not yet supported.",
    call = NULL
  )
}

#' @export
marginals.dist_mvnorm <- function(x, j, ...) {
  dist_normal(x[["mu"]][1L, j], sqrt(param_diag(x[["sigma"]])[1L, j]))
}

#' @export
marginals.dist_mvt <- function(x, j, ...) {
  dist_student_t(x[["df"]], x[["mu"]][1L, j], sqrt(param_diag(x[["sigma"]])[1L, j]))
}

#' @export
marginals.dist_multinomial <- function(x, j, ...) {
  dist_binomial(x[["s"]], x[["p"]][1L, j])
}

#' @export
marginals.dist_dirichlet <- function(x, j, ...) {
  alpha <- x[["alpha"]][1L, ]
  dist_beta(alpha[j], sum(alpha) - alpha[j])
}

#' @export
marginals.dist_degenerate_mv <- function(x, j, ...) {
  dist_degenerate(x[["x"]][1L, j])
}

#' @export
marginals.dist_sample <- function(x, j, ...) {
  draws <- param_slice(x[["x"]], 1L)
  dist_sample(lapply(j, function(k) draws[, k]))
}

#' @export
marginals.dist_mixture <- function(x, j, ...) {
  comps <- field(x, "dist")[[1L]]
  marg <- lapply(seq_along(comps), function(k) marginals(dist_elem(comps, k), j))
  do.call(dist_mixture, c(marg, list(weights = field(x, "w")[[1L]])))
}

