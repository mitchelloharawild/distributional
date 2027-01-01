# The marginal distribution of each variate `j` of a single multivariate
# distribution (a family record of size 1), as a distribution vector of
# univariate distributions with the size of `j`.
record_marginals <- function(x, j, ...) {
  UseMethod("record_marginals")
}

#' @export
record_marginals.dist_default <- function(x, j, ...) {
  cli::cli_abort(
    "The marginal distributions of {.val {format(x)}} are not yet supported.",
    call = NULL
  )
}

#' @export
record_marginals.dist_mvnorm <- function(x, j, ...) {
  dist_normal(x[["mu"]][1L, j], sqrt(param_diag(x[["sigma"]])[1L, j]))
}

#' @export
record_marginals.dist_mvt <- function(x, j, ...) {
  dist_student_t(x[["df"]], x[["mu"]][1L, j], sqrt(param_diag(x[["sigma"]])[1L, j]))
}

#' @export
record_marginals.dist_multinomial <- function(x, j, ...) {
  dist_binomial(x[["s"]], x[["p"]][1L, j])
}

#' @export
record_marginals.dist_dirichlet <- function(x, j, ...) {
  alpha <- x[["alpha"]][1L, ]
  dist_beta(alpha[j], sum(alpha) - alpha[j])
}

#' @export
record_marginals.dist_degenerate_mv <- function(x, j, ...) {
  dist_degenerate(x[["x"]][1L, j])
}

#' @export
record_marginals.dist_sample <- function(x, j, ...) {
  draws <- param_slice(x[["x"]], 1L)
  dist_sample(lapply(j, function(k) draws[, k]))
}

#' @export
record_marginals.dist_mixture <- function(x, j, ...) {
  comps <- field(x, "dist")[[1L]]
  marg <- lapply(seq_along(comps), function(k) record_marginals(dist_elem(comps, k), j, ...))
  do.call(dist_mixture, c(marg, list(weights = field(x, "w")[[1L]])))
}


# The joint distribution of variates `j` of a single multivariate distribution
# (a family record of size 1), as a distribution vector of size 1. Only for
# families where it is also of a supported family.
joint_marginal <- function(x, j, ...) {
  UseMethod("joint_marginal")
}

#' @export
joint_marginal.dist_default <- function(x, j, ...) {
  cli::cli_abort(
    c(
      "The joint distribution of some of the variates of {.val {format(x)}} is not yet supported.",
      "i" = "Use {.fn marginals} for the marginal distributions of the variates."
    ),
    call = NULL
  )
}

#' @export
joint_marginal.dist_mvnorm <- function(x, j, ...) {
  dist_multivariate_normal(
    list(x[["mu"]][1L, j]),
    list(param_slice(x[["sigma"]], 1L)[j, j, drop = FALSE])
  )
}

#' @export
joint_marginal.dist_mvt <- function(x, j, ...) {
  dist_multivariate_t(
    x[["df"]],
    list(x[["mu"]][1L, j]),
    list(param_slice(x[["sigma"]], 1L)[j, j, drop = FALSE])
  )
}

#' @export
joint_marginal.dist_degenerate_mv <- function(x, j, ...) {
  dist_degenerate(list(x[["x"]][1L, j]))
}

#' @export
joint_marginal.dist_sample <- function(x, j, ...) {
  dist_sample(list(param_slice(x[["x"]], 1L)[, j, drop = FALSE]))
}

#' @export
joint_marginal.dist_mixture <- function(x, j, ...) {
  comps <- field(x, "dist")[[1L]]
  marg <- lapply(seq_along(comps), function(k) joint_marginal(dist_elem(comps, k), j, ...))
  do.call(dist_mixture, c(marg, list(weights = field(x, "w")[[1L]])))
}
