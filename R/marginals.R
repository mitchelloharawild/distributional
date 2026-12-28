# The marginal distribution of each variate `j` of a single multivariate
# distribution (a family record of size 1), as a distribution vector of
# univariate distributions with the size of `j`.
dist_marginals_of <- function(x, j, ...) {
  UseMethod("dist_marginals_of")
}

#' @export
dist_marginals_of.dist_default <- function(x, j, ...) {
  cli::cli_abort(
    "The marginal distributions of {.val {format(x)}} are not yet supported.",
    call = NULL
  )
}

#' @export
dist_marginals_of.dist_mvnorm <- function(x, j, ...) {
  dist_normal(x[["mu"]][1L, j], sqrt(param_diag(x[["sigma"]])[1L, j]))
}

#' @export
dist_marginals_of.dist_mvt <- function(x, j, ...) {
  dist_student_t(x[["df"]], x[["mu"]][1L, j], sqrt(param_diag(x[["sigma"]])[1L, j]))
}

#' @export
dist_marginals_of.dist_multinomial <- function(x, j, ...) {
  dist_binomial(x[["s"]], x[["p"]][1L, j])
}

#' @export
dist_marginals_of.dist_dirichlet <- function(x, j, ...) {
  alpha <- x[["alpha"]][1L, ]
  dist_beta(alpha[j], sum(alpha) - alpha[j])
}

#' @export
dist_marginals_of.dist_degenerate_mv <- function(x, j, ...) {
  dist_degenerate(x[["x"]][1L, j])
}

#' @export
dist_marginals_of.dist_sample <- function(x, j, ...) {
  draws <- param_slice(x[["x"]], 1L)
  dist_sample(lapply(j, function(k) draws[, k]))
}
