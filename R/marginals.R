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

# The highest density region of the largest variate of a single multivariate
# distribution. An equicoordinate quantile `q` has P(X_1 <= q, ..., X_k <= q) = p,
# so is the quantile of the largest variate. This is the region equivalent of
# the interval between equicoordinate quantiles.
hdr_equicoordinate <- function(x, size, n, ...) {
  UseMethod("hdr_equicoordinate")
}

#' @export
hdr_equicoordinate.dist_default <- function(x, size, n, ...) {
  cli::cli_abort(
    "Equicoordinate highest density regions of {.val {format(x)}} are not supported.",
    call = NULL
  )
}

#' @export
hdr_equicoordinate.dist_degenerate_mv <- function(x, size, n, ...) {
  hdr(dist_degenerate(max(x[["x"]][1L, ])), size, n = n)
}

#' @export
hdr_equicoordinate.dist_sample <- function(x, size, n, ...) {
  hdr(dist_sample(list(apply(param_slice(x[["x"]], 1L), 1L, max))), size, n = n)
}

#' @export
hdr_equicoordinate.dist_mvnorm <- function(x, size, n, ...) {
  require_package("mvtnorm")
  mu <- x[["mu"]][1L, ]
  sigma <- param_slice(x[["sigma"]], 1L)
  hdr_largest_variate(
    dist_marginals_of(x, seq_along(mu)), size, n,
    function(at, i) {
      cond <- mv_conditional(mu, sigma, i, at)
      if (length(mu) == 2L) return(stats::pnorm(at, cond$mu, sqrt(cond$sigma)))
      mvtnorm::pmvnorm(upper = rep(at, length(cond$mu)), mean = cond$mu, sigma = cond$sigma)[1L]
    }
  )
}

#' @export
hdr_equicoordinate.dist_mvt <- function(x, size, n, ...) {
  require_package("mvtnorm")
  mu <- x[["mu"]][1L, ]
  sigma <- param_slice(x[["sigma"]], 1L)
  df <- x[["df"]]
  hdr_largest_variate(
    dist_marginals_of(x, seq_along(mu)), size, n,
    function(at, i) {
      # The conditional distribution is also a t, with a scale depending on `at`
      cond <- mv_conditional(mu, sigma, i, at)
      cond$sigma <- cond$sigma * (df + (at - mu[i])^2 / sigma[i, i]) / (df + 1)
      if (length(mu) == 2L) return(stats::pt((at - cond$mu) / sqrt(cond$sigma), df + 1))
      mvtnorm::pmvt(
        upper = rep(at, length(cond$mu)), delta = cond$mu, sigma = cond$sigma,
        df = df + 1, type = "shifted"
      )[1L]
    }
  )
}

# The location and scale of the other variates given that variate `i` is `at`
mv_conditional <- function(mu, sigma, i, at) {
  b <- sigma[-i, i] / sigma[i, i]
  s <- sigma[-i, -i, drop = FALSE] - tcrossprod(b) * sigma[i, i]
  # Perfectly correlated variates can have negative variances from rounding
  diag(s) <- pmax(diag(s), 0)
  list(mu = mu[-i] + b * (at - mu[i]), sigma = s)
}

# The highest density region of the largest of continuous variates, which have
# `marginals` distributions. `p_others(at, i)` is the probability that all of the
# other variates are below `at`, given that variate `i` is `at`. The density of
# the largest variate is the sum over `i` of the density of variate `i` at `at`
# multiplied by this probability.
hdr_largest_variate <- function(marginals, size, n, p_others) {
  k <- length(marginals)
  missing <- is.na(size) || anyNA(stats::median(marginals)) || anyNA(marginal_scale(marginals))
  if (missing) return(new_hdr(list(NA_real_), list(NA_real_), size))
  if (size >= 100) return(new_hdr(list(-Inf), list(Inf), size))
  if (any(marginal_scale(marginals) == 0)) {
    cli::cli_abort(
      "Equicoordinate highest density regions need variates with positive variance.",
      call = NULL
    )
  }

  # The grid covers all but `eps` of each tail, using points spread over the
  # quantiles of each variate since these can have very different scales
  eps <- min(1e-5, (1 - size / 100) / 100)
  z <- stats::qnorm(eps / k)
  p <- stats::pnorm(seq(z, -z, length.out = max(16L, ceiling(n / (4 * k)))))
  q <- vapply(seq_len(k), function(i) quantile(marginals[i], p)[[1L]], numeric(length(p)))
  lim <- c(max(vapply(seq_len(k), function(i) quantile(marginals[i], eps), numeric(1L))), max(q))
  at <- sort(c(lim, q[q > lim[1L] & q < lim[2L]]))
  at <- at[c(TRUE, diff(at) > 1e-9 * diff(lim))]

  # The probabilities can be found by simulation. Using the same random numbers
  # for each gives a smooth density.
  f <- vapply(at, function(a) {
    d <- vapply(seq_len(k), function(i) density(marginals[i], a), numeric(1L))
    use <- which(d > 0)
    sum(d[use] * vapply(use, function(i) restore_rng(p_others(a, i), seed = 1), numeric(1L)))
  }, numeric(1L))

  # Interpolate the density within each interval of the grid
  m <- max(2, ceiling(8192 / length(at)))
  fine <- c(rep(at[-length(at)], each = m) + rep(diff(at) / m, each = m) * (seq_len(m) - 1), at[length(at)])
  hdr_grid(fine, pmax(stats::splinefun(at, f)(fine), 0), size)
}

# The scale of univariate normal or t distributions, as the t may not have a
# variance
marginal_scale <- function(x) {
  quantile(x, stats::pnorm(1)) - quantile(x, 0.5)
}

# The region with `size`% of the probability where a density is highest, from its
# values `y` at sorted points `x` which are close enough for it to be linear
# between them
hdr_grid <- function(x, y, size) {
  n <- length(x)
  mid <- (y[-1L] + y[-n]) / 2
  mass <- mid * diff(x)
  ord <- order(mid, decreasing = TRUE)
  total <- cumsum(mass[ord]) / sum(mass)
  alpha <- mid[ord][which(total >= size / 100)[1L]]

  above <- y >= alpha
  i <- which(above[-1L] != above[-n])
  cross <- x[i] + (alpha - y[i]) / (y[i + 1L] - y[i]) * (x[i + 1L] - x[i])
  lower <- c(if (above[1L]) x[1L], cross[!above[i]])
  upper <- c(cross[above[i]], if (above[n]) x[n])
  new_hdr(list(lower), list(upper), size)
}
