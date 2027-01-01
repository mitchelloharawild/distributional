#' Sampling distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The sampling distribution represents an empirical distribution based on
#' observed samples. It is useful for bootstrapping, representing posterior
#' distributions from Markov Chain Monte Carlo (MCMC) algorithms, or working
#' with any empirical data where the parametric form is unknown. Unlike
#' parametric distributions, the sampling distribution makes no assumptions
#' about the underlying data-generating process and instead uses the sample
#' itself to estimate distributional properties. The distribution can handle
#' both univariate and multivariate samples.
#'
#' @param x The sampled values of each distribution. For univariate
#'   distributions, a vector (one distribution), a matrix with a row of draws
#'   for each distribution, or a list of vectors. For multivariate
#'   distributions, an n x m x k array (m draws of k variates for each of n
#'   distributions), or a list of m x k matrices or data frames. The variates can
#'   have several dimensions, such as the steps of a sequence and the variables
#'   measured at each step, given as an n x m x k1 x k2 array or a list of
#'   m x k1 x k2 arrays.
#'
#'   For distributions, `dist_sample()` draws a sample from each. The variates of
#'   multivariate distributions (such as the steps of a [dist_chain()]) are drawn
#'   together, so the sample keeps their dependence.
#' @param times The number of draws from each distribution, if `x` is a
#'   distribution.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_sample")`
#'
#'   In the following, let \eqn{X} be a random variable with sample
#'   \eqn{x_1, x_2, \ldots, x_n} of size \eqn{n}.
#'
#'   **Support**: The observed range of the sample
#'
#'   **Mean** (univariate):
#'
#'   \deqn{
#'     \bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i
#'   }{
#'     mean(x) = (1/n) sum(x_i)
#'   }
#'
#'   **Mean** (multivariate): Computed independently for each variable.
#'
#'   **Variance** (univariate):
#'
#'   \deqn{
#'     s^2 = \frac{1}{n-1} \sum_{i=1}^{n} (x_i - \bar{x})^2
#'   }{
#'     s^2 = (1/(n-1)) sum((x_i - mean(x))^2)
#'   }
#'
#'   **Covariance** (multivariate): The sample covariance matrix.
#'
#'   **Skewness** (univariate):
#'
#'   \deqn{
#'     g_1 = \frac{\sqrt{n} \sum_{i=1}^{n} (x_i - \bar{x})^3}{\left(\sum_{i=1}^{n} (x_i - \bar{x})^2\right)^{3/2}} \left(1 - \frac{1}{n}\right)^{3/2}
#'   }{
#'     g_1 = (sqrt(n) sum((x_i - mean(x))^3) / (sum((x_i - mean(x))^2)^(3/2))) * (1 - 1/n)^(3/2)
#'   }
#'
#'   **Probability density function**: Approximated numerically using
#'   kernel density estimation.
#'
#'   **Cumulative distribution function** (univariate):
#'
#'   \deqn{
#'     F(q) = \frac{1}{n} \sum_{i=1}^{n} I(x_i \leq q)
#'   }{
#'     F(q) = (1/n) sum(I(x_i <= q))
#'   }
#'
#'   where \eqn{I(\cdot)} is the indicator function.
#'
#'   **Cumulative distribution function** (multivariate):
#'
#'   \deqn{
#'     F(\mathbf{q}) = \frac{1}{n} \sum_{i=1}^{n} I(\mathbf{x}_i \leq \mathbf{q})
#'   }{
#'     F(q) = (1/n) sum(I(x_i <= q))
#'   }
#'
#'   where the inequality is applied element-wise.
#'
#'   **Quantile function** (univariate): The sample quantile, computed using
#'   the specified quantile type (see [stats::quantile()]).
#'
#'   **Quantile function** (multivariate): Marginal quantiles are computed
#'   independently for each variable.
#'
#'   **Random generation**: Bootstrap sampling with replacement from the
#'   empirical sample.
#'
#'   **Dependent samples**: The draws of a multivariate sample are kept together,
#'   so `subvec::unfurl_longer()` gives a vector of dependent samples with one
#'   position per variate. Arithmetic and maths on these are computed draw by
#'   draw. See [class_variates].
#'
#'   **Sequences**: The variates can be the steps of a sequence, where each draw
#'   is a path. This is different to the chains of an MCMC sampler, which are
#'   sequences of draws. Combine the draws of MCMC chains into one dimension.
#'
#' @seealso [stats::density()], [stats::quantile()], [stats::cov()]
#'
#' @examples
#' # Univariate numeric samples
#' dist <- dist_sample(x = list(rnorm(100), rnorm(100, 10)))
#'
#' dist
#' mean(dist)
#' variance(dist)
#' skewness(dist)
#' generate(dist, 10)
#'
#' density(dist, 1)
#'
#' # Multivariate numeric samples
#' dist <- dist_sample(x = list(cbind(rnorm(100), rnorm(100, 10))))
#' dimnames(dist) <- c("x", "y")
#'
#' dist
#' mean(dist)
#' variance(dist)
#' generate(dist, 10)
#' quantile(dist, 0.4) # Returns the marginal quantiles
#' cdf(dist, matrix(c(0.3,9), nrow = 1))
#'
#' # Samples from other distributions
#' dist_sample(dist_gamma(2, 1:2), times = 500)
#'
#' # A joint sample from a data frame of draws
#' draws <- data.frame(mu = rnorm(100, 5), sigma = rexp(100))
#' subvec::unfurl_longer(dist_sample(list(draws)))
#'
#' # Paths of 5 steps for two variables, with dimensions for draws, steps and
#' # variables
#' paths <- array(
#'   rnorm(100 * 5 * 2), c(100, 5, 2),
#'   dimnames = list(NULL, step = 1:5, variable = c("x", "y"))
#' )
#' dist <- dist_sample(list(paths))
#' subvec::unfurl_longer(dist, margin = "step")
#' subvec::unfurl(dist)
#'
#' @name dist_sample
#' @export
dist_sample <- function(x, times = 5000){
  if (is_distribution(x)) {
    out <- dist_sample(generate(x, times))
    variates(out) <- variates(x)
    return(out)
  }
  if (is.list(x) && !is.object(x)) {
    x[] <- lapply(x, function(e) if (is.data.frame(e)) as.matrix(e) else if (is.array(e)) unclass(e) else e)
    if (any(lengths(lapply(x, dim)) > 2L)) {
      given <- x[!vapply(x, function(e) is.null(e) || identical(is.na(e), TRUE), logical(1L))]
      dims <- unique(lapply(given, function(e) dim(e)[-1L]))
      vars <- unique(lapply(given, function(e) dimnames(e)[-1L]))
      if (length(dims) > 1L || length(vars) > 1L) {
        abort("Arrays of draws must have the same variates for each distribution.")
      }
      x[] <- lapply(x, function(e) if (is.array(e)) matrix(e, nrow(e)) else e)
      return(sample_from_array(x, dims[[1L]], vars[[1L]]))
    }
  } else if (length(dim(x)) > 3L) {
    dims <- dim(x)[-(1:2)]
    vars <- dimnames(x)[-(1:2)]
    return(sample_from_array(array(x, c(dim(x)[1:2], prod(dims))), dims, vars))
  }
  # Each distribution's sample is a vector of draws (univariate), or a matrix
  # of draws by variates (multivariate)
  rank <- if (is.list(x) && !is.object(x)) {
    if (any(vapply(x, function(e) length(dim(e)) == 2L, logical(1L)))) 2L else 1L
  } else {
    if (length(dim(x)) == 3L) 2L else 1L
  }
  x <- as_param_array(x, rank, ragged = "list")
  if (is.list(x)) return(dist_by_shape(dist_sample, x = x))
  vars <- if (rank == 2L) dimnames(x)[[3L]]
  new_dist(x = unname(x), dimnames = vars, class = "dist_sample")
}

# Samples with the variates arranged as an array. `x` has the draws of each
# distribution, as a matrix with a column for each variate. `dims` and `vars` are
# the dimensions of the variates and their names (positions if not named).
sample_from_array <- function(x, dims, vars) {
  out <- dist_sample(x)
  names <- lapply(seq_along(dims), function(k) vars[[k]] %||% as.character(seq_len(dims[k])))
  variates(out) <- stats::setNames(names, names(vars))
  out
}

#' @export
format.dist_sample <- function(x, ...){
  d <- dim(x[["x"]])
  sprintf("sample[%i]", rep_len(d[2L], d[1L]))
}

#' @export
n_variates.dist_sample <- function(x, ...){
  d <- dim(x[["x"]])
  rep_len(if (length(d) == 3L) d[3L] else 1L, d[1L])
}

# The draws of a sample are an n x m matrix (n distributions of m draws), or
# an n x m x k array for multivariate samples (of k variates).
sample_is_mv <- function(x) {
  length(dim(x[["x"]])) == 3L
}

#' @export
density.dist_sample <- function(x, at, ..., na.rm = TRUE){
  if(sample_is_mv(x)) {
    abort("Multivariate sample density is not yet implemented.")
  }
  xs <- x[["x"]]
  n <- nrow(xs)
  at <- vctrs::vec_recycle(at, n)
  vapply(seq_len(n), function(i) {
    if (!is.finite(at[i])) return(0)
    stats::density(xs[i, ], from = at[i], to = at[i], n = 1, ..., na.rm = na.rm)$y
  }, numeric(1L))
}

#' @export
quantile.dist_sample <- function(x, p, type = 7, kind = c("marginal", "equicoordinate"), ..., na.rm = TRUE, tail = "lower"){
  kind <- match.arg(kind)
  xs <- x[["x"]]
  n <- nrow(xs)
  p <- vctrs::vec_recycle(p, n)
  if(tail == "upper") p <- 1 - p
  # Apply independently over sample variates
  if(sample_is_mv(x)) {
    if (kind == "equicoordinate") {
      # All variates are below the quantiles of the largest
      q <- vapply(seq_len(n), function(i) {
        largest <- apply(param_slice(xs, i), 1L, max)
        stats::quantile(largest, probs = p[i], type = type, ..., na.rm = na.rm, names = FALSE)
      }, numeric(1L))
      return(matrix(q, n, dim(xs)[3L]))
    }
    # Marginal quantiles
    out <- lapply(seq_len(n), function(i) {
      apply(param_slice(xs, i), 2, stats::quantile, probs = p[i], type = type, ..., na.rm = na.rm, names = FALSE)
    })
    return(matrix(unlist(out), n, dim(xs)[3L], byrow = TRUE))
  }
  vapply(seq_len(n), function(i) {
    stats::quantile(xs[i, ], probs = p[i], type = type, ..., na.rm = na.rm, names = FALSE)
  }, numeric(1L))
}

#' @export
cdf.dist_sample <- function(x, q, ..., na.rm = TRUE, tail = "lower"){
  xs <- x[["x"]]
  n <- nrow(xs)
  if (sample_is_mv(x)) {
    q <- q[if (nrow(q) == 1L) rep(1L, n) else seq_len(n), , drop = FALSE]
    p <- vapply(seq_len(n), function(i) {
      # The draws with all variates below `q`
      mean(apply(sweep(param_slice(xs, i), 2L, q[i, ], `<=`), 1L, all), na.rm = na.rm)
    }, numeric(1L))
    return(if (tail == "lower") p else 1 - p)
  }
  q <- vctrs::vec_recycle(q, n)
  if (tail == "upper") rowMeans(xs > q, na.rm = na.rm) else rowMeans(xs <= q, na.rm = na.rm)
}

#' @export
generate.dist_sample <- function(x, times, ...){
  xs <- x[["x"]]
  d <- dim(xs)
  times <- vctrs::vec_recycle(times, d[1L])
  # All samples of the family have the same size, so choose the draws of every
  # distribution at once
  i <- rep(seq_len(d[1L]), times)
  j <- sample.int(d[2L], size = length(i), replace = TRUE)
  draws <- if (sample_is_mv(x)) {
    # The position of each draw in the first variate, then in all of them
    at <- i + as.double(d[1L]) * (j - 1)
    at <- rep(at, d[3L]) + rep(prod(d[1:2]) * (seq_len(d[3L]) - 1), each = length(i))
    matrix(xs[at], length(i), d[3L])
  } else {
    xs[cbind(i, j)]
  }
  vctrs::vec_chop(draws, sizes = times)
}

#' @export
mean.dist_sample <- function(x, ...){
  xs <- x[["x"]]
  if(sample_is_mv(x)) {
    matrix(apply(xs, c(1L, 3L), mean, ...), nrow(xs))
  } else {
    as.double(apply(xs, 1L, mean, ...))
  }
}

#' @export
median.dist_sample <- function(x, na.rm = FALSE, ...){
  xs <- x[["x"]]
  if(sample_is_mv(x)) {
    matrix(apply(xs, c(1L, 3L), stats::median, na.rm = na.rm, ...), nrow(xs))
  } else {
    as.double(apply(xs, 1L, stats::median, na.rm = na.rm, ...))
  }
}

#' @export
modes.dist_sample <- function(x, n = 512, ...){
  if (sample_is_mv(x) || !is.double(x[["x"]])) return(NextMethod())
  lapply(seq_len(nrow(x[["x"]])), function(i) {
    xs <- x[["x"]][i, ]
    xs <- xs[!is.na(xs)]
    if (length(unique(xs)) < 2L) return(c(xs, NA_real_)[1L])
    d <- stats::density(xs, n = max(4096, n))
    # Very small densities are only rounding error
    d$x[modes_peaks(log(ifelse(d$y < 1e-12 * max(d$y), 0, d$y)))]
  })
}

#' @export
covariance.dist_sample <- function(x, ...){
  xs <- x[["x"]]
  if(sample_is_mv(x)) {
    lapply(seq_len(nrow(xs)), function(i) stats::cov(param_slice(xs, i), ...))
  } else {
    as.double(apply(xs, 1L, stats::var, ...))
  }
}

#' @export
skewness.dist_sample <- function(x, ..., na.rm = FALSE) {
  if(sample_is_mv(x)) {abort("Multivariate sample skewness is not yet implemented.")}
  xs <- x[["x"]]
  as.double(apply(xs, 1L, function(xi) {
    n <- length(xi)
    centered <- xi - mean(xi, na.rm = na.rm)
    sum_x2 <- sum(centered^2, na.rm = na.rm)
    sum_x3 <- sum(centered^3, na.rm = na.rm)
    sqrt(n) * sum_x3/(sum_x2^(3/2)) * ((1 - 1/n))^(3/2)
  }))
}

#' @export
support.dist_sample <- function(x, ...) {
  xs <- x[["x"]]
  n <- nrow(xs)
  new_support_region(
    rep_len(list(vctrs::vec_init(xs[0L], n = 0L)), n),
    lapply(seq_len(n), function(i) range(param_slice(xs, i))),
    rep_len(list(rep(TRUE, 2)), n)
  )
}

#' @export
is_dist_discrete.dist_sample <- function(x, ...) {
  # Numbers could be drawn from either type of distribution
  ifelse(NextMethod(), TRUE, NA)
}

# Rebuild a `dist_sample` record from a list of transformed samples (one for
# each distribution, all of the same shape)
sample_from_list <- function(x) {
  rank <- if (length(x) && length(dim(x[[1L]])) == 2L) 2L else 1L
  vctrs::new_rcrd(
    list(x = unname(as_param_array(x, rank, arg = "x"))),
    class = c("dist_sample", "dist_default")
  )
}

#' @method Math dist_sample
#' @export
Math.dist_sample <- function(x, ...) {
  f <- get(.Generic)
  xs <- x[["x"]]
  sample_from_list(lapply(seq_len(nrow(xs)), function(i) f(param_slice(xs, i), ...)))
}
