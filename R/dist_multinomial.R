#' The Multinomial distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' The multinomial distribution is a generalization of the binomial
#' distribution to multiple categories. It is perhaps easiest to think
#' that we first extend a [dist_bernoulli()] distribution to include more
#' than two categories, resulting in a [dist_categorical()] distribution.
#' We then extend repeat the Categorical experiment several (\eqn{n})
#' times.
#'
#' @param size The number of draws from the Categorical distribution.
#' @param prob The probability of each category: a vector for one
#'   distribution, or a matrix with one row (or a list with one vector) for
#'   each distribution.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_multinomial")`
#'
#'   In the following, let \eqn{X = (X_1, ..., X_k)} be a Multinomial
#'   random variable with success probability `prob` = \eqn{p}. Note that
#'   \eqn{p} is vector with \eqn{k} elements that sum to one. Assume
#'   that we repeat the Categorical experiment `size` = \eqn{n} times.
#'
#'   **Support**: Each \eqn{X_i} is in \eqn{\{0, 1, 2, ..., n\}}{{0, 1, 2, ..., n}}.
#'
#'   **Mean**: The mean of \eqn{X_i} is \eqn{n p_i}.
#'
#'   **Variance**: The variance of \eqn{X_i} is \eqn{n p_i (1 - p_i)}.
#'     For \eqn{i \neq j}, the covariance of \eqn{X_i} and \eqn{X_j}
#'     is \eqn{-n p_i p_j}.
#'
#'   **Probability mass function (p.m.f)**:
#'
#'   \deqn{
#'     P(X_1 = x_1, ..., X_k = x_k) = \frac{n!}{x_1! x_2! \cdots x_k!} p_1^{x_1} \cdot p_2^{x_2} \cdot \ldots \cdot p_k^{x_k}
#'   }{
#'     P(X_1 = x_1, ..., X_k = x_k) = n! / (x_1! x_2! ... x_k!) p_1^x_1 p_2^x_2 ... p_k^x_k
#'   }
#'
#'   where \eqn{\sum_{i=1}^k x_i = n} and \eqn{\sum_{i=1}^k p_i = 1}.
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     P(X_1 \le q_1, ..., X_k \le q_k) = \sum_{\substack{x_1, \ldots, x_k \ge 0 \\ x_i \le q_i \text{ for all } i \\ \sum_{i=1}^k x_i = n}} \frac{n!}{x_1! x_2! \cdots x_k!} p_1^{x_1} \cdot p_2^{x_2} \cdot \ldots \cdot p_k^{x_k}
#'   }{
#'     P(X_1 <= q_1, ..., X_k <= q_k) = sum over all (x_1, ..., x_k) with x_i <= q_i and sum x_i = n of n! / (x_1! ... x_k!) p_1^x_1 ... p_k^x_k
#'   }
#'
#'   The c.d.f. is computed as a finite sum of the p.m.f. over all integer vectors
#'   in the support that satisfy the componentwise inequalities.
#'
#'   **Moment generating function (m.g.f)**:
#'
#'   \deqn{
#'     E(e^{t'X}) = \left(\sum_{i=1}^k p_i e^{t_i}\right)^n
#'   }{
#'     E(e^(t'X)) = (p_1 e^t_1 + p_2 e^t_2 + ... + p_k e^t_k)^n
#'   }
#'
#'   where \eqn{t = (t_1, ..., t_k)} is a vector of the same dimension as \eqn{X}.
#'
#'   **Skewness**: The skewness of \eqn{X_i} is
#'
#'   \deqn{
#'     \frac{1 - 2p_i}{\sqrt{n p_i (1 - p_i)}}
#'   }{
#'     (1 - 2p_i) / sqrt(n p_i (1 - p_i))
#'   }
#'
#'   **Excess Kurtosis**: The excess kurtosis of \eqn{X_i} is
#'
#'   \deqn{
#'     \frac{1 - 6p_i(1 - p_i)}{n p_i (1 - p_i)}
#'   }{
#'     (1 - 6p_i(1 - p_i)) / (n p_i (1 - p_i))
#'   }
#'
#' @seealso [stats::dmultinom()], [stats::rmultinom()]
#'
#' @examples
#' dist <- dist_multinomial(size = c(4, 3), prob = list(c(0.3, 0.5, 0.2), c(0.1, 0.5, 0.4)))
#'
#' dist
#' mean(dist)
#' variance(dist)
#'
#' generate(dist, 10)
#'
#' density(dist, list(d = rbind(cbind(1,2,1), cbind(0,2,1))))
#' density(dist, list(d = rbind(cbind(1,2,1), cbind(0,2,1))), log = TRUE)
#' 
#' cdf(dist, cbind(1,2,1))
#'
#' @name dist_multinomial
#' @export
dist_multinomial <- function(size, prob){
  size <- as_param_array(size, 0L, double())
  prob <- as_param_array(prob, 1L, double(), ragged = "list")
  if (is.list(prob)) return(dist_by_shape(dist_multinomial, size = size, prob = prob))
  args <- vec_recycle_common(size = size, prob = prob)
  vars <- param_variates(prob = prob)
  new_dist(s = args$size, p = unname(args$prob / rowSums(args$prob)), dimnames = vars, class = "dist_multinomial")
}

#' @export
format.dist_multinomial <- function(x, digits = 2, ...){
  sprintf(
    "Multinomial(%s)[%s]",
    format(x[["s"]], digits = digits, ...),
    rep_len(ncol(x[["p"]]), nrow(x[["p"]]))
  )
}

# The row of `at` paired with the i-th distribution (`at` has n rows, or 1)
multi_row <- function(at, i) {
  at <- as.matrix(at)
  at[if (nrow(at) == 1L) 1L else i, ]
}

# Zero probability (rather than an error) outside of the support
multinomial_density <- function(at, size, prob, log = FALSE) {
  if (length(at) != length(prob) || anyNA(at) || sum(at) != size) {
    return(if (log) -Inf else 0)
  }
  stats::dmultinom(at, size, prob, log = log)
}

#' @export
density.dist_multinomial <- function(x, at, ...){
  if(is.list(at)) return(vapply(at, density, numeric(1L), x = x, ...))
  vapply(seq_along(x[["s"]]), function(i) {
    multinomial_density(multi_row(at, i), x[["s"]][i], x[["p"]][i, ])
  }, numeric(1L))
}

#' @export
log_density.dist_multinomial <- function(x, at, ...){
  if(is.list(at)) return(vapply(at, log_density, numeric(1L), x = x, ...))
  vapply(seq_along(x[["s"]]), function(i) {
    multinomial_density(multi_row(at, i), x[["s"]][i], x[["p"]][i, ], log = TRUE)
  }, numeric(1L))
}

#' @export
generate.dist_multinomial <- function(x, times, ...){
  lapply(seq_along(x[["s"]]), function(i) {
    t(stats::rmultinom(times[i], x[["s"]][i], x[["p"]][i, ]))
  })
}

#' @export
support.dist_multinomial <- function(x, ...) {
  p <- x[["p"]]
  n <- nrow(p)
  new_support_region(
    rep_len(list(matrix(integer(), nrow = 0L, ncol = ncol(p))), n),
    lapply(x[["s"]], function(s) c(0, s)),
    rep_len(list(c(TRUE, TRUE)), n)
  )
}

#' @export
mean.dist_multinomial <- function(x, ...){
  x[["s"]] * x[["p"]]
}

#' @export
quantile.dist_multinomial <- function(x, p, kind = c("marginal", "equicoordinate"), ..., tail = "lower"){
  kind <- match.arg(kind)
  prob <- x[["p"]]
  p <- vec_recycle(p, nrow(prob))
  if (kind == "equicoordinate") {
    if (tail == "upper") p <- 1 - p
    q <- vapply(seq_along(p), function(i) {
      if (is.na(p[i])) return(NA_real_)
      if (p[i] < 0 || p[i] > 1) return(NaN)
      # Bisect for the smallest count with at least this probability, allowing
      # for rounding (as `qbinom()` does) so that this inverts the c.d.f.
      target <- p[i] * (1 - 64 * .Machine$double.eps)
      s <- x[["s"]][i]
      if (is.na(s) || anyNA(prob[i, ])) return(NA_real_)
      lim <- c(-1, s)
      while (diff(lim) > 1) {
        q <- floor(mean(lim))
        lim[if (multinomial_max_cdf(s, prob[i, ], q) >= target) 2L else 1L] <- q
      }
      lim[2L]
    }, numeric(1L))
    return(matrix(q, nrow(prob), ncol(prob)))
  }
  # Marginal quantiles, as each category count is Binomial(size, prob[i])
  out <- prob
  out[] <- stats::qbinom(p, x[["s"]], prob, lower.tail = tail == "lower")
  out
}

#' @export
variance.dist_multinomial <- function(x, ...){
  p <- x[["p"]]
  x[["s"]] * p * (1 - p)
}

#' @export
covariance.dist_multinomial <- function(x, ...){
  .mapply(function(s, p) {
    v <- -s * tcrossprod(p)
    diag(v) <- s * p * (1 - p)
    v
  }, list(x[["s"]], lapply(seq_len(nrow(x[["p"]])), param_slice, x = x[["p"]])), NULL)
}

#' @export
dim.dist_multinomial <- function(x){
  ncol(x[["p"]])
}

multinomial_cdf <- function(size, prob, q) {
  k <- length(prob)

  # Validate dimensions
  if (length(q) != k) {
    stop("Number of columns in q must match the number of categories in the multinomial distribution")
  }

  # Any negative quantile => CDF = 0
  if (any(q < 0)) return(0)

  # Discrete CDF: floor input values
  q <- floor(q)

  # Max counts for the first (k-1) categories
  max_vec <- pmin(q[1:(k - 1)], size)

  # Build ranges for first (k-1) categories
  ranges <- lapply(max_vec, function(m) 0:m)

  # Enumerate only the first (k-1) coordinates
  partial <- expand.grid(ranges, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)

  # Compute the last category as the remainder
  xk <- size - rowSums(partial)

  # Valid if 0 <= xk <= q_k
  valid_idx <- which(xk >= 0 & xk <= q[k])
  if (!length(valid_idx)) return(0)

  # Construct full count vectors
  counts <- cbind(as.matrix(partial[valid_idx, , drop = FALSE]), xk[valid_idx])

  # Sum multinomial pmf over valid outcomes
  # The sum can exceed 1 by rounding error, which isn't a valid probability
  min(1, sum(apply(counts, 1L, stats::dmultinom, size = size, prob = prob)))
}

#' @export
cdf.dist_multinomial <- function(x, q, ..., tail = "lower") {
  q <- as.matrix(q)
  result <- vapply(seq_along(x[["s"]]), function(i) {
    multinomial_cdf(x[["s"]][i], x[["p"]][i, ], multi_row(q, i))
  }, numeric(1L))

  # The upper tail of a multivariate distribution is the complement 1 - F(q)
  if (tail == "lower") result else 1 - result
}

# The c.d.f. of the largest count at `q`. The categories are taken in
# turn, with `left` being the probability of each number of trials remaining when
# all of the counts so far are at most `q`.
multinomial_max_cdf <- function(size, prob, q = 0:size) {
  prob <- prob / sum(prob)
  k <- 0:size
  # Each count is binomial given the number of trials remaining
  rest <- rev(cumsum(rev(prob)))
  cond <- ifelse(rest > 0, pmin(prob / rest, 1), 0)
  vapply(q, function(q) {
    left <- c(numeric(size), 1)
    for (p in cond[-length(cond)]) {
      left <- vapply(k, function(r) {
        from <- r:min(size, r + q)
        sum(left[from + 1] * stats::dbinom(from - r, from, p))
      }, numeric(1L))
    }
    # The last count is all of the remaining trials
    sum(left[seq_len(q + 1)])
  }, numeric(1L))
}

#' @export
hdr_equicoordinate.dist_multinomial <- function(x, size, n, ...) {
  s <- x[["s"]]
  prob <- x[["p"]][1L, ]
  if (is.na(s) || anyNA(prob)) return(new_hdr(list(NA_real_), list(NA_real_), size))
  mass <- diff(c(0, multinomial_max_cdf(s, prob)))
  hdr_masses(seq_along(mass) - 1, mass, size)
}
