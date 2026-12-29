#' Truncate a distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Note that the samples are generated using inverse transform sampling, and the
#' means and variances are estimated from samples.
#'
#' @param dist The distribution(s) to truncate.
#' @param lower,upper The range of values to keep from a distribution.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_truncated")`
#'
#'   In the following, let \eqn{X} be a truncated random variable with 
#'   underlying distribution \eqn{Y}, truncation bounds `lower` = \eqn{a} and 
#'   `upper` = \eqn{b}, where \eqn{F_Y(x)} is the c.d.f. of \eqn{Y} and 
#'   \eqn{f_Y(x)} is the p.d.f. of \eqn{Y}. Let \eqn{F_Y(a^-) = P(Y < a)} be
#'   the left limit of the c.d.f. at \eqn{a}, so that the mass at the lower
#'   bound is retained. For continuous \eqn{Y} this equals \eqn{F_Y(a)}, and
#'   for \eqn{Y} supported on the integers it is
#'   \eqn{F_Y(\lceil a \rceil - 1)}. For mixed distributions with a point
#'   mass at \eqn{a} (such as [dist_inflated()] of a continuous distribution)
#'   it is \eqn{F_Y(a) - P(Y = a)}.
#'
#'   **Support**: \eqn{[a, b]}
#'
#'   **Mean**: For the general case, the mean is approximated numerically.
#'   For a truncated Normal distribution with underlying mean \eqn{\mu} and 
#'   standard deviation \eqn{\sigma}, the mean is:
#'
#'   \deqn{
#'     E(X) = \mu + \frac{\phi(\alpha) - \phi(\beta)}{\Phi(\beta) - \Phi(\alpha)} \sigma
#'   }{
#'     E(X) = mu + (phi(alpha) - phi(beta)) / (Phi(beta) - Phi(alpha)) * sigma
#'   }
#'
#'   where \eqn{\alpha = (a - \mu)/\sigma}, \eqn{\beta = (b - \mu)/\sigma},
#'   \eqn{\phi} is the standard Normal p.d.f., and \eqn{\Phi} is the 
#'   standard Normal c.d.f.
#'
#'   **Variance**: Uses the closed form for a truncated Normal distribution, and
#'   is approximated numerically for other distributions.
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(x) = \begin{cases}
#'       \frac{f_Y(x)}{F_Y(b) - F_Y(a^-)} & \text{if } a \le x \le b \\
#'       0 & \text{otherwise}
#'     \end{cases}
#'   }{
#'     f(x) = f_Y(x) / (F_Y(b) - F_Y(a-)) if a <= x <= b, 0 otherwise
#'   }
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(x) = \begin{cases}
#'       0 & \text{if } x < a \\
#'       \frac{F_Y(x) - F_Y(a^-)}{F_Y(b) - F_Y(a^-)} & \text{if } a \le x \le b \\
#'       1 & \text{if } x > b
#'     \end{cases}
#'   }{
#'     F(x) = 0 if x < a, (F_Y(x) - F_Y(a-)) / (F_Y(b) - F_Y(a-)) if a <= x <= b, 1 if x > b
#'   }
#'
#'   **Quantile function**:
#'
#'   \deqn{
#'     Q(p) = F_Y^{-1}(F_Y(a^-) + p(F_Y(b) - F_Y(a^-)))
#'   }{
#'     Q(p) = F_Y^(-1)(F_Y(a-) + p(F_Y(b) - F_Y(a-)))
#'   }
#'
#'   clamped to the interval \eqn{[a, b]}.
#'
#' @name dist_truncated
#'
#' @examples
#' dist <- dist_truncated(dist_normal(2,1), lower = 0)
#'
#' dist
#' mean(dist)
#' variance(dist)
#'
#' generate(dist, 10)
#'
#' density(dist, 2)
#' density(dist, 2, log = TRUE)
#'
#' cdf(dist, 4)
#'
#' quantile(dist, 0.7)
#'
#' if(requireNamespace("ggdist")) {
#' library(ggplot2)
#' ggplot() +
#'   ggdist::stat_dist_halfeye(
#'     aes(y = c("Normal", "Truncated"),
#'         dist = c(dist_normal(2,1), dist_truncated(dist_normal(2,1), lower = 0)))
#'   )
#' }
#'
#' @export
dist_truncated <- function(dist, lower = -Inf, upper = Inf){
  vec_is(dist, new_dist())
  vec_is(lower, numeric())
  vec_is(upper, numeric())
  if(any(lower >= upper, na.rm = TRUE)){
    abort("The `lower` truncation bound must be lower than the `upper` bound.")
  }
  new_dist(dist = dist, lower = lower, upper = upper,
           dimnames = variates(dist), class = "dist_truncated")
}

#' @export
format.dist_truncated <- function(x, ...){
  lwr_bracket <- ifelse(is.finite(x[["lower"]]), "[", "(")
  upr_bracket <- ifelse(is.finite(x[["upper"]]), "]", ")")
  sprintf(
    "%s%s%s,%s%s",
    format(x[["dist"]]),
    lwr_bracket,
    x[["lower"]],
    x[["upper"]],
    upr_bracket
  )
}


# Is each distribution supported on (a subset of) the integers? As in
# `convolve_support()`, the prototype stored by `support()` is integer (or
# logical) for lattice families.
is_lattice <- function(dist) {
  sup <- tryCatch(support(dist), error = function(e) NULL)
  if (is.null(sup)) return(rep(FALSE, vec_size(dist)))
  support_is_lattice(sup)
}

# The same, from the `support()` of the distributions
support_is_lattice <- function(sup) {
  vapply(field(sup, "x"), function(proto) is.integer(proto) || is.logical(proto), logical(1L))
}

# The left limit of the c.d.f. at the lower truncation bound, P(Y < lower).
#
# The support of a truncated distribution is the closed interval [lower, upper],
# so the mass at `lower` must be kept when normalising. For distributions on
# the integers (`lattice`) this is the c.d.f. at the largest integer below
# `lower`. Otherwise it is P(Y <= lower) - P(Y = lower), which keeps the point
# mass of mixed distributions (such as `dist_inflated()` of a continuous
# distribution) and equals P(Y <= lower) for continuous distributions.
#
# With `tail = "upper"` this is the complement, P(Y >= lower).
cdf_truncated_lower <- function(x, lattice, ..., tail = "lower") {
  lower <- x[["lower"]]
  lower[lattice] <- ceiling(lower[lattice]) - 1
  out <- dist_paired(cdf, x[["dist"]], q = lower, ..., tail = tail)
  if (all(lattice)) return(out)
  other <- which(!lattice & is.finite(lower))
  if (!length(other)) return(out)
  dist <- x[["dist"]][other]
  m <- dist_paired(point_mass, dist, at = lower[other])
  m[is.na(m)] <- 0
  out[other] <- pmin(pmax(if (tail == "lower") out[other] - m else out[other] + m, 0), 1)
  out
}

# The probability of the base distribution within the bounds, as the difference
# of its c.d.f. in one tail at each bound. This is `tail`, unless both bounds are
# in the far half of it, where the c.d.f. is near 1 and the difference would lose
# its precision (or be 0). The other tail is used for these (`flip`).
truncated_probs <- function(x, lattice, tail = "lower") {
  at_bounds <- function(x, lattice, tail) {
    list(
      lwr = cdf_truncated_lower(x, lattice, tail = tail),
      upr = dist_paired(cdf, x[["dist"]], q = x[["upper"]], tail = tail)
    )
  }
  out <- at_bounds(x, lattice, tail)
  out$flip <- which((if (tail == "lower") out$lwr else out$upr) > 0.5)
  if (length(out$flip)) {
    i <- out$flip
    other <- at_bounds(vec_slice(x, i), lattice[i], if (tail == "lower") "upper" else "lower")
    out$lwr[i] <- other$lwr
    out$upr[i] <- other$upr
  }
  out$mass <- abs(out$upr - out$lwr)
  out
}

#' @export
support.dist_truncated <- function(x, ...){
  sup <- support(x[["dist"]])
  proto <- field(sup, "x")
  lim <- field(sup, "lim")
  closed <- field(sup, "closed")
  lower <- x[["lower"]]
  upper <- x[["upper"]]
  for (i in vec_seq_along(x)) {
    # Missing distributions have no support to truncate
    if (is.null(lim[[i]])) next
    # The smallest and largest attainable values of an integer supported distribution
    if (is.integer(proto[[i]]) || is.logical(proto[[i]])) {
      lower[i] <- ceiling(lower[i])
      upper[i] <- floor(upper[i])
    }
    # Truncation bounds inside the base support are attained, as the support of
    # the truncated distribution is the closed interval [lower, upper]
    if (is.finite(lower[i]) && (is.na(lim[[i]][1]) || lower[i] > lim[[i]][1])) {
      lim[[i]][1] <- lower[i]
      closed[[i]][1] <- TRUE
    }
    if (is.finite(upper[i]) && (is.na(lim[[i]][2]) || upper[i] < lim[[i]][2])) {
      lim[[i]][2] <- upper[i]
      closed[[i]][2] <- TRUE
    }
  }
  new_support_region(proto, lim, closed)
}

# Known without drawing a value, which fails for a multivariate base distribution
#' @export
dim.dist_truncated <- function(x) n_variates(x[["dist"]], "x")

#' @export
density.dist_truncated <- function(x, at, ...){
  in_lim <- at >= x[["lower"]] & at <= x[["upper"]]
  mass <- truncated_probs(x, is_lattice(x[["dist"]]))$mass
  ifelse(in_lim, dist_paired(density, x[["dist"]], at = at, ...)/mass, 0)
}

# The mass of the base distribution inside the bounds, normalised as in
# `density()` and `cdf()`. The bounds are closed, so the mass at a bound is
# kept. For distributions on the integers, `at` is first rounded as in
# `point_mass.dist_default()`, so that a value within rounding error of a
# bound is inside it.
#' @export
point_mass.dist_truncated <- function(x, at, ...){
  lattice <- is_lattice(x[["dist"]])
  at <- vec_recycle(at, vec_size(x))
  int <- lattice_integer(at, lattice)
  at[int] <- round(at[int])
  in_lim <- at >= x[["lower"]] & at <= x[["upper"]]
  mass <- truncated_probs(x, lattice)$mass
  ifelse(in_lim, dist_paired(point_mass, x[["dist"]], at = at, ...)/mass, 0)
}

#' @export
quantile.dist_truncated <- function(x, p, ..., tail = "lower"){
  lattice <- is_lattice(x[["dist"]])
  p <- vec_recycle(p, vec_size(x))
  probs <- truncated_probs(x, lattice, tail)
  # Interpolate from the bound at `p = 0` to the bound at `p = 1`
  p <- if (tail == "lower") {
    probs$lwr + p * (probs$upr - probs$lwr)
  } else {
    probs$upr + p * (probs$lwr - probs$upr)
  }
  qt <- truncated_paired(quantile, x, p = p, ..., tail = tail, flip = probs$flip)
  # The smallest attainable value of an integer supported distribution
  lwr <- x[["lower"]]
  lwr[lattice] <- ceiling(lwr[lattice])
  pmin(pmax(lwr, qt), x[["upper"]])
}

#' @export
cdf.dist_truncated <- function(x, q, ..., tail = "lower"){
  q_lwr <- q < x[["lower"]]
  q_upr <- q > x[["upper"]]
  lattice <- is_lattice(x[["dist"]])
  q <- vec_recycle(q, vec_size(x))
  probs <- truncated_probs(x, lattice, tail)
  cdf_q <- truncated_paired(cdf, x, q = q, ..., tail = tail, flip = probs$flip)
  # The mass between `q` and the bound where the c.d.f. of `tail` is 0
  from <- if (tail == "lower") probs$lwr else probs$upr
  lower <- as.numeric(tail == "lower")
  ifelse(q_lwr, 1 - lower, ifelse(q_upr, lower, abs(cdf_q - from)/probs$mass))
}

# Apply `cdf()` or `quantile()` to the base distributions with `tail`, or the other
# tail for those in `flip` (see `truncated_probs()`)
truncated_paired <- function(.f, x, ..., tail, flip) {
  dist <- x[["dist"]]
  if (!length(flip)) return(dist_paired(.f, dist, ..., tail = tail))
  out <- numeric(vec_size(x))
  n <- length(out)
  args <- list2(...)
  apply_tail <- function(i, tail) {
    # Arguments with a value for each distribution are paired with them
    a <- lapply(args, function(a) if (vec_size(a) == n) vec_slice(a, i) else a)
    inject(dist_paired(.f, dist[i], !!!a, tail = tail))
  }
  keep <- setdiff(seq_len(n), flip)
  if (length(keep)) out[keep] <- apply_tail(keep, tail)
  out[flip] <- apply_tail(flip, if (tail == "lower") "upper" else "lower")
  out
}

#' @export
generate.dist_truncated <- function(x, times, ...){
  # Inverse transform sampling, with each distribution repeated `times` times
  x_rep <- vec_slice(x, rep(vec_seq_along(x), times))
  vec_chop(quantile(x_rep, stats::runif(sum(times)), ...), sizes = times)
}

#' @export
mean.dist_truncated <- function(x, ...) {
  dist <- x[["dist"]]
  lower <- x[["lower"]]
  upper <- x[["upper"]]
  fam <- family(dist)
  is_sample <- fam %in% "sample"
  is_normal <- fam %in% "normal"
  is_discrete <- !is_sample & is_lattice(dist)
  is_other <- !(is_sample | is_normal | is_discrete)

  out <- numeric(vec_size(x))
  if (any(is_sample)) {
    out[is_sample] <- unlist(.mapply(
      function(y, lwr, upr) mean(y[y >= lwr & y <= upr]),
      list(parameters(vec_slice(dist, is_sample))$x, lower[is_sample], upper[is_sample]),
      NULL
    ))
  }
  if (any(is_normal)) {
    par <- parameters(vec_slice(dist, is_normal))
    mass <- truncated_probs(vec_slice(x, is_normal), rep_len(FALSE, sum(is_normal)))$mass
    a <- (lower[is_normal] - par$mu) / par$sigma
    b <- (upper[is_normal] - par$mu) / par$sigma
    out[is_normal] <- par$mu + (stats::dnorm(a) - stats::dnorm(b))/mass*par$sigma
  }
  if (any(is_discrete)) {
    out[is_discrete] <- truncated_lattice_moments(vec_slice(x, is_discrete))$mean
    # Use the default when the points can't be enumerated
    is_other <- is_other | is.nan(out)
  }
  if (any(is_other)) {
    out[is_other] <- mean.dist_default(vec_slice(x, is_other), ...)
  }
  out
}

#' @export
covariance.dist_truncated <- function(x, ...) {
  out <- rep(NaN, vec_size(x))
  fam <- family(x[["dist"]])
  is_normal <- fam %in% "normal"
  is_discrete <- !(fam %in% "sample") & is_lattice(x[["dist"]])
  if (any(is_normal)) {
    par <- parameters(vec_slice(x[["dist"]], is_normal))
    a <- (x[["lower"]][is_normal] - par$mu) / par$sigma
    b <- (x[["upper"]][is_normal] - par$mu) / par$sigma
    # Use the lower tail, where the probabilities are accurate
    lwr <- ifelse(a > 0, -b, a)
    upr <- ifelse(a > 0, -a, b)
    # z * dnorm(z) is 0 at infinite limits
    zd <- function(z) ifelse(is.finite(z), z * stats::dnorm(z), 0)
    p <- stats::pnorm(upr) - stats::pnorm(lwr)
    out[is_normal] <- par$sigma^2 * (
      1 + (zd(lwr) - zd(upr)) / p - ((stats::dnorm(lwr) - stats::dnorm(upr)) / p)^2
    )
  }
  if (any(is_discrete)) {
    out[is_discrete] <- truncated_lattice_moments(vec_slice(x, is_discrete))$variance
  }
  # Use the default when the points can't be enumerated
  is_other <- is.nan(out) & !is_normal
  if (any(is_other)) {
    out[is_other] <- covariance.dist_default(vec_slice(x, is_other), ...)
  }
  out
}

# The default `variance()` computes one distribution at a time
#' @export
variance.dist_truncated <- covariance.dist_truncated

# `lattice_moments()` of truncated distributions on the integers. The masses of
# the base distribution are summed within the bounds, so that the c.d.f. at the
# bounds is only needed once per distribution.
truncated_lattice_moments <- function(x) {
  probs <- truncated_probs(x, rep_len(TRUE, vec_size(x)))
  start <- suppressWarnings(truncated_paired(
    quantile, x, p = (probs$lwr + probs$upr) / 2, tail = "lower", flip = probs$flip
  ))
  lattice_moments(x[["dist"]], support(x), start, probs$mass)
}
