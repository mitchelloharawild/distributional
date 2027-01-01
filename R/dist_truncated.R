#' Truncate a distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Note that the samples are generated using inverse transform sampling, and the
#' means and variances of most distributions are computed by numerical integration.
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
#'   is approximated numerically for other distributions. Numerical integration is
#'   also used for the moments of a Normal distribution truncated to a narrow
#'   interval or a far tail, where the closed forms are inaccurate.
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
  m <- point_mass_at(dist, lower[other])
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
    known <- paste(c("lwr", "upr"), tail, sep = "_")
    if (all(known %in% fields(x))) return(list(lwr = x[[known[1L]]], upr = x[[known[2L]]]))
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

# Store what `quantile()`, `density()` and `cdf()` need to know about the base
# distributions, which is slow to repeat for each of the many points used to
# integrate some families.
truncated_store_probs <- function(x) {
  lattice <- is_lattice(x[["dist"]])
  args <- list(dist = x[["dist"]], lower = x[["lower"]], upper = x[["upper"]], lattice = lattice)
  for (tail in c("lower", "upper")) {
    args[[paste0("lwr_", tail)]] <- cdf_truncated_lower(x, lattice, tail = tail)
    args[[paste0("upr_", tail)]] <- dist_paired(cdf, x[["dist"]], q = x[["upper"]], tail = tail)
  }
  dist_record(new_dist(!!!args, class = "dist_truncated"))
}

truncated_is_lattice <- function(x) {
  if ("lattice" %in% fields(x)) x[["lattice"]] else is_lattice(x[["dist"]])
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
n_variates.dist_truncated <- function(x, ...) n_variates(x[["dist"]])

#' @export
density.dist_truncated <- function(x, at, ...){
  in_lim <- at >= x[["lower"]] & at <= x[["upper"]]
  mass <- truncated_probs(x, truncated_is_lattice(x))$mass
  ifelse(in_lim, dist_paired(density, x[["dist"]], at = at, ...)/mass, 0)
}

# The mass of the base distribution inside the bounds, normalised as in
# `density()` and `cdf()`. The bounds are closed, so the mass at a bound is
# kept. For distributions on the integers, `at` is first rounded as in
# `point_mass_at.dist_default()`, so that a value within rounding error of a
# bound is inside it.
#' @export
point_mass_at.dist_truncated <- function(x, at, ...){
  lattice <- truncated_is_lattice(x)
  at <- vec_recycle(at, vec_size(x))
  int <- which(lattice & lattice_integer(at))
  at[int] <- round(at[int])
  in_lim <- at >= x[["lower"]] & at <= x[["upper"]]
  mass <- truncated_probs(x, lattice)$mass
  ifelse(in_lim, point_mass_at(x[["dist"]], at)/mass, 0)
}

#' @export
quantile.dist_truncated <- function(x, p, ..., tail = "lower"){
  lattice <- truncated_is_lattice(x)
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
modes.dist_truncated <- function(x, n = 512, ...) {
  dist <- x[["dist"]]
  out <- vector("list", vec_size(x))
  i <- which(is_dist_unimodal(dist) & is_dist_continuous(dist) & !is_dist_multivariate(dist))
  if (length(i)) {
    lower <- x[["lower"]][i]
    upper <- x[["upper"]][i]
    dist <- dist[i]
    mode <- modes(dist, global = TRUE, n = n)
    q <- matrix(unlist(quantile(dist, c(0, 0.25, 0.75, 1))), nrow = 4L)
    # Flat peaks are level beside their midpoint
    step <- 1e-3 * (q[3L, ] - q[2L, ])
    top <- dist_paired(log_density, dist, at = mode)
    beside <- pmax(
      dist_paired(log_density, dist, at = mode - step),
      dist_paired(log_density, dist, at = mode + step)
    )
    ok <- which(beside < top - 1e-9 & lower < q[4L, ] & upper > q[1L, ])
    # The highest density is at the mode, or the bound nearest to it
    out[i[ok]] <- as.list(pmin(pmax(mode, lower), upper)[ok])
  }
  # Other distributions are searched one at a time
  for (i in which(lengths(out) == 0L)) {
    out[i] <- modes.dist_default(vec_slice(x, i), n = n, ...)
  }
  out
}

#' @export
mode_points.dist_truncated <- function(x, n) {
  pts <- mode_points(dist_elem(x[["dist"]], 1L), n)
  pts <- c(NextMethod(), pts[pts >= x[["lower"]] & pts <= x[["upper"]]])
  sort(unique(pts))
}

#' @export
cdf.dist_truncated <- function(x, q, ..., tail = "lower"){
  q_lwr <- q < x[["lower"]]
  q_upr <- q > x[["upper"]]
  lattice <- truncated_is_lattice(x)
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
mean.dist_truncated <- function(x, ...) truncated_moments(x, "mean", ...)

#' @export
covariance.dist_truncated <- function(x, ...) truncated_moments(x, "variance", ...)

#' @export
is_dist_discrete.dist_truncated <- function(x, ...) {
  dist <- x[["dist"]]
  # The bounds of a mixed distribution can remove either part
  ifelse(is_dist_discrete(dist), TRUE, ifelse(is_dist_continuous(dist), FALSE, NA))
}

#' @export
is_dist_continuous.dist_truncated <- function(x, ...) {
  dist <- x[["dist"]]
  ifelse(is_dist_continuous(dist), TRUE, ifelse(is_dist_discrete(dist), FALSE, NA))
}

#' @export
is_dist_unimodal.dist_truncated <- function(x, ...) {
  # Truncation can also remove modes
  ifelse(is_dist_unimodal(x[["dist"]]), TRUE, NA)
}

# The default `variance()` computes one distribution at a time
#' @export
variance.dist_truncated <- covariance.dist_truncated

# The mean or variance (`stat`) of truncated distributions
truncated_moments <- function(x, stat, ...) {
  # Samples, mixtures and similar distributions are computed from their parts
  parts <- point_mass_parts(x, detect = FALSE)
  if (!all(parts$whole)) {
    rest <- function(stat) if (stat == "mean") mean(parts$rest) else variance(parts$rest)
    return(parts_moments(parts, parts$x, rest, stat))
  }

  dist <- x[["dist"]]
  is_normal <- family(dist) %in% "normal"
  is_discrete <- !is_normal & is_lattice(dist)
  is_other <- !(is_normal | is_discrete)

  out <- numeric(vec_size(x))
  if (any(is_normal)) {
    out[is_normal] <- truncated_normal_moments(vec_slice(x, is_normal))[[stat]]
  }
  if (any(is_discrete)) {
    out[is_discrete] <- truncated_lattice_moments(vec_slice(x, is_discrete))[[stat]]
    # Use the other methods when the points can't be enumerated
    is_other <- is_other | (is_discrete & is.nan(out))
  }
  if (any(is_other)) {
    y <- truncated_store_probs(vec_slice(x, is_other))
    # Most can be integrated together, and the others one at a time
    res <- rep(NA_real_, vec_size(y))
    grid <- has_quantile_method(y[["dist"]])
    if (any(grid)) {
      res[grid] <- expect_score_grid(
        class_distribution(list(vec_slice(y, grid))), rep(list(identity), sum(grid))
      )[[stat]]
    }
    todo <- is.na(res)
    if (any(todo)) {
      .f <- if (stat == "mean") mean.dist_default else covariance.dist_default
      res[todo] <- .f(vec_slice(y, todo), ...)
    }
    out[is_other] <- res
  }
  out
}

# The mean and variance of truncated normal distributions.
#
# The closed forms lose their precision for bounds which are close together or
# far into a tail, as they are the difference of much larger terms. The moments
# of these are integrated from the bound nearest to the mean of the normal
# distribution, without needing the probability within the bounds (which can
# underflow to 0).
truncated_normal_moments <- function(x) {
  par <- parameters(x[["dist"]])
  a <- (x[["lower"]] - par$mu) / par$sigma
  b <- (x[["upper"]] - par$mu) / par$sigma
  # Reflect bounds in the upper tail to the lower tail, where the probabilities
  # are accurate
  flip <- a > 0
  lwr <- ifelse(flip, -b, a)
  upr <- ifelse(flip, -a, b)
  # z * dnorm(z) is 0 at infinite limits
  zd <- function(z) ifelse(is.finite(z), z * stats::dnorm(z), 0)
  p <- stats::pnorm(upr) - stats::pnorm(lwr)
  m <- (stats::dnorm(lwr) - stats::dnorm(upr)) / p
  v <- 1 + (zd(lwr) - zd(upr)) / p - m^2

  width <- (x[["upper"]] - x[["lower"]]) / par$sigma
  for (i in which(is.finite(width + upr) & width < 1 | is.finite(upr) & upr < -4)) {
    z <- truncated_normal_integrate(-upr[i], width[i])
    m[i] <- upr[i] - z$mean
    v[i] <- z$variance
  }
  list(
    mean = par$mu + ifelse(flip, -m, m) * par$sigma,
    variance = par$sigma^2 * v
  )
}

# The mean and variance of the distance from a bound `at` of a standard normal
# distribution, which is truncated to `at` and `at + width`. The density of the
# distance `t` is proportional to exp(-at * t - t^2 / 2), and is negligible
# (less than exp(-50) of its value at the bound) beyond `end`.
truncated_normal_integrate <- function(at, width) {
  end <- min(width, 100 / (sqrt(max(at, 0)^2 + 100) + max(at, 0)))
  m <- vapply(0:2, function(k) {
    stats::integrate(
      function(s) s^k * exp(-at * end * s - (end * s)^2 / 2), 0, 1, rel.tol = 1e-10
    )$value
  }, numeric(1L))
  mu <- m[2L] / m[1L]
  list(mean = end * mu, variance = end^2 * (m[3L] / m[1L] - mu^2))
}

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
