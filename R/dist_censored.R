#' Censor a distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Censoring limits the observable values of a distribution to the interval
#' `[lower, upper]`. Unlike truncation (see [dist_truncated()]), which discards
#' the probability outside the bounds and renormalises what remains, censoring
#' piles the probability outside the bounds onto the bounds themselves. A
#' censored random variable is the base random variable clamped to the bounds,
#' \eqn{Y = \min(\max(X, a), b)}.
#'
#' Censoring at both bounds is also known as Huberisation (as in the
#' `HuberizedDistribution` of the distr6 package), so a Huberised distribution
#' is created with `dist_censored(dist, lower, upper)`.
#'
#' @param dist The distribution(s) to censor.
#' @param lower,upper The censoring bounds. Values of the distribution below
#'   `lower` are observed as `lower`, and values above `upper` are observed as
#'   `upper`. Where `lower == upper`, the result is [dist_degenerate()] at that
#'   value.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_censored")`
#'
#'   In the following, let \eqn{Y} be a censored random variable with
#'   underlying distribution \eqn{X}, censoring bounds `lower` = \eqn{a} and
#'   `upper` = \eqn{b}, where \eqn{F_X(x)} is the c.d.f. of \eqn{X} and
#'   \eqn{f_X(x)} is the p.d.f. (or p.m.f.) of \eqn{X}. Let
#'   \eqn{F_X(b^-) = P(X < b)} be the left limit of the c.d.f. at \eqn{b}. For
#'   continuous \eqn{X} this equals \eqn{F_X(b)}, and for \eqn{X} supported on
#'   the integers it is \eqn{F_X(\lceil b \rceil - 1)}.
#'
#'   The probability masses at the bounds are
#'
#'   \deqn{
#'     P(Y = a) = P(X \le a) = F_X(a), \quad
#'     P(Y = b) = P(X \ge b) = 1 - F_X(b^-)
#'   }{
#'     P(Y = a) = P(X <= a) = F_X(a), P(Y = b) = P(X >= b) = 1 - F_X(b-)
#'   }
#'
#'   so that for discrete \eqn{X} the mass at a bound includes the mass of
#'   \eqn{X} at that bound.
#'
#'   **Support**: The support of \eqn{X} clamped to \eqn{[a, b]}. The support of
#'   a discrete distribution remains on the integers when the finite bounds are
#'   integers.
#'
#'   **Mean**: Computed from the masses at the bounds and the expectation of
#'   \eqn{X} between the bounds:
#'
#'   \deqn{
#'     E(Y) = a F_X(a) + b (1 - F_X(b^-)) + E(X \cdot 1\{a < X < b\})
#'   }{
#'     E(Y) = a * F_X(a) + b * (1 - F_X(b-)) + E(X * 1{a < X < b})
#'   }
#'
#'   where the last term is integrated numerically for continuous \eqn{X} and
#'   summed for discrete \eqn{X}. For a censored Normal distribution with
#'   underlying mean \eqn{\mu} and standard deviation \eqn{\sigma} this is
#'
#'   \deqn{
#'     E(Y) = a \Phi(\alpha) + b (1 - \Phi(\beta)) + \mu (\Phi(\beta) - \Phi(\alpha)) + \sigma (\phi(\alpha) - \phi(\beta))
#'   }{
#'     E(Y) = a * Phi(alpha) + b * (1 - Phi(beta)) + mu * (Phi(beta) - Phi(alpha)) + sigma * (phi(alpha) - phi(beta))
#'   }
#'
#'   where \eqn{\alpha = (a - \mu)/\sigma}, \eqn{\beta = (b - \mu)/\sigma},
#'   \eqn{\phi} is the standard Normal p.d.f., and \eqn{\Phi} is the
#'   standard Normal c.d.f.
#'
#'   **Variance**: \eqn{E(Y^2) - E(Y)^2}, where \eqn{E(Y^2)} is computed in
#'   the same way as the mean.
#'
#'   **Probability density function (p.d.f)**:
#'
#'   \deqn{
#'     f(y) = \begin{cases}
#'       F_X(a) & \text{if } y = a \\
#'       f_X(y) & \text{if } a < y < b \\
#'       1 - F_X(b^-) & \text{if } y = b \\
#'       0 & \text{otherwise}
#'     \end{cases}
#'   }{
#'     f(y) = F_X(a) if y = a, f_X(y) if a < y < b, 1 - F_X(b-) if y = b, 0 otherwise
#'   }
#'
#'   For discrete \eqn{X} this is the probability mass function of \eqn{Y}.
#'   For continuous \eqn{X}, \eqn{Y} is a mixed distribution: the value at a
#'   finite bound is the probability mass there, and the value between the
#'   bounds is the density of \eqn{X}. This is the density of \eqn{Y} with
#'   respect to Lebesgue measure plus counting measure at the bounds, so that
#'   `density()` gives the likelihood of a censored observation (as in Tobit
#'   models, and Distributions.jl, PyMC and Stan).
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   \deqn{
#'     F(y) = \begin{cases}
#'       0 & \text{if } y < a \\
#'       F_X(y) & \text{if } a \le y < b \\
#'       1 & \text{if } y \ge b
#'     \end{cases}
#'   }{
#'     F(y) = 0 if y < a, F_X(y) if a <= y < b, 1 if y >= b
#'   }
#'
#'   **Quantile function**:
#'
#'   \deqn{
#'     Q(p) = \min(\max(F_X^{-1}(p), a), b)
#'   }{
#'     Q(p) = min(max(F_X^(-1)(p), a), b)
#'   }
#'
#' @seealso [dist_truncated()], [dist_inflated()]
#'
#' @name dist_censored
#'
#' @examples
#' dist <- dist_censored(dist_normal(2, 1), lower = 0)
#'
#' dist
#' mean(dist)
#' variance(dist)
#'
#' generate(dist, 10)
#'
#' # The probability mass at the lower bound, and the density above it
#' density(dist, c(0, 2))
#'
#' cdf(dist, c(-1, 0, 4))
#'
#' quantile(dist, c(0.01, 0.7))
#'
#' # Censoring piles the mass outside the bounds onto them, while truncation
#' # renormalises the mass within the bounds
#' cdf(dist_censored(dist_normal(0, 1), lower = 0), 1)
#' cdf(dist_truncated(dist_normal(0, 1), lower = 0), 1)
#'
#' # Huberisation is censoring at both bounds
#' huber <- dist_censored(dist_normal(0, 1), lower = -1.345, upper = 1.345)
#' density(huber, c(-1.345, 0, 1.345))
#' mean(huber)
#' variance(huber)
#'
#' # Right-censored count data
#' dist_censored(dist_poisson(3), upper = 5)
#'
#' @export
dist_censored <- function(dist, lower = -Inf, upper = Inf){
  vec_is(dist, new_dist())
  vec_is(lower, numeric())
  vec_is(upper, numeric())
  if(any(lower > upper)){
    abort("The `lower` censoring bound must not be greater than the `upper` bound.")
  }
  out <- new_dist(dist = dist, lower = lower, upper = upper,
                  dimnames = variates(dist), class = "dist_censored")
  # Censoring to a single point gives a degenerate distribution at that point
  lower <- vec_recycle(lower, length(out))
  degen <- which(lower == vec_recycle(upper, length(out)))
  if (length(degen)) {
    out[degen] <- dist_degenerate(lower[degen])
  }
  out
}

#' @export
format.dist_censored <- function(x, ...){
  lwr_bracket <- ifelse(is.finite(x[["lower"]]), "[", "(")
  upr_bracket <- ifelse(is.finite(x[["upper"]]), "]", ")")
  sprintf(
    "cens(%s)%s%s,%s%s",
    format(x[["dist"]]),
    lwr_bracket,
    x[["lower"]],
    x[["upper"]],
    upr_bracket
  )
}

# The probability masses piled onto the censoring bounds, P(X <= lower) and
# P(X >= upper). The latter includes the point mass of the base distribution at
# `upper`, as for the lower truncation bound in `cdf_truncated_lower()`.
censored_mass <- function(x) {
  dist <- x[["dist"]]
  lwr <- x[["lower"]]
  upr <- x[["upper"]]
  at_lwr <- dist_paired(cdf, dist, q = lwr)
  at_upr <- cdf_truncated_lower(
    list(dist = dist, lower = upr), is_lattice(dist), tail = "upper"
  )
  list(
    lower = ifelse(is.finite(lwr), at_lwr, 0),
    upper = ifelse(is.finite(upr), at_upr, 0)
  )
}

# Replace the values of a statistic of the base distribution at points outside
# and on the censoring bounds
censored_points <- function(x, at, inside) {
  mass <- censored_mass(x)
  par <- vec_recycle_common(
    inside = inside, at = at, lwr = x[["lower"]], upr = x[["upper"]],
    m_lwr = mass$lower, m_upr = mass$upper
  )
  out <- par$inside
  out[which(par$at < par$lwr | par$at > par$upr)] <- 0
  on_lwr <- which(par$at == par$lwr)
  out[on_lwr] <- par$m_lwr[on_lwr]
  on_upr <- which(par$at == par$upr)
  out[on_upr] <- par$m_upr[on_upr]
  out[is.na(par$at)] <- NA_real_
  out
}

#' @export
density.dist_censored <- function(x, at, ...){
  censored_points(x, at, dist_paired(density, x[["dist"]], at = at, ...))
}

#' @export
point_mass_at.dist_censored <- function(x, at, ...){
  censored_points(x, at, point_mass_at(x[["dist"]], at))
}

#' @export
is_dist_discrete.dist_censored <- function(x, ...) {
  mass <- censored_mass(x)
  is_dist_discrete(x[["dist"]]) | mass$lower + mass$upper >= 1
}

#' @export
is_dist_continuous.dist_censored <- function(x, ...) {
  # Any probability beyond the bounds is a point mass
  mass <- censored_mass(x)
  is_dist_continuous(x[["dist"]]) & mass$lower == 0 & mass$upper == 0
}

#' @export
quantile.dist_censored <- function(x, p, ..., tail = "lower"){
  qt <- dist_paired(quantile, x[["dist"]], p = p, ..., tail = tail)
  pmin(pmax(x[["lower"]], qt), x[["upper"]])
}

#' @export
cdf.dist_censored <- function(x, q, ..., tail = "lower"){
  par <- vec_recycle_common(
    base = dist_paired(cdf, x[["dist"]], q = q, ..., tail = tail),
    q = q, lwr = x[["lower"]], upr = x[["upper"]]
  )
  out <- par$base
  out[which(par$q < par$lwr)] <- if (tail == "lower") 0 else 1
  out[which(par$q >= par$upr)] <- if (tail == "lower") 1 else 0
  out[is.na(par$q)] <- NA_real_
  out
}

#' @export
generate.dist_censored <- function(x, times, ...){
  r <- generate(x[["dist"]], times = list(vec_recycle(times, vec_size(x))), ...)
  .mapply(
    function(r, lwr, upr) pmin(pmax(r, lwr), upr),
    list(r, x[["lower"]], x[["upper"]]), NULL
  )
}

#' @export
support.dist_censored <- function(x, ...){
  sup <- support(x[["dist"]])
  proto <- field(sup, "x")
  lim <- field(sup, "lim")
  closed <- field(sup, "closed")
  lower <- x[["lower"]]
  upper <- x[["upper"]]
  for (i in vec_seq_along(x)) {
    # Integer support is kept when censoring at integers
    if (is.integer(proto[[i]]) || is.logical(proto[[i]])) {
      bounds <- c(lower[i], upper[i])
      bounds <- bounds[is.finite(bounds)]
      if (length(bounds)) {
        proto[[i]] <- if (all(bounds == round(bounds))) integer() else numeric()
      }
    }
    l <- lim[[i]]
    # Unknown limits of the base support are bounded by the censoring bounds
    if (is.na(l[1]) && is.finite(lower[i])) l[1] <- lower[i]
    if (is.na(l[2]) && is.finite(upper[i])) l[2] <- upper[i]
    # The censored support is the base support clamped to [lower, upper], where
    # limits moved onto a bound are attained (the mass outside is piled there)
    lim[[i]] <- pmin(pmax(l, lower[i]), upper[i])
    closed[[i]] <- closed[[i]] | (!is.na(lim[[i]]) & lim[[i]] != l)
  }
  new_support_region(proto, lim, closed)
}

# The raw moment E(Y^k) of one censored distribution (`x` is a record of size
# 1), computed from the masses at the bounds and E(X^k 1{lower < X < upper}) of
# the base distribution.
censored_raw_moment <- function(x, k) {
  dist <- x[["dist"]]
  lwr <- x[["lower"]]
  upr <- x[["upper"]]
  mass <- unlist(censored_mass(x), use.names = FALSE)
  # The bounds only contribute when they are finite (otherwise the mass is 0)
  finite <- is.finite(c(lwr, upr))
  bnd <- sum(c(lwr, upr)[finite]^k * mass[finite])

  dens <- function(at) {
    out <- density(dist, at)
    if (is.list(out)) out[[1L]] else out
  }

  if (!is_lattice(dist)) {
    mid <- tryCatch(
      stats::integrate(function(at) at^k * dens(at), lwr, upr)$value,
      error = function(e) NA_real_
    )
    return(bnd + mid)
  }

  # The integers strictly between the bounds, within the base support
  lim <- field(support(dist), "lim")[[1L]]
  lim[is.na(lim)] <- c(-Inf, Inf)[is.na(lim)]
  lo <- max(floor(lwr) + 1, lim[1])
  hi <- min(ceiling(upr) - 1, lim[2])
  if (hi < lo) return(bnd)
  if (is.finite(lo) && is.finite(hi) && hi - lo < 1e6) {
    at <- seq(lo, hi)
    return(bnd + sum(at^k * dens(at)))
  }

  # Infinitely many integers between the bounds: remove the (finitely many)
  # censored values from the base distribution's moment
  if ((is.finite(lwr) && !is.finite(lim[1])) || (is.finite(upr) && !is.finite(lim[2]))) {
    return(NA_real_)
  }
  base <- switch(k,
    mean(dist),
    variance(dist) + mean(dist)^2
  )
  tail_moment <- function(from, to) {
    if (to < from) return(0)
    at <- seq(from, to)
    sum(at^k * dens(at))
  }
  lwr_tail <- if (is.finite(lwr)) tail_moment(lim[1], floor(lwr)) else 0
  upr_tail <- if (is.finite(upr)) tail_moment(ceiling(upr), lim[2]) else 0
  bnd + base - lwr_tail - upr_tail
}

#' @export
mean.dist_censored <- function(x, ...) {
  dist <- x[["dist"]]
  lower <- x[["lower"]]
  upper <- x[["upper"]]
  fam <- family(dist)
  is_sample <- fam %in% "sample"
  is_normal <- fam %in% "normal"

  out <- numeric(vec_size(x))
  if (any(is_sample)) {
    out[is_sample] <- unlist(.mapply(
      function(y, lwr, upr) mean(pmin(pmax(y, lwr), upr)),
      list(parameters(vec_slice(dist, is_sample))$x, lower[is_sample], upper[is_sample]),
      NULL
    ))
  }
  if (any(is_normal)) {
    mass <- censored_mass(vec_slice(x, is_normal))
    par <- parameters(vec_slice(dist, is_normal))
    lwr <- lower[is_normal]
    upr <- upper[is_normal]
    a <- (lwr - par$mu) / par$sigma
    b <- (upr - par$mu) / par$sigma
    bnd <- ifelse(mass$lower > 0, lwr * mass$lower, 0) +
      ifelse(mass$upper > 0, upr * mass$upper, 0)
    out[is_normal] <- bnd + par$mu * (stats::pnorm(b) - stats::pnorm(a)) +
      par$sigma * (stats::dnorm(a) - stats::dnorm(b))
  }
  for (i in which(!(is_sample | is_normal))) {
    out[i] <- censored_raw_moment(vec_slice(x, i), 1)
  }
  out
}

#' @export
covariance.dist_censored <- function(x, ...) {
  fam <- family(x[["dist"]])
  vapply(vec_seq_along(x), function(i) {
    xi <- vec_slice(x, i)
    if (fam[i] %in% "sample") {
      y <- parameters(xi[["dist"]])$x[[1L]]
      stats::var(pmin(pmax(y, xi[["lower"]]), xi[["upper"]]))
    } else {
      censored_raw_moment(xi, 2) - mean(xi)^2
    }
  }, numeric(1L))
}
