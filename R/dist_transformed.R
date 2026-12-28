#' Modify a distribution with a transformation
#'
#' @description
#' `r lifecycle::badge('maturing')`
#'
#' A transformed distribution applies a monotonic transformation to an existing
#' distribution. This is useful for creating derived distributions such as 
#' log-normal (exponential transformation of normal), or other custom 
#' transformations of base distributions.
#'
#' The [`density()`] method is approximate as it is based on numerical
#' derivatives. The [`mean()`] and [`variance()`] methods are computed by
#' numerical integration over the base distribution.
#'
#' @param dist A univariate distribution vector.
#' @param transform A function used to transform the distribution. This
#' transformation should be monotonic over the region of the base distribution's
#' mass (see Details).
#' @param inverse The inverse of the `transform` function.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_transformed")`
#'
#'   Let \eqn{Y = g(X)} where \eqn{X} is the base distribution with
#'   transformation function `transform` = \eqn{g} and `inverse` = \eqn{g^{-1}}.
#'   The transformation \eqn{g} must be monotonic so that the mapping between
#'   \eqn{X} and \eqn{Y} is invertible.
#'
#'   The direction of the transformation (increasing or decreasing) is detected
#'   by probing \eqn{g} at quantiles spanning the region of mass of \eqn{X},
#'   rather than at the (frequently infinite) support limits. A transformation
#'   that is monotonic where \eqn{X} has mass but not in its far tails (for
#'   example \eqn{g(x) = x^2} applied to a Normal whose mass is positive) is
#'   therefore treated as monotonic. When \eqn{g} is *not* monotonic over the
#'   region of mass, `cdf()` and `quantile()` are not well-defined from the
#'   single stored `inverse` and return `NA` with a warning.
#'
#'   The exception is a non-monotonic transformation of a distribution on the
#'   integers (such as `(dist_poisson(3) - 3)^2`). Its `cdf()`, `density()`
#'   (probability mass) and comparisons (such as `x >= 4`) are computed exactly
#'   by summing over the support of \eqn{X}:
#'   \deqn{
#'     P(Y \in A) = \sum_{x} P(X = x) 1\{g(x) \in A\}.
#'   }{
#'     P(Y in A) = sum over x of P(X = x) 1{g(x) in A}.
#'   }
#'   A finite support is enumerated exactly. An infinite support is enumerated
#'   between the lower and upper tail quantiles at \eqn{10^{-12}}, dropping a
#'   mass of less than \eqn{2 \times 10^{-12}}{2e-12}. When this is more than
#'   a million points (such as for `abs(dist_poisson(1e13) - 1e13)`), the
#'   result is `NA` with a warning. Quantiles of non-monotonic transformations
#'   are always `NA`.
#'
#'   **Support**: \eqn{g(S_X)} where \eqn{S_X} is the support of \eqn{X}. When
#'   \eqn{g} cannot be verified to be monotonic over the whole support, the
#'   support limits are reported as unknown (`NA`). The support of a
#'   transformed discrete distribution is on the integers only when \eqn{g}
#'   maps the integers of its support to integers (such as
#'   `-dist_poisson(3)`), and is otherwise reported as an interval of the
#'   real numbers (such as `0.1 * dist_poisson(3)`).
#'
#'   **Mean**: Computed numerically from the base distribution \eqn{X}, without
#'   requiring the inverse of \eqn{g} (so \eqn{g} may be non-monotonic):
#'
#'   \deqn{
#'     E(Y) = E[g(X)] = \int_0^1 g(Q_X(p)) \, dp
#'   }{
#'     E(Y) = E[g(X)] = int_0^1 g(Q_X(p)) dp
#'   }
#'
#'   where \eqn{Q_X} is the quantile function of \eqn{X}. For smooth
#'   transformations this is computed for all of the distributions together with
#'   a fixed quadrature rule, using the substitution \eqn{p = \Phi(z)}{p = Phi(z)}.
#'   If a second rule doesn't agree (to a relative tolerance of 1e-10), it is
#'   integrated adaptively with [`stats::integrate()`], which is much slower.
#'   This is usually because \eqn{g(Q_X(p))} has a kink, jump or singularity, or
#'   is heavy tailed. In adaptive integration the far tails of \eqn{X}, which can't be resolved
#'   by probabilities near 1, are instead integrated as
#'   \eqn{\int g(x) f_X(x) \, dx}{int g(x) f_X(x) dx} using the density of
#'   \eqn{X}. When \eqn{X} is discrete on the integers, the expectation is
#'   instead summed over its support,
#'   \eqn{\sum_x g(x) P(X = x)}{sum_x g(x) P(X = x)}. When \eqn{X} is a sample
#'   ([dist_sample()]), its draws are transformed.
#'
#'   Following the closed-form moments of distributions such as
#'   [dist_cauchy()] and [dist_student_t()], the mean is `Inf` (or `-Inf`)
#'   when the expectation diverges in one direction, and `NA` when it is
#'   undefined (it diverges in both directions, or \eqn{g(X)} is undefined
#'   with a probability of more than 1e-12). For example, the inverse of a Box-Cox
#'   transformation with \eqn{\lambda < 0}{lambda < 0} is undefined beyond
#'   \eqn{-1/\lambda}{-1/lambda}, so the mean of a back-transformed normal
#'   distribution is `NA` when it is wide enough to reach this limit. Divergence is identified from the growth of
#'   the integral over successive blocks of the tails. If the expectation
#'   can't be computed accurately, including when it can't be determined
#'   whether it diverges, `NA` is returned with a warning.
#'
#'   **Variance**: Computed in the same way as the mean, as
#'   \eqn{\mathrm{Var}(Y) = E[(g(X) - E(Y))^2]}{Var(Y) = E[(g(X) - E(Y))^2]}.
#'
#'   **Probability density function (p.d.f)**: Using the change of variables 
#'   formula:
#'
#'   \deqn{
#'     f_Y(y) = f_X(g^{-1}(y)) \left|\frac{d}{dy}g^{-1}(y)\right|
#'   }{
#'     f_Y(y) = f_X(g^(-1)(y)) |d/dy g^(-1)(y)|
#'   }
#'
#'   where \eqn{f_X} is the p.d.f. of the base distribution and the Jacobian
#'   \eqn{|d/dy \, g^{-1}(y)|} is computed numerically using 
#'   [`numDeriv::jacobian()`].
#'
#'   For a discrete base distribution, the probability mass function is the
#'   mass at the preimage, \eqn{P(Y = y) = P(X = g^{-1}(y))}, without the
#'   Jacobian. It is 0 when \eqn{y} is not the image of a point in the
#'   support (such as odd numbers for `2 * dist_poisson(3)`).
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   For monotonically increasing \eqn{g}:
#'   \deqn{
#'     F_Y(y) = F_X(g^{-1}(y))
#'   }{
#'     F_Y(y) = F_X(g^(-1)(y))
#'   }
#'
#'   For monotonically decreasing \eqn{g}:
#'   \deqn{
#'     F_Y(y) = 1 - F_X(g^{-1}(y)) + P(X = g^{-1}(y))
#'   }{
#'     F_Y(y) = 1 - F_X(g^(-1)(y)) + P(X = g^(-1)(y))
#'   }
#'
#'   where \eqn{F_X} is the c.d.f. of the base distribution. The probability
#'   mass \eqn{P(X = g^{-1}(y))} is 0 for continuous distributions.
#'
#'   **Quantile function**: The inverse of the c.d.f.
#'
#'   For monotonically increasing \eqn{g}:
#'   \deqn{
#'     Q_Y(p) = g(Q_X(p))
#'   }{
#'     Q_Y(p) = g(Q_X(p))
#'   }
#'
#'   For monotonically decreasing \eqn{g}:
#'   \deqn{
#'     Q_Y(p) = g(Q_X(1-p))
#'   }{
#'     Q_Y(p) = g(Q_X(1-p))
#'   }
#'
#'   where \eqn{Q_X} is the quantile function of the base distribution.
#'
#' @seealso [numDeriv::jacobian()], [stats::integrate()]
#'
#' @examples
#' # Create a log normal distribution
#' dist <- dist_transformed(dist_normal(0, 0.5), exp, log)
#' density(dist, 1) # dlnorm(1, 0, 0.5)
#' cdf(dist, 4) # plnorm(4, 0, 0.5)
#' quantile(dist, 0.1) # qlnorm(0.1, 0, 0.5)
#' generate(dist, 10) # rlnorm(10, 0, 0.5)
#'
#' @export
dist_transformed <- function(dist, transform, inverse){
  vec_is(dist, new_dist())
  if(is.function(transform)) transform <- list(transform)
  if(is.function(inverse)) inverse <- list(inverse)
  new_dist(dist = dist,
           transform = transform, inverse = inverse,
           dimnames = variates(dist), class = "dist_transformed")
}

#' @export
format.dist_transformed <- function(x, ...){
  sprintf(
    "t(%s)",
    format(x[["dist"]])
  )
}

# The transformations are functions, so distributions can only be handled
# together when they share the same `transform` and `inverse`. This splits the
# positions of `x` into such groups (usually a single group, as in
# `exp(dist_normal(1:3))`), calls `.f(dist, transform, inverse, idx)` once for
# each group with its inner distributions, `idx` being their positions in `x`,
# and returns the results (each of size `length(idx)`) in the order of `x`.
transformed_by_group <- function(x, .f) {
  tf <- x[["transform"]]
  inv <- x[["inverse"]]
  dist <- x[["dist"]]
  n <- vec_size(x)

  # Group positions by identical functions
  group <- vec_group_id(vctrs::new_data_frame(list(
    tf = fn_group_id(tf), inv = fn_group_id(inv)
  )))

  if (attr(group, "n") == 1L) {
    return(.f(dist, tf[[1L]], inv[[1L]], seq_len(n)))
  }
  idx <- unname(split(seq_len(n), group))
  res <- lapply(idx, function(i) {
    .f(dist[i], tf[[i[1L]]], inv[[i[1L]]], i)
  })
  vec_slice(vec_c(!!!res), order(unlist(idx)))
}

# Positions `idx` of an argument paired with the distributions (size `n`), or
# the argument itself when it is recycled (size 1)
transformed_arg <- function(a, idx, n) {
  if (vec_size(a) == n) vec_slice(a, idx) else vec_recycle(a, length(idx))
}

# Direction of the transformation `f` for each of the distributions in `dist`
# (see `monotonic_dir()`)
transformed_dir <- function(f, dist, p = seq(0, 1, length.out = 23L)[2:22]) {
  n <- vec_size(dist)
  # Shortcut for identity function (used widely in ggdist)
  if(!is.primitive(f) && identical(body(f), as.name(names(formals(f))))) {
    return(rep(1L, n))
  }
  q <- quantile(dist, p)
  if (!is.list(q)) q <- list(q)
  vapply(q, function(qi) monotonic_dir_q(f, qi), integer(1L))
}

# The support of the distributions `dist` transformed by `tf`, from the
# support of `dist` (`base_sup`)
transformed_support <- function(dist, tf, inv, base_sup = support(dist)) {
  lim <- field(base_sup, "lim")
  closed <- field(base_sup, "closed")

  # Mapping the support limits through the transform and sorting them only
  # gives the correct image when the transform is monotonic over the *whole*
  # support. Probe monotonicity across the support (reaching toward the limits
  # via extreme base quantiles); if it cannot be verified, or a limit maps to
  # NA, return unknown (NA) limits rather than a wrong image. The clamping in
  # `cdf()` and `density()` is guarded on `!is.na(lim)` and degrades to no
  # clamping. Computing the exact image for non-monotonic transforms (via
  # interior critical points) is left as a follow-up (see #9).
  tail <- 10^(-8:-2)
  p <- sort(unique(c(tail, seq(0, 1, length.out = 23L)[2:22], 1 - tail)))
  dir <- transformed_dir(tf, dist, p)
  for (i in vec_seq_along(dist)) {
    lim_i <- suppressWarnings(tf(lim[[i]]))
    if (all(!is.na(lim_i)) && dir[i] != 0L) {
      # A decreasing transform swaps the limits, and with them their closedness.
      if (is.unsorted(lim_i)) {
        lim_i <- rev(lim_i)
        closed[[i]] <- rev(closed[[i]])
      }
    } else {
      lim_i <- c(NA_real_, NA_real_)
    }
    lim[[i]] <- lim_i
  }
  proto <- field(base_sup, "x")
  lattice <- support_is_lattice(base_sup)
  if (any(lattice)) {
    pts <- quantile(dist[lattice], p)
    if (!is.list(pts)) pts <- list(pts)
    proto[lattice] <- .mapply(transformed_lattice_proto, list(
      proto[lattice], pts, field(base_sup, "lim")[lattice]
    ), list(tf = tf))
  }
  new_support_region(proto, lim, closed)
}

# The prototype of the support of a transformed distribution on the integers
# (or logicals), from points `pts` of its base support (its quantiles) and its
# limits `lim`. The image is still on the integers when the transformation
# maps these points (and their neighbours) to integers, up to the rounding
# error tolerated by R's discrete p-functions, as for `2 * dist_poisson(3)` or
# `-dist_poisson(3)`. Otherwise (as for `0.1 * dist_poisson(3)`) the image is
# not on the integers, and is described as a subset of the real numbers.
# Logical support is kept only when the transformation maps 0 and 1 to
# themselves.
transformed_lattice_proto <- function(proto, pts, lim, tf) {
  k <- c(pts, lim)
  k <- unique(k[is.finite(k)])
  k <- unique(c(k, k + 1))
  if (is.logical(proto)) k <- c(0, 1)
  v <- suppressWarnings(tf(k))
  v <- v[!is.na(v)]
  if (!length(v)) return(proto)
  finite <- is.finite(v)
  int <- all(abs(v[finite] - round(v[finite])) < 1e-7 * pmax(1, abs(v[finite])))
  if (!int) return(double())
  if (is.logical(proto) && !identical(sort(as.double(v)), c(0, 1))) return(integer())
  proto
}

#' @export
support.dist_transformed <- function(x, ...) {
  transformed_by_group(x, function(dist, tf, inv, idx) {
    transformed_support(dist, tf, inv)
  })
}

# The preimage `inv(at)` of `at` in the base distributions, for finding their
# point masses. The inverse is often inexact in floating point (`0.3 / 0.1` is
# `2.9999999999999996`), so it is replaced by the nearest integer when the
# transformation maps that integer back to `at`, up to rounding error. This
# doesn't rely on the inverse being exact, and leaves a value that isn't the
# image of an integer (such as 1.5 for `2 * dist_poisson(3)` at 3) as it is.
# The tolerance is a few thousand ulps (relative): wide enough for rounding
# error in the transformation, but narrow enough not to mistake neighbouring
# points of a shifted lattice (such as `dist_poisson(3) + 1e9`) for `at`.
transformed_preimage <- function(tf, inv, at) {
  y <- suppressWarnings(inv(at))
  k <- round(y)
  fwd <- suppressWarnings(tf(k))
  snap <- which(
    is.finite(fwd) & is.finite(at) & abs(fwd - at) <= 1e-12 * pmax(abs(at), abs(fwd))
  )
  y[snap] <- k[snap]
  y
}

# The mass of the base distributions `dist` at the preimage of `at`. A value
# outside the image of the support has no preimage with mass, so its mass is 0.
# Without an inverse the mass is unknown (`NA`) for discrete distributions, and
# is taken to be 0 otherwise.
#
# A non-monotonic transformation of a distribution on the integers can map
# several points to `at`, so its mass is found by enumerating the support of
# the base distribution (see `transformed_enumerate()`).
transformed_mass <- function(dist, tf, inv, at, ...) {
  lattice <- is_lattice(dist)
  y <- tryCatch(transformed_preimage(tf, inv, at), error = function(e) NULL)
  out <- if (is.null(y)) {
    ifelse(lattice, NA_real_, 0)
  } else {
    dist_paired(point_mass, dist, at = y, ...)
  }
  if (any(lattice)) {
    nonmono <- which(lattice)
    nonmono <- nonmono[transformed_dir(tf, dist[nonmono]) == 0L]
    if (length(nonmono)) {
      out[nonmono] <- transformed_enumerate(dist[nonmono], tf, vec_recycle(at, vec_size(dist))[nonmono], "mass")
    }
  }
  out
}

# Probabilities of a transformation `g` (`tf`) of distributions `dist` on the
# integers, found by enumerating their support:
# P(g(Y) in A) = sum over y of P(Y = y) 1{g(y) in A}. `what` is "mass" for
# P(g(Y) = a), "lower" for P(g(Y) <= a) and "upper" for P(g(Y) > a), with
# `a` paired with `dist`. As in `transformed_preimage()`, g(y) within rounding
# error of `a` is equal to it.
#
# A finite support is enumerated exactly. An infinite support is enumerated
# from the quantile at 1e-12 to the upper tail quantile at 1e-12, which drops a
# mass of less than 2e-12. Supports with more than `max_points` points (and
# distributions that aren't on the integers) give `NA`.
transformed_enumerate <- function(dist, tf, a, what, max_points = 1e6) {
  lattice <- is_lattice(dist)
  vapply(seq_len(vec_size(dist)), function(i) {
    if (!lattice[i] || is.na(a[i])) return(NA_real_)
    d <- dist[i]
    lim <- quantile(d, c(0, 1))[[1L]]
    if (!all(is.finite(lim))) {
      lim <- c(quantile(d, 1e-12)[[1L]], quantile(d, 1e-12, tail = "upper")[[1L]])
    }
    if (!all(is.finite(lim)) || lim[2L] - lim[1L] + 1 > max_points) return(NA_real_)
    y <- seq(lim[1L], lim[2L])
    mass <- density(d, y)[[1L]]
    g <- suppressWarnings(tf(y))
    keep <- mass > 0
    if (anyNA(g[keep])) return(NA_real_)
    mass <- mass[keep]
    g <- g[keep]
    eq <- g == a[i] | abs(g - a[i]) <= 1e-12 * pmax(abs(g), abs(a[i]))
    eq[is.na(eq)] <- FALSE
    switch(what,
      mass = sum(mass[eq]),
      lower = sum(mass[eq | g < a[i]]),
      upper = sum(mass[!eq & g > a[i]])
    )
  }, numeric(1L))
}

#' @export
point_mass.dist_transformed <- function(x, at, ...){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    transformed_mass(dist, tf, inv, transformed_arg(at, idx, n), ...)
  })
}

# The density of a continuous base distribution is transformed with the
# Jacobian of the inverse. A discrete base distribution has a probability mass
# rather than a density, which is the mass at the preimage of `at` (and 0 when
# `at` isn't in the image of the support), without a Jacobian.
#' @export
density.dist_transformed <- function(x, at, ...){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    at <- transformed_arg(at, idx, n)
    # The support of the base distribution can be slow to compute (such as
    # for `dist_wrap()`), so it is computed once
    if (any(slot_dims(dist) > 1L)) {
      # The density of a multivariate distribution is transformed with the
      # determinant of the Jacobian of the inverse, for each point (row)
      inv_f <- function(v) suppressWarnings(inv(v))
      jacobian <- vapply(seq_len(vec_size(at)), function(i) {
        abs(det(as.matrix(numDeriv::jacobian(inv_f, vec_slice(at, i)))))
      }, numeric(1L))
      return(dist_paired(density, dist, at = inv_f(at), ...) * jacobian)
    }
    base_sup <- support(dist)
    discrete <- support_is_lattice(base_sup)
    # Usually every distribution in the group is discrete or none is, and
    # they are then computed without subsetting
    sub <- function(v, i) if (all(i)) v else v[i]
    d <- numeric(length(at))
    if (any(discrete)) {
      d[discrete] <- transformed_mass(sub(dist, discrete), tf, inv, sub(at, discrete), ...)
    }
    if (!all(discrete)) {
      cont <- !discrete
      at_c <- sub(at, cont)
      inv_f <- function(v) suppressWarnings(inv(v))
      jacobian <- vapply(at_c, numDeriv::jacobian, numeric(1L), func = inv_f)
      d[cont] <- dist_paired(density, sub(dist, cont), at = inv_f(at_c), ...) * abs(jacobian)
    }
    sup <- transformed_support(dist, tf, inv, base_sup)
    lim <- vec_c(!!!field(sup, "lim"))
    lo <- lim[c(TRUE, FALSE)]
    hi <- lim[c(FALSE, TRUE)]
    closed <- vec_c(!!!field(sup, "closed"))
    below <- ifelse(closed[c(TRUE, FALSE)], at < lo, at <= lo)
    above <- ifelse(closed[c(FALSE, TRUE)], at > hi, at >= hi)
    valid <- !is.na(lo) & !is.na(hi)
    d[which(valid & (below | above))] <- 0
    d
  })
}

# Call the inner generic `.f` (`cdf` or `quantile`) with the argument `a`
# (paired with the distributions), accounting for the direction of the
# transformation. A decreasing transformation swaps the tails, and a
# non-monotonic transformation gives `NA`.
#
# Swapping the tails is only exact for continuous distributions, so the
# results of a decreasing transformation are corrected by
# `decreasing(dist, a, out, base_tail)`, where `out` is the result of `.f` in
# the swapped tail `base_tail` (see `transformed_cdf_mass()` and
# `transformed_quantile_atom()`).
#
# Non-monotonic transformations are computed by `nonmonotonic(i)` for the
# positions `i` of their distributions (returning `NA` where they can't be),
# and are otherwise `NA`, with a warning.
transformed_inner <- function(.f, dist, tf, a, name, ..., tail = "lower", decreasing = NULL, nonmonotonic = NULL) {
  dir <- transformed_dir(tf, dist)
  swap <- c("lower" = "upper", "upper" = "lower")[[tail]]
  out <- rep(NA_real_, vec_size(dist))
  i <- which(dir == 0L)
  if (length(i) && !is.null(nonmonotonic)) out[i] <- nonmonotonic(i)
  if (anyNA(out[i])) {
    warning(sprintf(
      "Cannot compute %s of a non-monotonic transformation over the distribution's region of mass, returning `NA`.",
      name
    ))
  }
  for (d in c(1L, -1L)) {
    i <- which(dir == d)
    if (!length(i)) next
    res <- dist_paired(.f, dist[i], vec_slice(a, i), ..., tail = if (d == 1L) tail else swap)
    if (is.matrix(res)) {
      # Multivariate distributions give a row for each distribution, with a
      # column for each variate
      if (!is.matrix(out)) out <- matrix(out, nrow = length(out), ncol = ncol(res))
      out[i, ] <- res
    } else {
      out[i] <- res
      if (d == -1L && !is.null(decreasing)) {
        out[i] <- decreasing(dist[i], a[i], out[i], swap)
      }
    }
  }
  out
}

# For a decreasing transformation `g`, the swapped tail gives P(g(X) <= q) as
# P(X > g^-1(q)), but it is P(X >= g^-1(q)). They differ by the mass of the
# base distribution at `a = g^-1(q)`, which is added to the lower tail (when
# the base tail is "upper") and subtracted from the upper tail.
transformed_cdf_mass <- function(dist, a, p, base_tail) {
  m <- dist_paired(point_mass, dist, at = a)
  pmin(pmax(if (base_tail == "upper") p + m else p - m, 0), 1)
}

# For a decreasing transformation `g`, the quantile at `p` is g(k) for the
# largest `k` with P(X >= k) >= p, while the base quantile in the swapped tail
# is the smallest `k` with P(X > k) <= p. They differ when P(X > k) is `p`
# (up to rounding error): `p` is then the cdf at an atom, and the quantile is
# at the next atom, k + 1 for distributions on the integers. The upper tail is
# the same, with P(X <= k) in place of P(X > k).
transformed_quantile_atom <- function(dist, p, k, base_tail) {
  lattice <- is_lattice(dist)
  if (!any(lattice)) return(k)
  s <- dist_paired(cdf, dist, q = k, tail = base_tail)
  next_atom <- which(lattice & is.finite(k) & abs(s - p) <= 1e-12 * p)
  k[next_atom] <- k[next_atom] + 1
  k
}

#' @export
cdf.dist_transformed <- function(x, q, ..., tail = "lower"){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    q <- transformed_arg(q, idx, n)
    q <- vec_recycle(q, vec_size(dist))
    p <- transformed_inner(
      cdf, dist, tf, transformed_preimage(tf, inv, q), "the cdf", ...,
      tail = tail, decreasing = transformed_cdf_mass,
      nonmonotonic = function(i) transformed_enumerate(dist[i], tf, q[i], tail)
    )

    # The support of a multivariate distribution has a limit for each variate
    if (any(slot_dims(dist) > 1L)) return(p)

    # TODO: Rework for support of closed limits and prevent computation
    sup <- transformed_support(dist, tf, inv)
    lim <- vec_c(!!!field(sup, "lim"))
    lo <- lim[c(TRUE, FALSE)]
    hi <- lim[c(FALSE, TRUE)]
    closed <- vec_c(!!!field(sup, "closed"))
    valid <- !is.na(lo) & !is.na(hi)
    p[which(valid & q <= lo & !closed[c(TRUE, FALSE)])] <- if (tail == "lower") 0 else 1
    p[which(valid & q >= hi & !closed[c(FALSE, TRUE)])] <- if (tail == "lower") 1 else 0
    p
  })
}

#' @export
quantile.dist_transformed <- function(x, p, ..., tail = "lower"){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    p <- transformed_arg(p, idx, n)
    # Quantiles of the base distribution (`NA` for non-monotonic transformations)
    tf(transformed_inner(
      quantile, dist, tf, p, "quantiles", ..., tail = tail,
      decreasing = transformed_quantile_atom
    ))
  })
}

#' @export
generate.dist_transformed <- function(x, times, ...){
  n <- vec_size(x)
  times <- vec_recycle(times, n)
  res <- transformed_by_group(x, function(dist, tf, inv, idx) {
    r <- generate(dist, times = list(times[idx]), ...)
    # Transform all draws at once, keeping those of each distribution together
    vec_chop(tf(vec_c(!!!r)), sizes = times[idx])
  })
  res
}

#' @export
mean.dist_transformed <- function(x, ...){
  out <- expect_score_grid(x)$mean
  for (i in which(is.na(out))) {
    base <- transformed_base(x, i)
    out[i] <- expect_base(base$dist, base$transform)
  }
  out
}

#' @export
covariance.dist_transformed <- function(x, ...){
  out <- expect_score_grid(x, variance = TRUE)$variance
  for (i in which(is.na(out))) {
    base <- transformed_base(x, i)
    g <- base$transform
    mu <- expect_base(base$dist, g)
    if (is.finite(mu)) {
      out[i] <- expect_base(base$dist, function(v) (g(v) - mu)^2)
    }
    if (inherits(rec <- dist_elem(base$dist, 1L), "dist_sample")) {
      # The sample variance, as in `variance.dist_sample()`
      m <- length(rec[["x"]])
      out[i] <- out[i] * m / (m - 1)
    }
  }
  out
}

#' @export
variance.dist_transformed <- function(x, ...){
  covariance.dist_transformed(x, ...)
}

# Trapezoidal rules for E[f(Z)], Z ~ N(0, 1), with step sizes 1/6 and 1/7. The
# error of the trapezoidal rule for a smooth integrand with Gaussian decay
# falls exponentially in 1/step, so these are exact to rounding error unless
# the integrand has kinks, jumps, singularities or heavy tails. In those cases
# the two rules disagree. They share no nodes, and aren't both symmetric about 0
# (or else they would agree on a jump at the median, such as `x > 0`).
#
# `p` is the probability of each node in the tail it is in (`upper` or not), so
# that the nodes in the upper tail are as accurate as those in the lower tail.
score_grid <- local({
  z_max <- 20
  z <- Map(function(m, offset) (seq_len(2 * z_max * m) - offset) / m - z_max, c(6, 7), c(0.5, 0.2))
  rule <- rep(1:2, lengths(z))
  z <- unlist(z)
  o <- order(z > 0)
  z <- z[o]
  rule <- rule[o]
  list(
    p = stats::pnorm(-abs(z)),
    upper = z > 0,
    end = abs(z) > z_max - 1,
    w1 = ifelse(rule == 1L, stats::dnorm(z) / 6, 0),
    w2 = ifelse(rule == 2L, stats::dnorm(z) / 7, 0)
  )
})

# Expectations of many transformed distributions at once, for the common case
# of a smooth transformation of a continuous distribution (such as forecasts
# from a model of a transformed response). With normal scores,
#   E[g(X)] = int g(Q(pnorm(z))) dnorm(z) dz,
# where Q is the quantile function of X. A fixed grid of `z` is used, so that
# all of the quantiles are computed together, and `g` is called once for all of
# the distributions which share it.
#
# Gives the `mean` (and `variance`) of each distribution, or `NA` where it isn't
# known to be accurate: where the two rules in `score_grid` disagree, the
# integrand isn't negligible at the ends of the grid, or g(X) is infinite or
# undefined. These are left to `expect_base()`, which is adaptive and
# identifies divergent and undefined expectations, but is much slower.
expect_score_grid <- function(x, variance = FALSE, tol = 1e-10, chunk = 1000L) {
  n <- vec_size(x)
  out <- list(mean = rep(NA_real_, n), variance = if (variance) rep(NA_real_, n))
  dist <- x[["dist"]]
  if (any(slot_dims(dist) > 1L)) {
    abort("The moments of transformed multivariate distributions are not supported.")
  }
  # Distributions on the integers are summed over their support, samples and
  # mixtures have direct expressions, and the quantiles of a nested
  # transformation require it to be monotonic.
  use <- which(
    !is_lattice(dist) &
      !(stats::family(dist) %in% c("sample", "mixture", "transformed", NA))
  )
  if (!length(use)) return(out)

  tf <- x[["transform"]]
  group <- fn_group_id(tf)
  grid <- score_grid
  m <- length(grid$p)
  for (i in split(use, (seq_along(use) - 1L) %/% chunk)) {
    q <- tryCatch(suppressWarnings(rbind(
      matrix(unlist(quantile(dist[i], grid$p[!grid$upper])), ncol = length(i)),
      matrix(unlist(quantile(dist[i], grid$p[grid$upper], tail = "upper")), ncol = length(i))
    )), error = function(e) NULL)
    if (is.null(q)) next
    y <- matrix(NA_real_, m, length(i))
    for (j in split(seq_along(i), group[i])) {
      v <- tryCatch(suppressWarnings(tf[[i[j[1L]]]](as.vector(q[, j]))), error = function(e) NULL)
      if (length(v) == m * length(j)) y[, j] <- as.double(v)
    }

    # As in `expect_quantile()`, g(X) can be undefined with a probability of
    # less than 1e-12
    undefined <- is.na(y)
    ok <- colSums(undefined & grid$p >= 1e-12) == 0 & colSums(is.infinite(y)) == 0
    expect <- function(v) {
      v[undefined] <- 0
      e <- colSums(v * grid$w2)
      size <- colSums(abs(v) * grid$w2)
      ends <- colSums(abs(v[grid$end, , drop = FALSE]) * (grid$w1 + grid$w2)[grid$end])
      e[!(ok & abs(e - colSums(v * grid$w1)) <= tol * size & ends <= 1e-3 * tol * size)] <- NA_real_
      e
    }
    mu <- expect(y)
    out$mean[i] <- mu
    if (variance) out$variance[i] <- expect((y - rep(mu, each = m))^2)
  }
  out
}

# The base distribution X and transformation g of the `i`th transformed
# distribution g(X), for computing E[g(X)]. No inverse of g is needed, so this
# is also valid for non-monotonic transformations.
transformed_base <- function(x, i) {
  dist <- x[["dist"]][i]
  g <- x[["transform"]][[i]]
  # Collapse directly nested transformations onto the innermost base
  # distribution, whose quantiles are always well-defined.
  rec <- dist_elem(dist, 1L)
  while(inherits(rec, "dist_transformed")) {
    g <- local({outer <- g; inner <- rec[["transform"]][[1L]]; function(v) outer(inner(v))})
    dist <- rec[["dist"]]
    rec <- dist_elem(dist, 1L)
  }
  list(dist = dist, transform = g)
}

# Expectation E[g(X)] of a univariate base distribution X. This is exact for the
# draws of a sample, and is the weighted sum of the components' expectations for
# a mixture (whose quantiles are slow and approximate). All other distributions
# are integrated or summed by `expect_dist()`.
expect_base <- function(dist, g) {
  rec <- dist_elem(dist, 1L)
  if (inherits(rec, "dist_sample")) {
    return(mean(g(as.vector(rec[["x"]]))))
  }
  if (inherits(rec, "dist_mixture")) {
    parts <- mixture_parts(rec)
    w <- parts$w_list[[1L]]
    comps <- parts$comps[[1L]][w > 0]
    out <- sum(w[w > 0] * mean(dist_transformed(comps, g, identity)))
    # Components which diverge in opposite directions are undefined
    return(if (is.nan(out)) NA_real_ else out)
  }
  expect_dist(dist, g)
}

# The quantiles of a single distribution (a `distribution` vector of size 1)
dist_quantiles <- function(dist, p, tail = "lower") {
  q <- quantile(dist, p, tail = tail)
  as.numeric(if(is.list(q)) q[[1L]] else q)
}
dist_probabilities <- function(.f, dist, at) {
  out <- .f(dist, at)
  as.numeric(if(is.list(out)) out[[1L]] else out)
}

# Expectation E[g(X)] of a univariate base distribution X.
#
# Discrete distributions on the integers are summed exactly over their support,
# extending into infinite tails until the terms are negligible. All other
# distributions (continuous, or mixed such as inflated distributions) use
# quantile integration, E[g(X)] = int_0^1 g(Q(p)) dp, which needs neither a
# density nor an inverse of g and is not affected by the location or scale
# of X.
#
# Following Lebesgue integration (and the package's closed-form moments, such
# as the Cauchy mean and Student t variance), the result is:
# * `Inf`/`-Inf` when E[g(X)] diverges in one direction (only one of E[g+] and
#   E[g-] is infinite),
# * `NA` when it is undefined (both E[g+] and E[g-] are infinite, or g(X) is
#   undefined with positive probability),
# * `NA` with a warning when the expectation could not be computed accurately,
#   including when it cannot be determined whether it diverges.
expect_dist <- function(dist, g) {
  # Lattice distributions have integer quantiles throughout.
  p <- c(1e-10, stats::ppoints(99), 1 - 1e-10)
  q <- suppressWarnings(dist_quantiles(dist, p))
  if(anyNA(q)) return(NA_real_)
  if(all(is.finite(q)) && all(q == round(q))) {
    expect_lattice(dist, g, q[1], q[length(q)])
  } else {
    expect_quantile(dist, g)
  }
}

expect_fail <- function() {
  warning("Could not accurately compute the expectation of the transformed distribution, returning `NA`.", call. = FALSE)
  NA_real_
}

# Classify the tail of an expectation from the integrals of |g(X)| over
# successive blocks moving geometrically into the tail (decades of tail
# probability, or doubling runs of integers).
#   1L = divergent: the block integrals are infinite, or are not decaying and
#        not decelerating (|g(X)| has a tail at least as heavy as 1/x).
#   0L = convergent: the block integrals are decaying.
#   NA = undetermined: the block integrals are growing but decelerating.
tail_status <- function(I) {
  n <- length(I)
  if(any(is.infinite(I))) return(1L)
  if(I[n] == 0) return(0L)
  d <- diff(log(I[n - 2:0]))
  if(anyNA(d)) return(0L)
  if(all(d >= -0.05) && d[2] >= d[1] - 0.05) return(1L)
  if(d[2] < -0.05) return(0L)
  NA_integer_
}

expect_quantile <- function(dist, g, p_tail = 1e-8) {
  h <- function(p) {
    v <- suppressWarnings(g(dist_quantiles(dist, p)))
    if(anyNA(v)) stop("undefined", call. = FALSE)
    v
  }

  # First integrate over all but the extreme tails, which is only trusted when
  # g(X) is negligible in them. This uses normal scores z, as in
  # `expect_score_grid()`, since over p a kink or jump in g beyond the outermost
  # points used by `integrate()` (such as `pmax(x, 3)` for X ~ N(0, 1)) would
  # not be noticed.
  extreme <- tryCatch(h(c(1e-12, 1 - 1e-12)), error = function(e) NULL)
  if(is.null(extreme)) return(NA_real_)
  negative <- FALSE
  h_score <- function(z) {
    upper <- z > 0
    q <- numeric(length(z))
    if(any(upper)) q[upper] <- dist_quantiles(dist, stats::pnorm(-z[upper]), "upper")
    if(!all(upper)) q[!upper] <- dist_quantiles(dist, stats::pnorm(z[!upper]))
    v <- suppressWarnings(g(q))
    if(anyNA(v)) stop("undefined", call. = FALSE)
    if(any(v < 0)) negative <<- TRUE
    v * stats::dnorm(z)
  }
  integrate_scores <- function(f, split) {
    z_max <- -stats::qnorm(1e-12)
    parts <- list(try_integrate(f, -z_max, split), try_integrate(f, split, z_max))
    if(any(lengths(parts) == 0L)) NULL else sum(unlist(parts))
  }
  abs_int <- integrate_scores(function(z) abs(h_score(z)), 0)
  if(identical(abs_int, NA_real_)) return(NA_real_)
  if(isTRUE(is.finite(abs_int) && all(abs(extreme) * 1e-12 <= 1e-9 * abs_int))) {
    # `integrate()` doesn't notice a jump or kink between the end of an interval
    # and its outermost point, so this is repeated with another split. If they
    # differ, at most one of three splits is expected to have this problem.
    out <- c(
      if(negative) integrate_scores(h_score, 0) else abs_int,
      integrate_scores(h_score, 0.61)
    )
    if(!isTRUE(abs(diff(out)) <= 1e-7 * abs_int)) {
      out <- c(out, integrate_scores(h_score, -0.43))
    }
    if(length(out) > 1L && all(is.finite(out))) return(stats::median(out))
  }

  # Otherwise integrate the body of the distribution over decades of
  # probability in (p_tail, 1 - p_tail), and the tails over x using the
  # density. The density only describes a tail if the tail has no point masses
  # (unlike, for example, a mixture with a discrete component), so this is
  # checked first.
  lim <- tryCatch(
    as.numeric(field(support(dist), "lim")[[1]]),
    error = function(e) c(NA_real_, NA_real_)
  )
  lim[is.na(lim)] <- c(-Inf, Inf)[is.na(lim)]
  q <- dist_quantiles(dist, c(p_tail, 10*p_tail, 1 - 10*p_tail, 1 - p_tail))
  edges <- list(tail_edges(q[1], q[2], lim[1]), tail_edges(q[4], q[3], lim[2]))
  for(edge in edges) {
    if(!is.null(edge) && !tail_has_density(dist, edge)) return(expect_fail())
  }

  k <- seq(-log10(p_tail), 1)
  breaks <- c(10^-k, 0.5, 1 - 10^-rev(k))
  mid <- vapply(seq_len(length(breaks) - 1L), function(i) {
    res <- try_integrate(h, breaks[i], breaks[i + 1L])
    if(is.null(res)) return(NaN)
    if(is.infinite(res)) {
      # g(Q(p)) overflows: this part of the expectation diverges.
      # Its sign is taken from g(Q(p)) at interior points of the piece.
      v <- tryCatch(h(seq(breaks[i], breaks[i + 1L], length.out = 13L)[2:12]),
                    error = function(e) NaN)
      res <- sign(sum(v)) * Inf
      if(is.na(res)) res <- NaN
    }
    res
  }, numeric(1L))
  if(anyNA(mid[!is.nan(mid)])) return(NA_real_)
  if(any(is.nan(mid))) return(expect_fail())
  mid_abs <- sum(abs(mid[is.finite(mid)]))

  tails <- vapply(seq_along(edges), function(i) {
    edge <- edges[[i]]
    if(is.null(edge)) return(0)
    out <- expect_tail(dist, g, edge, mid_abs)
    # g(X) is undefined somewhere in this tail, but with a probability of less
    # than 1e-12 (from `extreme`)
    if(is.na(out) && !is.nan(out)) expect_tail_defined(h, i == 2L, p_tail, mid_abs) else out
  }, numeric(1L))
  if(any(is.nan(tails))) return(expect_fail())
  if(anyNA(tails)) return(NA_real_)
  out <- sum(mid, tails)
  # A divergent sum of opposite tails is undefined.
  if(is.nan(out)) NA_real_ else out
}

# Integrate f over (lower, upper), retrying with a looser tolerance (for
# integrands that are only computed approximately, such as numerically inverted
# quantiles). Returns `NA` if f is undefined ("undefined" error), `Inf` if f is
# infinite somewhere (overflows), and `NULL` if the integral did not converge.
try_integrate <- function(f, lower, upper, rel.tol = c(1e-8, 1e-4)) {
  for(tol in rel.tol) {
    res <- tryCatch(
      stats::integrate(f, lower, upper, rel.tol = tol)$value,
      error = function(e) {
        msg <- conditionMessage(e)
        if(msg == "undefined") NA_real_
        else if(msg == "non-finite function value") Inf
      }
    )
    if(!is.null(res)) return(res)
  }
  NULL
}

# Block edges for the tail beyond `x0` towards the support limit `lim`: blocks
# double in width (towards an infinite limit, starting with the width from
# `x1` to `x0`) or halve their distance to the limit (towards a finite limit).
# Returns `NULL` if there is no tail.
tail_edges <- function(x0, x1, lim) {
  dir <- sign(lim - x0)
  if(!is.finite(x0) || is.na(dir) || dir == 0) return(NULL)
  if(is.finite(lim)) {
    function(j) lim - (lim - x0) / 2^j
  } else {
    width <- max(abs(x0 - x1), 1e-8 * max(abs(x0), 1))
    function(j) x0 + dir * width * (2^j - 1)
  }
}

# Whether the density integrates to the probability of the first tail block.
tail_has_density <- function(dist, edge) {
  block <- sort(c(edge(0), edge(1)))
  mass_density <- tryCatch(
    try_integrate(function(x) dist_probabilities(density, dist, x), block[1], block[2]),
    error = function(e) NULL
  )
  mass_cdf <- abs(diff(dist_probabilities(cdf, dist, block)))
  isTRUE(abs(mass_density - mass_cdf) <= 1e-3 * mass_cdf)
}

# Tail of E[g(X)] where g(X) is undefined with a probability of less than
# 1e-12, such as beyond the pole of an inverse Box-Cox transformation with a
# negative parameter. This is the integral up to a tail probability of 1e-12, if
# the expectation is insensitive to where it stops. Otherwise it's undefined
# (`NA`).
expect_tail_defined <- function(h, upper, p_tail, scale) {
  p <- 10^(log10(p_tail):-12)
  blocks <- vapply(seq_len(length(p) - 1L), function(j) {
    # Over log(p), to resolve the smallest probabilities
    out <- try_integrate(function(t) {
      h(if(upper) 1 - exp(t) else exp(t)) * exp(t)
    }, log(p[j + 1L]), log(p[j]), rel.tol = 1e-4)
    if(is.null(out)) NA_real_ else out
  }, numeric(1L))
  last <- blocks[length(blocks)]
  if(isTRUE(is.finite(sum(blocks)) && abs(last) <= 1e-6 * scale)) sum(blocks) else NA_real_
}

# Tail of E[g(X)], integrating g(x) f(x) over the blocks given by `edge` until
# they are negligible relative to `scale`. Returns the tail's value,
# `Inf`/`-Inf` if it diverges, `NA` if g(X) is undefined in the tail, and `NaN`
# if it could not be computed.
expect_tail <- function(dist, g, edge, scale, max_blocks = 64L) {
  f <- function(x) {
    d <- dist_probabilities(density, dist, x)
    if(anyNA(d)) stop("no density", call. = FALSE)
    v <- suppressWarnings(g(x))
    # Zero density points do not contribute, even if g is undefined there.
    v[d == 0] <- 0
    if(anyNA(v)) stop("undefined", call. = FALSE)
    v * d
  }

  A <- S <- numeric()
  negligible <- 0L
  for(j in seq_len(max_blocks)) {
    block <- sort(c(edge(j - 1), edge(j)))
    if(block[1] == block[2]) break
    a <- tryCatch(try_integrate(function(x) abs(f(x)), block[1], block[2]),
                  error = function(e) NULL)
    if(is.null(a)) {
      # Near a finite limit `x` can't be resolved, which only matters if the
      # tail isn't negligible by then
      unresolved <- diff(block) <= 1e-9 * max(abs(block))
      n <- length(A)
      return(if(unresolved && n > 0 && A[n] <= 1e-8 * (scale + sum(A))) sum(S) else NaN)
    }
    if(is.na(a)) return(NA_real_)
    if(is.infinite(a)) {
      # g(x) f(x) overflows: the tail diverges, unless it was decaying (g(x) can
      # overflow where f(x) is small enough for their product to be finite).
      status <- if(length(A) < 3) 1L else tail_status(A)
      if(!identical(status, 1L)) return(NaN)
      s <- tryCatch(sign(f(mean(block))), error = function(e) NaN)
      # f(x) can underflow to 0 in the rest of the block
      if(isTRUE(s == 0) && length(S)) s <- sign(S[length(S)])
      return(if(isTRUE(s != 0)) s * Inf else NaN)
    }
    s <- tryCatch(try_integrate(f, block[1], block[2]), error = function(e) NULL)
    if(!isTRUE(is.finite(s))) return(NaN)
    A <- c(A, a)
    S <- c(S, s)
    negligible <- if(a <= 1e-14 * (scale + sum(A))) negligible + 1L else 0L
    if(negligible >= 2L) return(sum(S))
  }

  n <- length(A)
  if(n < 3) return(sum(S))
  status <- tail_status(A)
  if(is.na(status)) return(NaN)
  if(status == 1L) {
    return(if(S[n] != 0) sign(S[n]) * Inf else NaN)
  }
  # Decaying but not yet negligible: extrapolate the remaining blocks
  # geometrically.
  r <- A[n] / A[n - 1]
  sum(S) + S[n] * r / (1 - r)
}

expect_lattice <- function(dist, g, lo, hi, max_n = 1e6) {
  # Probability mass at integers, using the density when it agrees with the
  # cdf (more accurate in the upper tail), otherwise cdf differences.
  x <- seq(lo, hi)
  if(length(x) > max_n) return(expect_quantile(dist, g))
  pmf_cdf <- function(x) dist_probabilities(cdf, dist, x) - dist_probabilities(cdf, dist, x - 1)
  pmf <- function(x) dist_probabilities(density, dist, x)
  if(!isTRUE(all.equal(pmf(x), pmf_cdf(x), tolerance = 1e-6))) pmf <- pmf_cdf
  term <- function(x) {
    w <- pmf(x)
    v <- suppressWarnings(g(x))
    # Zero probability points do not contribute, even if g is undefined there.
    v[w == 0] <- 0
    v * w
  }

  terms <- term(x)
  if(anyNA(terms)) return(NA_real_)
  total <- sum(terms)

  # Extend into infinite tails in doubling runs of integers until additional
  # terms are negligible. If they are still not negligible after `max_n`
  # integers, the growth of the runs' sums decides between divergence and
  # failure to converge.
  lim <- tryCatch(
    as.numeric(field(support(dist), "lim")[[1]]),
    error = function(e) c(NA_real_, NA_real_)
  )
  tail_sum <- function(from, dir) {
    s <- 0
    n <- 100
    runs <- numeric()
    repeat {
      x <- from + dir * seq_len(n)
      t <- term(x)
      if(anyNA(t)) return(NA_real_)
      s <- s + sum(t)
      runs <- c(runs, sum(abs(t)))
      if(!is.finite(s)) return(s)
      if(all(abs(t[n - 0:9]) <= 1e-12 * max(abs(total + s), .Machine$double.xmin))) return(s)
      if(n >= max_n) {
        if(identical(tail_status(runs), 1L)) return(sign(sum(t)) * Inf)
        return(NaN)
      }
      from <- from + dir * n
      n <- n * 2
    }
  }
  tails <- c(
    if(is.na(lim[2]) || lim[2] > hi) tail_sum(hi, 1),
    if(is.na(lim[1]) || lim[1] < lo) tail_sum(lo, -1)
  )
  if(anyNA(tails[!is.nan(tails)])) return(NA_real_)
  if(any(is.nan(tails))) return(expect_fail())
  total <- total + sum(tails)
  if(is.nan(total)) NA_real_ else total
}

#' @method Math dist_transformed
#' @export
Math.dist_transformed <- function(x, ...) {
  tf <- x[["transform"]]
  inv <- x[["inverse"]]
  generic <- .Generic
  dots <- dots_list(...)
  inverse_fun <- get_unary_inverse(.Generic)

  # Compose the transformation with each distinct transformation (and inverse)
  key_tf <- fn_group_id(tf)
  key_inv <- fn_group_id(inv)
  trans <- fns_by_group(function(i) {
    new_function(exprs(x = ), body = expr((!!sym(generic))((!!tf[[i]])(x), !!!dots)))
  }, key_tf, key_inv)
  inverse <- fns_by_group(function(i) {
    new_function(exprs(x = ), body = expr((!!inv[[i]])((!!inverse_fun)(x, !!!dots))))
  }, key_tf, key_inv)

  dist_record(dist_transformed(x[["dist"]], trans, inverse))
}

# Direction of a transformation `f`, judged by probing it at quantiles of the
# base distribution `dist`:
#    1L = increasing, -1L = decreasing, 0L = non-monotonic over the probed region.
# Probing base quantiles judges monotonicity over the region of *mass*. The
# default `p` covers the interior of the distribution; pass more extreme
# probabilities to probe further toward the support limits (used by `support()`).
monotonic_dir <- function(f, dist, p = seq(0, 1, length.out = 23L)[2:22]) {
  # Shortcut for identity function (used widely in ggdist)
  if(!is.primitive(f) && identical(body(f), as.name(names(formals(f))))) {
    return(1L)
  }
  monotonic_dir_q(f, quantile(dist, p))
}

# The direction of `f` over the (ordered) base quantiles `q`
monotonic_dir_q <- function(f, q) {
  d <- diff(suppressWarnings(f(q)))
  d <- d[is.finite(d) & d != 0]
  if (!length(d)) return(1L)
  if (all(d > 0)) return(1L)
  if (all(d < 0)) return(-1L)
  0L
}
