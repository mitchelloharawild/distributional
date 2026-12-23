# Tools for distributions on 0, 1, ..., n whose c.d.f. has no closed form, and is
# found by summing their probability masses.
#
# `mass` is a list with the masses of each unique distribution at 0, 1, ..., n,
# and `group` is the position in `mass` of each distribution. Sharing the masses
# matters when many points are mapped over the same distribution.

# Cumulative probabilities at 0, 1, ..., n for a vector of masses, P(X <= k) or
# P(X > k). Each is summed from its own tail to keep its precision.
mass_cumulative <- function(mass, tail) {
  if (tail == "lower") {
    out <- pmin(cumsum(mass), 1)
    out[length(out)] <- 1 + 0 * out[length(out)]
    out
  } else {
    pmin(c(rev(cumsum(rev(mass[-1L]))), 0 * mass[1L]), 1)
  }
}

mass_cdf <- function(mass, group, q, tail = "lower") {
  # Allow for rounding error in `q`, as in `stats::pbinom()`
  q <- floor(vec_recycle(q, length(group)) + 1e-7)
  out <- rep(NA_real_, length(group))
  positions <- split(seq_along(group), group)
  for (g in seq_along(mass)) {
    i <- positions[[g]]
    if (anyNA(mass[[g]])) next
    p <- c(if (tail == "lower") 0 else 1, mass_cumulative(mass[[g]], tail))
    out[i] <- p[pmin(pmax(q[i], -1), length(mass[[g]]) - 1) + 2]
  }
  out
}

mass_quantile <- function(mass, group, p, tail = "lower") {
  p <- vec_recycle(p, length(group))
  p[p < 0 | p > 1] <- NA_real_
  # Allow for rounding error in `p`, as in `stats::qbinom()`
  fuzz <- 64 * .Machine$double.eps
  out <- rep(NA_integer_, length(group))
  positions <- split(seq_along(group), group)
  for (g in seq_along(mass)) {
    i <- positions[[g]]
    if (anyNA(mass[[g]])) next
    cum <- mass_cumulative(mass[[g]], tail)
    k <- if (tail == "lower") {
      # The number of points with P(X <= k) < p
      findInterval(p[i] * (1 - fuzz), cum, left.open = TRUE)
    } else {
      # The number of points with P(X > k) > p
      length(cum) - findInterval(p[i] * (1 + fuzz), rev(cum))
    }
    range <- range(which(mass[[g]] > 0)) - 1L
    out[i] <- pmin(pmax(k, range[1L]), range[2L])
  }
  out
}
