# Adaptive integration of E[g(X)] for many distributions together.
#
# This is used by `transformed_moments()` where the fixed rules of
# `expect_score_grid()` aren't accurate: when g(X) has kinks or jumps, or a heavy
# or infinite tail. It follows `expect_quantile()`, which does the same for one
# distribution and is left with anything unclear here (`NaN`). That is much
# slower, since each call of `quantile()` or `density()` has an overhead which is
# larger than the cost of computing it for many points.

# Gauss-Kronrod nodes and weights (10 and 21 points), as used by `stats::integrate()`
gk21 <- local({
  x <- c(
    0.99565716302580808, 0.97390652851717172, 0.93015749135570822,
    0.86506336668898451, 0.78081772658641689, 0.67940956829902440,
    0.56275713466860468, 0.43339539412924719, 0.29439286270146019,
    0.14887433898163121, 0
  )
  k <- c(
    0.01169463886737187, 0.03255816230796472, 0.05475589657435199,
    0.07503967481091995, 0.09312545458369760, 0.10938715880229764,
    0.12349197626206585, 0.13470921731147332, 0.14277593857706008,
    0.14773910490133849, 0.14944555400291690
  )
  g <- c(
    0, 0.06667134430868813, 0,
    0.14945134915058059, 0, 0.21908636251598204,
    0, 0.26926671930999635, 0,
    0.29552422471475287, 0
  )
  x <- c(-x, rev(x[-11]))
  # The weights which extrapolate the values at the nodes to 1, by the polynomial
  # through them. In reverse, these extrapolate to -1.
  end <- vapply(seq_along(x), function(i) prod((1 - x[-i]) / (x[i] - x[-i])), numeric(1L))
  list(x = x, k = c(k, rev(k[-11])), g = c(g, rev(g[-11])), end = end)
})

# Integrate `f(x, id)` over many intervals together, halving those which aren't
# accurate yet. Gives the integrals (`value`) of f and (`abs`) of |f| over the
# intervals of each `id` in 1:n. These are `NaN` if f isn't finite, or if more
# than `max_panels` are needed (such as when f oscillates quickly).
#
# The error of the rule doesn't show a jump between the end of an interval and its
# outermost node. This is found from the value at the end, which then differs from
# that extrapolated from the nodes.
integrate_panels <- function(f, lower, upper, id, n, tol = 1e-9, max_steps = 40L, max_panels = 3000L) {
  value <- size <- used <- numeric(n)
  bad <- logical(n)
  sum_by_id <- function(x, id) rowsum(c(numeric(n), x), c(seq_len(n), id))[, 1L]
  for (step in seq_len(max_steps)) {
    half <- (upper - lower) / 2
    centre <- (upper + lower) / 2
    est <- est_abs <- err <- numeric(length(id))
    # Limit how many points are held in memory at once
    for (j in split(seq_along(id), (seq_along(id) - 1L) %/% 2e4)) {
      x <- rep(centre[j], each = 23L) + rep(half[j], each = 23L) * c(gk21$x, -1, 1)
      v <- matrix(f(x, rep(id[j], each = 23L)), 23L)
      ends <- v[22:23, , drop = FALSE]
      v <- v[1:21, , drop = FALSE]
      est[j] <- colSums(v * gk21$k) * half[j]
      est_abs[j] <- colSums(abs(v) * gk21$k) * half[j]
      e <- abs(colSums(v * (gk21$k - gk21$g))) * half[j]
      # As in QUADPACK, for the error of the 21 point rule
      dev <- colSums(abs(v - rep(est[j] / (2 * half[j]), each = 21L)) * gk21$k) * half[j]
      e <- ifelse(dev > 0 & e > 0, dev * pmin(1, (200 * e / dev)^1.5), e)
      jump <- pmax(abs(ends[1L, ] - colSums(v * rev(gk21$end))), abs(ends[2L, ] - colSums(v * gk21$end)))
      # f can be infinite at an end, such as at a singularity
      jump[!is.finite(jump)] <- 0
      err[j] <- pmax(e, jump * (1 - gk21$x[21L]) * half[j])
    }
    bad[id[!is.finite(est_abs)]] <- TRUE
    used <- used + tabulate(id, n)
    bad[used > max_panels] <- TRUE
    done <- err <= tol * (size + sum_by_id(est_abs, id))[id] / 50 | bad[id]
    value <- value + sum_by_id(est[done], id[done])
    size <- size + sum_by_id(est_abs[done], id[done])
    if (all(done)) break
    lower <- c(lower[!done], centre[!done])
    upper <- c(centre[!done], upper[!done])
    id <- rep(id[!done], 2L)
  }
  if (!all(done)) bad[id] <- TRUE
  value[bad] <- size[bad] <- NaN
  list(value = value, abs = size)
}

# E[g(X)] for each distribution in `dist`, where `g(x, i)` gives the values at
# points `x` of the `i`th distributions. This is `Inf`/`-Inf` or `NA` when it
# diverges, as for `expect_quantile()`, and `NaN` if it isn't found.
#
# When g(X) is negligible in the extreme tails, this integrates over normal scores
# up to a tail probability of 1e-12. Otherwise that only covers the body up to
# `p_tail`, and the rest is integrated over x by `expect_tails()`. The tails are
# found first, since the body only needs to be finite if they diverge.
expect_panels <- function(dist, g, p_tail = 1e-8) {
  n <- vec_size(dist)
  out <- rep(NaN, n)
  h <- function(z, i) {
    q <- numeric(length(z))
    for (j in split(seq_along(z), z > 0)) {
      q[j] <- paired_quantile(dist[i[j]], stats::pnorm(-abs(z[j])), z[j[1L]] > 0)
    }
    suppressWarnings(g(q, i)) * stats::dnorm(z)
  }
  panels <- function(i, z_max, split, tol) {
    breaks <- c(seq(-z_max, split, length.out = 8L), seq(split, z_max, length.out = 8L)[-1L])
    integrate_panels(
      function(z, id) h(z, i[id]),
      rep(breaks[-15L], length(i)), rep(breaks[-1L], length(i)),
      rep(seq_along(i), each = 14L), length(i), tol
    )
  }
  # Twice with different panels, in case a jump or a kink isn't noticed
  body <- function(i, z_max) {
    a <- panels(i, z_max, 0, 1e-9)
    b <- panels(i, z_max, 0.61, 1e-9)
    differ <- !(abs(a$value - b$value) <= 1e-7 * a$abs) %in% TRUE
    a$value[differ] <- a$abs[differ] <- NaN
    a
  }

  # The rough size of E|g(X)|, to see if the tails are needed. This excludes the
  # extreme tails, as a diverging tail would otherwise seem negligible next to it.
  z_max <- -stats::qnorm(1e-12)
  z_tail <- -stats::qnorm(p_tail)
  z <- seq(-z_max, z_max, length.out = 57L)
  rough <- abs(matrix(h(rep(z, n), rep(seq_len(n), each = 57L)), 57L))
  size <- colSums(rough[abs(z) <= z_tail, , drop = FALSE]) * (z[2L] - z[1L])
  end <- pmax(rough[1L, ], rough[57L, ]) / stats::dnorm(z_max) * 1e-12
  heavy <- (end > 1e-9 * size) %in% TRUE

  i <- which(!heavy)
  if (length(i)) {
    full <- body(i, z_max)
    ok <- (end[i] <= 1e-9 * full$abs) %in% TRUE
    out[i[ok]] <- full$value[ok]
  }

  i <- which(heavy)
  if (!length(i)) return(out)
  tails <- expect_tails(dist[i], function(x, id) g(x, i[id]), size[i], p_tail)
  total <- tails[, 1L] + tails[, 2L]
  known <- rowSums(is.nan(tails)) == 0
  diverges <- known & rowSums(is.infinite(tails)) > 0
  mid <- rep(NaN, length(i))
  if (any(diverges)) mid[diverges] <- panels(i[diverges], z_tail, 0, 1e-2)$value
  finite <- known & !diverges
  if (any(finite)) mid[finite] <- body(i[finite], z_tail)$value
  # A divergent sum of opposite tails is undefined
  total[diverges & is.nan(total)] <- NA_real_
  # (`NaN + NA` can be either)
  out[i] <- ifelse(is.nan(mid), NaN, ifelse(is.na(total) & !is.nan(total), NA_real_, mid + total))
  out
}

# The quantiles of each distribution at one tail probability each
paired_quantile <- function(dist, p, upper) {
  as.double(dist_paired(quantile, dist, p = p, tail = if (upper) "upper" else "lower", .ptype = double()))
}

# The lower and upper tails (as columns) of E[g(X)] beyond `p_tail`, integrating
# g(x) f(x) over the same blocks as `expect_tail()`. Many blocks are evaluated in
# one call with a fixed rule, rather than one at a time until they are negligible,
# as that costs less than the overhead of more calls. Gives `NaN` where that isn't
# accurate. `scale` is the size of the rest of E|g(X)|.
expect_tails <- function(dist, g, scale, p_tail, n_blocks = c(16L, 64L)) {
  n <- vec_size(dist)
  # There is a row for each of the lower tails and then each of the upper tails
  row <- rep(seq_len(n), 2L)
  upper <- rep(c(FALSE, TRUE), each = n)
  lim <- vapply(field(support(dist), "lim"), function(l) {
    l <- if (length(l) == 2L) as.double(l) else c(NA_real_, NA_real_)
    ifelse(is.na(l), c(-Inf, Inf), l)
  }, numeric(2L))
  lim <- c(lim[1L, ], lim[2L, ])
  x0 <- c(paired_quantile(dist, rep(p_tail, n), FALSE), paired_quantile(dist, rep(p_tail, n), TRUE))
  x1 <- c(paired_quantile(dist, rep(10 * p_tail, n), FALSE), paired_quantile(dist, rep(10 * p_tail, n), TRUE))
  # As in `tail_edges()`
  width <- ifelse(upper, 1, -1) * pmax(abs(x0 - x1), 1e-8 * pmax(abs(x0), 1))
  edge <- function(j, t) {
    ifelse(is.finite(lim[t]), lim[t] - (lim[t] - x0[t]) / 2^j, x0[t] + width[t] * (2^j - 1))
  }

  out <- rep(NaN, 2L * n)
  out[x0 == lim] <- 0
  todo <- which(is.finite(x0) & x0 != lim)
  A <- S <- E <- matrix(NA_real_, 2L * n, max(n_blocks))
  from <- 0L
  for (to in n_blocks) {
    if (!length(todo)) break
    t <- rep(todo, to - from)
    j <- rep(seq(from + 1L, to), each = length(todo))
    half <- abs(edge(j, t) - edge(j - 1, t)) / 2
    x <- rep((edge(j, t) + edge(j - 1, t)) / 2, each = 21L) + rep(half, each = 21L) * gk21$x
    i <- rep(row[t], each = 21L)
    d <- as.double(dist_paired(density, dist[i], at = x, .ptype = double()))
    v <- suppressWarnings(g(x, i))
    # Points without density do not contribute, even if g is undefined there
    v[which(d == 0)] <- 0
    v <- matrix(v * d, 21L)
    S[cbind(t, j)] <- colSums(v * gk21$k) * half
    A[cbind(t, j)] <- colSums(abs(v) * gk21$k) * half
    E[cbind(t, j)] <- abs(colSums(v * (gk21$k - gk21$g))) * half

    if (from == 0L) {
      # The density only describes a tail without point masses
      first <- seq_along(todo)
      mass_density <- colSums(matrix(d, 21L)[, first, drop = FALSE] * gk21$k) * half[first]
      mass_cdf <- numeric(length(todo))
      for (k in split(first, upper[todo])) {
        mass_cdf[k] <- p_tail - as.double(dist_paired(
          cdf, dist[row[todo[k]]], q = edge(1, todo[k]),
          tail = if (upper[todo[k[1L]]]) "upper" else "lower", .ptype = double()
        ))
      }
      todo <- todo[(abs(mass_density - mass_cdf) <= 1e-3 * mass_cdf) %in% TRUE]
    }
    b <- seq_len(to)
    found <- lapply(todo, function(t) {
      settle_tail(A[t, b], S[t, b], E[t, b], scale[row[t]], last = to == max(n_blocks))
    })
    settled <- lengths(found) > 0
    out[todo[settled]] <- unlist(found[settled])
    todo <- todo[!settled]
    from <- to
  }
  matrix(out, ncol = 2L)
}

# The total of a tail from the integrals `S` of its blocks, `A` of their absolute
# values and their errors `E`. This is `NULL` if more blocks are needed (unless
# these are the `last`), and `NaN` if it isn't known.
settle_tail <- function(A, S, E, scale, last) {
  n <- length(A)
  overflow <- which(!is.finite(A))
  if (length(overflow)) {
    n <- overflow[1L] - 1L
    # Undefined, rather than infinite
    if (n < 1L || is.na(A[n + 1L])) return(NaN)
    k <- seq_len(n)
    return(tail_total(A[k], S[k], overflow = sign(S[n])))
  }
  # Blocks are only negligible if all of those after them are too, since they can
  # decay before growing. For example exp(x) f(x) of a Student-t distribution with
  # a small scale, which has an infinite integral.
  negligible <- rev(cumprod(rev(A <= 1e-14 * (scale + cumsum(A))))) == 1
  ended <- sum(negligible) >= 2L
  if (!ended && !last) return(NULL)
  if (any(E > 1e-7 * (scale + sum(A)))) return(NaN)
  if (ended) sum(S) else tail_total(A, S)
}

# The mean or variance (`stat`) of distributions `dist` transformed by `tf`, or
# `NaN` if not found
panel_moments <- function(dist, tf, stat, chunk = 500L) {
  i <- seq_along(tf)
  if (length(i) > chunk) {
    return(unlist(lapply(split(i, (i - 1L) %/% chunk), function(i) {
      panel_moments(dist[i], tf[i], stat)
    }), use.names = FALSE))
  }
  g <- paired_fns(tf)
  mu <- expect_panels(dist, g)
  if (stat == "mean") return(mu)
  # As in `expect_moment()`, this is undefined when the mean isn't finite
  out <- ifelse(is.nan(mu), NaN, NA_real_)
  ok <- which(is.finite(mu))
  if (length(ok)) {
    out[ok] <- expect_panels(dist[ok], function(x, i) (g(x, ok[i]) - mu[ok[i]])^2)
  }
  out
}

# The signs of the infinite tails of E[g(X)^power], as a matrix with a column for
# each tail (0 if none is found). These are for tails where |g(x)| f(x) grows
# without limit, but so far into the tail that it isn't noticed by integrating.
# For example, exp(x) f(x) of a Student-t distribution with 30 degrees of freedom
# and a scale of 0.02 falls below 1e-70 before it grows.
#
# This only looks at tails where g(x) overflows, as other functions don't grow
# enough to be missed. Just before it does, log|g(x)| + log f(x) is increasing if
# the expectation diverges. It can still be missed if that only grows beyond this,
# such as for thousands of degrees of freedom, or if log f(x) isn't available.
growing_tails <- function(dist, tf, power = 1) {
  n <- length(tf)
  fns <- paired_fns(tf)
  g <- function(x, i) suppressWarnings(fns(x, i))^power
  out <- matrix(0, n, 2L)
  i <- rep(seq_len(n), 2L)
  upper <- rep(c(FALSE, TRUE), each = n)
  x0 <- c(paired_quantile(dist, rep(1e-12, n), FALSE), paired_quantile(dist, rep(1e-12, n), TRUE))
  x1 <- c(paired_quantile(dist, rep(1e-11, n), FALSE), paired_quantile(dist, rep(1e-11, n), TRUE))
  width <- ifelse(upper, 1, -1) * pmax(abs(x0 - x1), 1e-8 * pmax(abs(x0), 1))

  # Bisect the (log2) distance into the tail for where g(x) overflows
  lower <- rep(0, 2L * n)
  over <- rep(900, 2L * n)
  use <- which(is.finite(x0) & is.finite(width))
  use <- use[is.infinite(g(x0[use] + width[use] * 2^900, i[use]))]
  if (!length(use)) return(out)
  for (step in 1:20) {
    mid <- (lower[use] + over[use]) / 2
    v <- g(x0[use] + width[use] * 2^mid, i[use])
    lower[use] <- ifelse(is.finite(v), mid, lower[use])
    over[use] <- ifelse(is.finite(v), over[use], mid)
  }

  k <- seq(0.75, 1, length.out = 8L)
  x <- rep(x0[use], each = 8L) + rep(width[use] * 2^lower[use], each = 8L) * k
  id <- rep(i[use], each = 8L)
  v <- g(x, id)
  log_f <- matrix(as.double(dist_paired(log_density, dist[id], at = x, .ptype = double())), 8L)
  log_h <- matrix(log(abs(v)), 8L) + log_f
  # The density should be falling, or else it is limited by its accuracy
  grows <- colSums(diff(log_h) > 0 & diff(log_f) < 0) == 7 & log_h[8L, ] - log_h[1L, ] > 1
  grows <- which(grows & is.finite(log_h[8L, ]))
  if (!length(grows)) return(out)

  out[cbind(i, upper + 1L)[use[grows], , drop = FALSE]] <- sign(matrix(v, 8L)[8L, grows])
  out
}

# Replace the moments `value` which diverge according to `growing_tails()`
diverging_moments <- function(dist, tf, stat, value) {
  signs <- function(power) {
    # A distribution with an error is left as it is
    out <- isolate_errors(seq_along(tf), function(i) {
      vec_chop(growing_tails(dist[i], tf[i], power))
    }, list(matrix(0, 1L, 2L)))
    do.call(rbind, out)
  }
  s <- signs(1)
  diverges <- rowSums(s != 0) > 0
  if (stat == "mean") {
    # Tails which diverge in opposite directions are undefined
    known <- ifelse(is.infinite(value), sign(value), 0)
    positive <- rowSums(s > 0) > 0 | known > 0
    negative <- rowSums(s < 0) > 0 | known < 0
    value[diverges] <- ifelse(positive & negative, NA_real_, ifelse(positive, Inf, -Inf))[diverges]
    return(value)
  }
  value[rowSums(signs(2) != 0) > 0] <- Inf
  # The variance is undefined when the mean isn't finite
  value[diverges] <- NA_real_
  value
}

# `g(x, i)`, which applies the `i`th functions of `fns` to `x`, calling functions
# which are the same only once.
paired_fns <- function(fns) {
  group <- fn_group_id(fns)
  function(x, i) {
    out <- numeric(length(x))
    for (j in split(seq_along(x), group[i])) out[j] <- as.double(fns[[i[j[1L]]]](x[j]))
    out
  }
}

# `f(i)` for a vector `i`, giving `otherwise` for the elements with an error. The
# vector is halved to find these, so that they don't affect the others.
isolate_errors <- function(i, f, otherwise) {
  tryCatch(f(i), error = function(e) {
    if (length(i) == 1L) return(otherwise)
    first <- seq_along(i) <= length(i) / 2
    c(isolate_errors(i[first], f, otherwise), isolate_errors(i[!first], f, otherwise))
  })
}
