# Expectations E[g(X)] by summation and integration, for the moments of
# transformed, truncated and other distributions without their own methods.
#
# * `lattice_expect()` sums over the point masses of distributions on the
#   integers.
# * `expect_score_grid()` uses fixed quadrature rules, for many distributions and
#   smooth g(X).
# * `expect_panels()` integrates adaptively, for many distributions with kinks,
#   jumps or heavy tails in g(X) (see `expectation_panels.R`).
# * `expect_quantile()` integrates adaptively, for one distribution and any g(X).
#
# A tail of the sum or integral that isn't negligible is extrapolated, or found
# to diverge, by `tail_total()`.

# Classify the tail of an expectation from the integrals (or sums) of |g(X)| over
# successive blocks moving geometrically into the tail. For a tail like
# |g(x)| f(x) ~ x^-a, the logarithms of these change by a constant (`d`), which
# is negative only if the expectation converges.
#   1L = divergent: the blocks are infinite, or are not decaying and not
#        decelerating (|g(X)| has a tail at least as heavy as 1/x).
#   0L = convergent: the blocks are decaying quickly, or steadily.
#   NA = undetermined: the blocks are growing but decelerating, or are decaying
#        slowly at a rate which is still changing.
tail_status <- function(A, tol = 1e-4) {
  n <- length(A)
  if(any(is.infinite(A))) return(1L)
  if(A[n] == 0) return(0L)
  d <- diff(log(A[n - 2:0]))
  if(anyNA(d)) return(0L)
  steady <- abs(d[2] - d[1]) <= tol
  if(all(d >= -tol) && (steady || d[2] > d[1])) return(1L)
  if(d[2] < -0.05 || (d[2] < -tol && steady)) return(0L)
  NA_integer_
}

# The total of a tail which stopped before its blocks were negligible, from the
# sums `S` of its blocks and the sums `A` of their absolute values. This is
# `Inf`/`-Inf` if it diverges, and `NaN` if that can't be determined. The rest of
# a converging tail is extrapolated geometrically.
#
# `overflow` is the sign of a next block that isn't finite. The tail diverges,
# unless it was decaying: g(x) can overflow where P(X = x) or f(x) is small
# enough for their product to be finite, and then the total isn't known.
tail_total <- function(A, S, overflow = NULL) {
  n <- length(A)
  status <- if(n >= 3) tail_status(A) else if(!is.null(overflow)) 1L else return(sum(S))
  if(!is.null(overflow)) {
    return(if(identical(status, 1L) && overflow %in% c(-1, 1)) overflow * Inf else NaN)
  }
  if(is.na(status)) return(NaN)
  if(status == 1L) return(if(S[n] != 0) sign(S[n]) * Inf else NaN)
  if(A[n] == 0) return(sum(S))
  r <- A[n] / A[n - 1]
  sum(S) + S[n] * r / (1 - r)
}

# E[g(X)] for each of the distributions `x` on the integers, summed over their
# point masses. `g(k, i)` gives the values at points `k` of the `i`th
# distributions, as a vector or a matrix with `cols` columns. The support is
# within `lwr` and `upr`, and `total` is the probability of it (which isn't 1
# for a truncated distribution). Gives a matrix with a row for each distribution:
# * `Inf`/`-Inf` if the expectation diverges in one direction,
# * `NA` if it is undefined, as it diverges in both directions or g is undefined
#   with a probability of more than 1e-12,
# * `NaN` if it can't be computed, as the masses found within `max_points` either
#   side of `start` don't sum to `total`, or it is unknown whether it converges.
#
# There are two tails for each distribution, either side of `start` (which should
# be amongst the likely values). Their points are added in blocks, until a block
# as wide as all those before it adds nothing. This never uses tail quantiles,
# since these may be slow, or never return, for families which find them by
# stepping through their c.d.f. (such as those of `actuar`).
lattice_expect <- function(x, g, lwr, upr, start, total = 1, cols = 1L, max_points = 3e5) {
  n <- vec_size(x)
  # Missing limits are unknown, rather than bounds
  lwr <- ifelse(is.na(lwr), -Inf, ceiling(lwr - 1e-7))
  upr <- ifelse(is.na(upr), Inf, floor(upr + 1e-7))
  # Quantiles found numerically (such as of mixtures) may not be integers
  start <- pmin(pmax(round(start), lwr), upr)
  total <- vec_recycle(total, n)

  active <- which(is.finite(start) & is.finite(total))
  failed <- !(seq_len(n) %in% active)
  overflow <- complete <- logical(n)
  width <- undefined <- numeric(n)
  # The sums of the mass, g and |g| in each block, with a row for each of the
  # upper tails and then each of the lower tails
  blocks <- list()
  is_g <- 1L + seq_len(cols)
  is_abs <- 1L + cols + seq_len(cols)
  both <- function(m) m[seq_len(n), , drop = FALSE] + m[n + seq_len(n), , drop = FALSE]
  sums <- matrix(0, n, 1L + 2L * cols)

  inner <- 0
  outer <- 32
  while (length(active) && outer <= max_points) {
    s <- start[active]
    tail <- c(active, active + n)
    from <- c(s + inner, pmax(s - outer, lwr[active]))
    to <- c(pmin(s + outer - 1, upr[active]), s - inner - 1)
    size <- pmax(to - from + 1, 0)

    block <- matrix(0, 2L * n, 1L + 2L * cols)
    # Limit how many points are held in memory at once
    for (j in split(seq_along(tail), cumsum(size) %/% max_points)) {
      if (!sum(size[j])) next
      row <- rep(tail[j], size[j])
      i <- (row - 1L) %% n + 1L
      k <- rep(from[j], size[j]) + sequence(size[j]) - 1
      mass <- dist_paired(density, x[i], at = k, .ptype = double())
      v <- as.matrix(suppressWarnings(g(k, i)))
      # Points without mass do not contribute, even if g is undefined there
      v[which(mass == 0), ] <- 0
      failed[i[is.na(mass)]] <- TRUE
      na <- which(!is.na(mass) & rowSums(is.na(v)) > 0)
      if (length(na)) {
        lost <- rowsum(mass[na], i[na])
        id <- as.integer(rownames(lost))
        undefined[id] <- undefined[id] + lost[, 1L]
        v[na, ] <- 0
      }
      add <- rowsum(cbind(mass, mass * v, mass * abs(v)), row)
      block[as.integer(rownames(add)), ] <- add
    }
    blocks <- c(blocks, list(block))
    block <- both(block)
    sums <- sums + block

    width[active] <- outer
    overflow <- overflow | rowSums(!is.finite(block)) > 0
    exhausted <- start - outer <= lwr & start + outer - 1 >= upr
    converged <- abs(sums[, 1L] - total) < 1e-12 &
      rowSums(block[, is_abs, drop = FALSE] > 1e-12 * sums[, is_abs, drop = FALSE]) == 0
    complete[active] <- ((exhausted | converged) %in% TRUE)[active]
    active <- active[!(complete | overflow | failed)[active]]
    inner <- outer
    outer <- outer * 2
  }

  # Probabilities as small as this are also ignored by `expect_quantile()`
  undefined <- undefined > 1e-12

  # Extrapolate, or identify the divergence of, the tails which didn't converge
  for (i in which((!complete | overflow) & !failed & !undefined)) {
    b <- blocks[seq_len(log2(width[i]) - 4)]
    ended <- c(start[i] + width[i] - 1 >= upr[i], start[i] - width[i] <= lwr[i])
    sums[i, c(1L, is_g)] <- vapply(c(1L, is_g), function(col) {
      totals <- vapply(1:2, function(t) {
        S <- vapply(b, function(m) m[i + n * (t - 1L), col], numeric(1L))
        A <- if (col == 1L) S else vapply(b, function(m) m[i + n * (t - 1L), col + cols], numeric(1L))
        last <- length(A)
        if (!is.finite(A[last])) return(tail_total(A[-last], S[-last], overflow = sign(S[last])))
        if (ended[t]) sum(S) else tail_total(A, S)
      }, numeric(1L))
      if (anyNA(totals)) return(NaN)
      out <- sum(totals)
      if (is.nan(out)) NA_real_ else out
    }, numeric(1L))
  }

  mass <- sums[, 1L]
  known <- (mass > 0 & abs(mass - total) < ifelse(complete, 1e-8, 1e-6)) %in% TRUE
  # Not all of the mass is found when g overflows, which doesn't change that the
  # expectation is infinite
  mass[overflow] <- 1
  out <- sums[, is_g, drop = FALSE] / mass
  out[failed | !(known | overflow), ] <- NaN
  out[undefined & !failed, ] <- NA_real_
  out
}

# The mean and variance of distributions `x` on the integers with support `sup`.
# These are `NaN` if they can't be computed (see `lattice_expect()`).
lattice_moments <- function(x, sup, start = stats::median(x), total = 1) {
  lim <- vapply(field(sup, "lim"), as.double, numeric(2L))
  # Moments about `start` (rather than 0), to avoid cancellation
  m <- lattice_expect(wrap_dist(list(x)), function(k, i) {
    d <- k - start[i]
    cbind(d, d^2)
  }, lim[1L, ], lim[2L, ], start, total, cols = 2L)
  variance <- m[, 2L] - m[, 1L]^2
  # The variance is undefined when the mean is infinite
  variance[is.infinite(m[, 1L])] <- NA_real_
  list(mean = start + m[, 1L], variance = variance)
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
# undefined. These are left to `expect_panels()` and `expect_dist()`, which are
# adaptive and identify divergent and undefined expectations, but are slower.
# Also gives whether g(X) is `defined` at all of the grid.
expect_score_grid <- function(dist, tf, tol = 1e-10, chunk = 1000L) {
  n <- vec_size(dist)
  out <- list(mean = rep(NA_real_, n), variance = rep(NA_real_, n), defined = logical(n))
  # Distributions on the integers are summed over their support
  use <- which(!is_lattice(dist) & !is.na(stats::family(dist)))
  if (!length(use)) return(out)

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
    out$defined[i] <- colSums(undefined) == 0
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
    out$variance[i] <- expect((y - rep(mu, each = m))^2)
  }
  out
}

# The mean or variance (`stat`) of transformed distributions `x`. Those which
# aren't found together by `expect_score_grid()` (for smooth transformations of
# continuous distributions), `panel_moments()` (for others) or
# `transformed_lattice_moments()` (for distributions on the integers) are computed
# one at a time.
transformed_moments <- function(x, stat) {
  n <- vec_size(x)
  dist <- x[["dist"]]
  if (any(slot_dims(dist) > 1L)) {
    abort("The moments of transformed multivariate distributions are not supported.")
  }
  tf <- x[["transform"]]
  collapsed <- collapse_transformed(dist, tf)
  dist <- collapsed$dist
  tf <- collapsed$transform

  # Samples, mixtures and similar distributions are computed from their parts
  parts <- point_mass_parts(dist, detect = FALSE)
  if (!all(parts$whole)) {
    y <- numeric(length(parts$x))
    for (j in split(seq_along(y), fn_group_id(tf)[parts$id])) {
      y[j] <- as.double(suppressWarnings(tf[[parts$id[j[1L]]]](parts$x[j])))
    }
    rest <- new_dist(
      dist = parts$rest, transform = tf[parts$rest_id], inverse = list(NULL), class = "dist_transformed"
    )
    return(parts_moments(parts, y, function(stat) transformed_moments(dist_record(rest), stat), stat))
  }

  lattice <- is_lattice(dist)
  out <- rep(NA_real_, n)
  if (any(lattice)) out[lattice] <- transformed_lattice_moments(dist[lattice], tf[lattice], stat)
  is_defined <- logical(n)
  if (!all(lattice)) {
    grid <- expect_score_grid(dist[!lattice], tf[!lattice])
    out[!lattice] <- grid[[stat]]
    is_defined[!lattice] <- grid$defined
  }
  # The grid doesn't reach tails which are infinite but have a tiny probability
  infinite_tails <- function(out, use) {
    use <- which(use & !is.na(out) & !lattice)
    if (length(use)) out[use] <- diverging_moments(dist[use], tf[use], stat, out[use])
    out
  }
  todo <- which(is.na(out))
  if (!length(todo)) return(infinite_tails(out, TRUE))

  # Limit the distributions to where the transformation is defined, if it is
  # undefined with only a small probability
  defined <- list(lower = rep(-Inf, length(todo)), upper = rep(Inf, length(todo)), p = numeric(length(todo)))
  check <- which(!is_defined[todo])
  if (length(check)) {
    range <- defined_range(dist[todo[check]], tf[todo[check]])
    for (nm in names(defined)) defined[[nm]][check] <- range[[nm]]
  }
  undefined <- numeric(n)
  undefined[todo] <- defined$p
  cut <- which(defined$p > 1e-12 & defined$p <= 1e-4)
  base <- lapply(todo, function(i) dist[i])
  if (length(cut)) {
    limited <- dist_truncated(dist[todo[cut]], defined$lower[cut], defined$upper[cut])
    base[cut] <- lapply(seq_along(cut), function(i) limited[i])
    out[todo[cut]] <- expect_score_grid(limited, tf[todo[cut]])[[stat]]
  }

  # An error is left to be found again for its distribution alone
  settled <- logical(length(todo))
  use <- which(is.na(out[todo]) & defined$p <= 1e-12 & !lattice[todo] & !is.na(stats::family(dist[todo])))
  if (length(use)) {
    v <- isolate_errors(todo[use], function(i) panel_moments(dist[i], tf[i], stat), NaN)
    settled[use] <- !is.nan(v)
    out[todo[use]] <- v
  }

  failed <- logical(n)
  for (j in which(is.na(out[todo]) & !settled & defined$p <= 1e-4)) {
    i <- todo[j]
    withCallingHandlers(
      out[i] <- expect_moment(base[[j]], tf[[i]], stat),
      # Give one warning for all of the distributions
      distributional_expectation = function(w) {
        failed[i] <<- failed[i] || w$failed
        undefined[i] <<- max(undefined[i], w$undefined)
        tryInvokeRestart("muffleWarning")
      }
    )
  }
  out[undefined > 1e-12 & !is.finite(out)] <- NA_real_
  # (Without a warning, as for other undefined moments)
  out <- infinite_tails(out, undefined <= 1e-12)
  expect_warn(stat, is.na(out), failed, undefined)
  out
}

# The mean or variance of distributions `dist` on the integers transformed by
# `tf`, which is missing if it isn't defined or can't be computed.
transformed_lattice_moments <- function(dist, tf, stat) {
  start <- suppressWarnings(stats::median(dist))
  g <- paired_fns(tf)
  # Moments about a likely value (rather than 0), to avoid cancellation
  centre <- suppressWarnings(g(round(start), seq_along(start)))
  centre[!is.finite(centre)] <- 0
  lim <- vapply(field(support(dist), "lim"), function(l) {
    if (length(l) == 2L) as.double(l) else c(NA_real_, NA_real_)
  }, numeric(2L))
  # The mean can be finite when the variance isn't, so doesn't use the squares
  m <- lattice_expect(dist, function(k, i) {
    d <- g(k, i) - centre[i]
    if (stat == "mean") d else cbind(d, d^2)
  }, lim[1L, ], lim[2L, ], start, cols = if (stat == "mean") 1L else 2L)
  if (stat == "mean") return(centre + m[, 1L])
  ifelse(is.finite(m[, 1L]), m[, 2L] - m[, 1L]^2, NA_real_)
}

# (Not inlined, so that each function has its own environment)
compose_fns <- function(outer, inner) {
  force(outer)
  force(inner)
  function(v) outer(inner(v))
}

expect_moment <- function(dist, g, stat) {
  mu <- expect_dist(dist, g)
  if (stat == "mean") return(mu)
  if (!is.finite(mu)) return(NA_real_)
  expect_dist(dist, function(v) (g(v) - mu)^2)
}

# The mean or variance (`stat`) of a single distribution without its own method,
# from its quantiles. Unlike integrating over the density, this can't miss the
# region of mass (such as a narrow peak far from 0), and includes point masses.
quantile_moment <- function(dist, stat) {
  out <- expect_score_grid(dist, list(identity))[[stat]]
  if (!is.na(out)) return(out)
  failed <- FALSE
  out <- withCallingHandlers(
    expect_moment(dist, identity, stat),
    distributional_expectation = function(w) {
      failed <<- TRUE
      tryInvokeRestart("muffleWarning")
    }
  )
  expect_warn(stat, is.na(out), failed, 0, what = "distribution")
  out
}

# Does the family of each distribution (and of any distributions it wraps) have a
# `quantile()` method? The default is a slow and approximate search of the c.d.f.
has_quantile_method <- function(dist) {
  fam <- lapply(family(dist, recursive = TRUE), unlist, use.names = FALSE)
  known <- unique(unlist(fam))
  known <- known[vapply(paste0("dist_", known), function(cls) {
    # Methods of other packages may ignore `tail`, which the integration needs
    method <- utils::getS3method("quantile", cls, optional = TRUE)
    !is.null(method) && "tail" %in% names(formals(method))
  }, logical(1L))]
  vapply(fam, function(f) all(f %in% known), logical(1L))
}

# Can a single distribution be integrated from its quantiles? This also needs them
# to be computed in the tails, which some methods fail to do.
has_quantile <- function(dist) {
  if (!has_quantile_method(dist)) return(FALSE)
  q <- tryCatch(
    suppressWarnings(dist_quantiles(dist, c(1e-12, 0.5, 1 - 1e-12))),
    error = function(e) NA_real_
  )
  !anyNA(q)
}

# One warning for a vector of distributions, for those with a missing value (`na`)
# since the expectation couldn't be computed (`failed`) or g(X) is `undefined`
# with this probability, and those for which this was ignored. Probabilities up to
# 1e-8 are ignored silently, as this is the accuracy of the integration.
expect_warn <- function(stat, na, failed, undefined, what = "transformed distribution") {
  n <- length(na)
  is_undefined <- na & undefined > 1e-12
  failed <- failed & na & !is_undefined
  ignored <- !na & undefined > 1e-8
  if (!any(is_undefined | failed | ignored)) return(invisible())
  of <- function(i) if (n == 1L) "" else sprintf(" for %i of %i distributions", sum(i), n)
  prob <- function(i) {
    paste0(if (sum(i) > 1L) "up to ", format(max(undefined[i]), digits = 2))
  }
  hint <- "Use `dist_truncated()` to limit the distribution to values with a defined transformation, before transforming it."
  msg <- c(
    if (any(failed)) sprintf(
      "Could not accurately compute the %s of the %s%s, returning `NA`.",
      stat, what, of(failed)
    ),
    if (any(is_undefined)) sprintf(
      "The %s is `NA`%s, as the transformation is undefined with probability %s.",
      stat, of(is_undefined), prob(is_undefined)
    ),
    if (any(ignored)) sprintf(
      "The %s ignores values with an undefined transformation%s, which have probability %s.",
      stat, of(ignored), prob(ignored)
    )
  )
  names(msg) <- c("", rep("!", length(msg) - 1L))
  rlang::warn(
    c(msg, i = if (any(is_undefined | ignored)) hint),
    class = "distributional_expectation",
    failed = any(failed), undefined = max(0, undefined[is_undefined | ignored])
  )
}

# The range of each distribution in `dist` that its transformation `tf` is
# defined for, and the probability `p` of being outside of it. If the undefined
# values aren't only in the tails there is no such range, but `p` is approximated.
#
# Quantiles over the region of mass are used to find where a transformation
# becomes undefined, and then bisection between them.
defined_range <- function(dist, tf) {
  n <- vec_size(dist)
  out <- list(lower = rep(-Inf, n), upper = rep(Inf, n), p = numeric(n))
  lattice <- is_lattice(dist)
  for (i in seq_len(n)) {
    d <- dist[i]
    is_na <- function(x) is.na(suppressWarnings(tf[[i]](x)))
    # Upper tail quantiles of discrete distributions can be slow
    # These reach just beyond the probability that is ignored by the integration
    use <- score_grid$p >= 1e-12
    p <- c(score_grid$p[use], 5e-13, 5e-13)
    upper <- c(score_grid$upper[use], FALSE, TRUE)
    weight <- c((score_grid$w1 + score_grid$w2)[use] / 2, 0, 0)
    q <- tryCatch(suppressWarnings(c(
      dist_quantiles(d, p[!upper]),
      if (lattice[i]) dist_quantiles(d, 1 - p[upper]) else dist_quantiles(d, p[upper], "upper")
    )), error = function(e) NA_real_)
    if (anyNA(q)) next
    na <- is_na(q)
    if (!any(na)) next
    o <- order(q)
    q <- q[o]
    na <- na[o]
    ok <- if (all(na)) c(1L, 1L) else range(which(!na))
    if (all(na) || any(na[ok[1L]:ok[2L]])) {
      out$p[i] <- sum(weight[c(which(!upper), which(upper))][o][na])
      next
    }
    # The limit between an undefined and a defined value, to within rounding
    # error of the distance between them
    limit <- function(undefined, defined) {
      for (step in 1:52) {
        mid <- undefined / 2 + defined / 2
        if (is_na(mid)) undefined <- mid else defined <- mid
      }
      c(undefined, defined)
    }
    if (ok[1L] > 1) {
      lim <- limit(q[ok[1L] - 1], q[ok[1L]])
      if (lattice[i]) lim <- ceiling(lim[2L] - 1e-7) - 1:0
      out$lower[i] <- lim[2L]
      out$p[i] <- cdf(d, lim[1L])
    }
    if (ok[2L] < length(q)) {
      lim <- limit(q[ok[2L] + 1], q[ok[2L]])
      if (lattice[i]) lim <- rep(floor(lim[2L] + 1e-7), 2L)
      out$upper[i] <- lim[2L]
      out$p[i] <- out$p[i] + cdf(d, lim[1L], tail = "upper")
    }
  }
  out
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
  q <- suppressWarnings(dist_quantiles(dist, c(1e-10, 0.5, 1 - 1e-10)))
  if(anyNA(q)) return(NA_real_)
  if(is_lattice(dist)) {
    lim <- as.numeric(field(support(dist), "lim")[[1L]])
    out <- lattice_expect(dist, function(k, i) g(k), lim[1L], lim[2L], q[2L])[1L]
    if(!is.nan(out)) return(out)
  }
  # This includes distributions with mass on too many integers to sum
  expect_quantile(dist, g)
}

expect_fail <- function() {
  # Combined with those of other distributions by `transformed_moments()`
  rlang::warn("Could not accurately compute the expectation.", class = "distributional_expectation", failed = TRUE, undefined = 0)
  NA_real_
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
try_integrate <- function(f, lower, upper, rel.tol = c(1e-8, 1e-4), subdivisions = c(100L, 100L)) {
  for(i in seq_along(rel.tol)) {
    res <- tryCatch(
      stats::integrate(f, lower, upper, rel.tol = rel.tol[i], subdivisions = subdivisions[i])$value,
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
    if(any(v < 0)) negative <<- TRUE
    v * d
  }
  negative <- FALSE
  # Densities found by root finding (such as `dist_gh()`) aren't smooth enough to
  # reach a small tolerance, so give up on it early
  integrate_block <- function(f, block) {
    try_integrate(f, block[1], block[2], rel.tol = c(1e-7, 1e-4), subdivisions = c(8L, 100L))
  }

  A <- S <- numeric()
  negligible <- 0L
  for(j in seq_len(max_blocks)) {
    block <- sort(c(edge(j - 1), edge(j)))
    if(block[1] == block[2]) break
    a <- tryCatch(integrate_block(function(x) abs(f(x)), block),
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
      s <- tryCatch(sign(f(mean(block))), error = function(e) NaN)
      # f(x) can underflow to 0 in the rest of the block
      if(isTRUE(s == 0) && length(S)) s <- sign(S[length(S)])
      return(tail_total(A, S, overflow = s))
    }
    s <- if(!negative) a else {
      tryCatch(integrate_block(f, block), error = function(e) NULL)
    }
    if(!isTRUE(is.finite(s))) return(NaN)
    A <- c(A, a)
    S <- c(S, s)
    negligible <- if(a <= 1e-14 * (scale + sum(A))) negligible + 1L else 0L
    if(negligible >= 2L) return(sum(S))
  }

  tail_total(A, S)
}
