# Interpolated grid distributions
#
# dist_quantile() and dist_cdf() describe a distribution by values `x` at
# cumulative probabilities `p`. With their default options the grid is
# interpolated linearly by the interp_*() functions in dist_percentile.R. The
# other options are computed here, from a monotone curve through the grid in
# a scale of the probabilities, u = s(p):
#
# - dist_quantile() interpolates the quantile function, x as a function of u.
# - dist_cdf() interpolates the cdf, u as a function of x.
#
# The other function of each pair is the exact inverse of the interpolant, so
# that cdf(quantile(p)) == p, and the density is the derivative of the cdf.

# The default options, which use the original linear interpolation.
grid_is_default <- function(interpolate, scale, tails, lower, upper) {
  interpolate == "linear" & scale == "identity" & tails == "none" &
    lower == -Inf & upper == Inf
}

grid_options <- function(x, p, interpolate, scale, tails, lower, upper,
                         grid_arg) {
  interpolate <- vapply(interpolate, rlang::arg_match0, character(1L),
    values = c("linear", "monotone"), arg_nm = "interpolate", USE.NAMES = FALSE)
  scale <- vapply(scale, rlang::arg_match0, character(1L),
    values = c("identity", "probit", "logit"), arg_nm = "scale", USE.NAMES = FALSE)
  tails <- vapply(tails, rlang::arg_match0, character(1L),
    values = c("none", "linear"), arg_nm = "tails", USE.NAMES = FALSE)
  lower <- vctrs::vec_cast(lower, double())
  upper <- vctrs::vec_cast(upper, double())

  args <- vctrs::vec_recycle_common(
    x = x, p = p, interpolate = interpolate, scale = scale, tails = tails,
    lower = lower, upper = upper
  )
  # Grids with other options must be strictly increasing in the interpolated
  # variable, and the probability scales need probabilities inside (0, 1).
  check <- which(!grid_is_default(
    args$interpolate, args$scale, args$tails, args$lower, args$upper
  ))
  for (i in check) {
    xi <- args$x[[i]]
    pi <- args$p[[i]]
    t <- if (grid_arg == "quantile") pi else xi
    if (length(xi) < 2L || anyNA(xi) || anyNA(pi)) {
      abort("Interpolated grids need at least two values, without missing values.")
    }
    if (any(diff(t) <= 0)) {
      abort(sprintf("`%s` must be strictly increasing for these interpolation options.",
                    if (grid_arg == "quantile") "quantile" else "x"))
    }
    if (any(diff(if (grid_arg == "quantile") xi else pi) < 0)) {
      abort(sprintf("`%s` must be non-decreasing.",
                    if (grid_arg == "quantile") "x" else "cdf"))
    }
    if (args$scale[i] != "identity" && (any(pi <= 0) || any(pi >= 1))) {
      abort(sprintf(
        "Probabilities must be strictly between 0 and 1 for `scale = \"%s\"`; give the support with `lower` and `upper`.",
        args$scale[i]
      ))
    }
    if (args$lower[i] > args$upper[i]) abort("`lower` must not exceed `upper`.")
  }
  args
}

# Probability scales: u = to(p), p = from(u), and dp/du.
grid_scale <- function(scale) {
  switch(scale,
    identity = list(
      to = identity,
      from = function(u) pmin(pmax(u, 0), 1),
      dp = function(u) as.double(u >= 0 & u <= 1)
    ),
    probit = list(to = stats::qnorm, from = stats::pnorm, dp = stats::dnorm),
    logit = list(to = stats::qlogis, from = stats::plogis, dp = stats::dlogis)
  )
}

# A monotone curve y(t) through points with t increasing and y non-decreasing:
# piecewise linear, or a cubic Hermite spline with the slopes of Fritsch and
# Carlson (1980), which is monotone between the points. With `tails =
# "linear"` the curve continues beyond the end points along the secant of the
# outermost interval; otherwise it is missing there.
grid_curve <- function(t, y, interpolate, tails) {
  n <- length(t)
  delta <- diff(y) / diff(t)
  m <- NULL
  if (interpolate == "monotone") {
    m <- c(delta[1L], (delta[-1L] + delta[-(n - 1L)]) / 2, delta[n - 1L])
    flat <- delta == 0
    m[c(flat, FALSE) | c(FALSE, flat)] <- 0
    for (k in which(!flat)) {
      a <- m[k] / delta[k]
      b <- m[k + 1L] / delta[k]
      r <- a^2 + b^2
      if (r > 9) {
        tau <- 3 / sqrt(r)
        m[k] <- tau * a * delta[k]
        m[k + 1L] <- tau * b * delta[k]
      }
    }
  }
  list(t = t, y = y, m = m, delta = delta, tails = tails == "linear")
}

# The curve's value at `tt`, or with `deriv = TRUE` its derivative.
curve_eval <- function(cv, tt, deriv = FALSE) {
  n <- length(cv$t)
  out <- rep(NA_real_, length(tt))
  lo <- !is.na(tt) & tt < cv$t[1L]
  hi <- !is.na(tt) & tt > cv$t[n]
  inside <- !is.na(tt) & !lo & !hi
  if (cv$tails) {
    s_lo <- cv$delta[1L]
    s_hi <- cv$delta[n - 1L]
    if (deriv) {
      out[lo] <- s_lo
      out[hi] <- s_hi
    } else {
      # A flat end continues flat, even to infinity.
      out[lo] <- cv$y[1L] + if (s_lo == 0) 0 else (tt[lo] - cv$t[1L]) * s_lo
      out[hi] <- cv$y[n] + if (s_hi == 0) 0 else (tt[hi] - cv$t[n]) * s_hi
    }
  }
  if (!any(inside)) return(out)
  ti <- tt[inside]
  k <- findInterval(ti, cv$t, rightmost.closed = TRUE, all.inside = TRUE)
  h <- cv$t[k + 1L] - cv$t[k]
  s <- (ti - cv$t[k]) / h
  out[inside] <- if (is.null(cv$m)) {
    if (deriv) cv$delta[k] else cv$y[k] + s * (cv$y[k + 1L] - cv$y[k])
  } else {
    hermite(s, h, cv$y[k], cv$y[k + 1L], cv$m[k], cv$m[k + 1L], deriv)
  }
  out
}

hermite <- function(s, h, y0, y1, m0, m1, deriv = FALSE) {
  if (deriv) {
    (6 * s^2 - 6 * s) * (y0 - y1) / h + (3 * s^2 - 4 * s + 1) * m0 +
      (3 * s^2 - 2 * s) * m1
  } else {
    (2 * s^3 - 3 * s^2 + 1) * y0 + (s^3 - 2 * s^2 + s) * h * m0 +
      (3 * s^2 - 2 * s^3) * y1 + (s^3 - s^2) * h * m1
  }
}

# The inverse of the curve: the largest t with y(t) <= yy, so that where the
# curve is flat the inverse is right-continuous, as a cdf is.
curve_inverse <- function(cv, yy) {
  n <- length(cv$t)
  out <- rep(NA_real_, length(yy))
  lo <- !is.na(yy) & yy < cv$y[1L]
  hi <- !is.na(yy) & yy >= cv$y[n]
  inside <- !is.na(yy) & !lo & !hi
  if (cv$tails) {
    s_lo <- cv$delta[1L]
    s_hi <- cv$delta[n - 1L]
    out[lo] <- if (s_lo == 0) -Inf else cv$t[1L] + (yy[lo] - cv$y[1L]) / s_lo
    out[hi] <- if (s_hi == 0) Inf else cv$t[n] + (yy[hi] - cv$y[n]) / s_hi
  } else {
    out[hi & yy == cv$y[n]] <- cv$t[n]
  }
  if (!any(inside)) return(out)
  yi <- yy[inside]
  # y[k] <= yi < y[k + 1], so the interval is increasing at its right end.
  k <- findInterval(yi, cv$y)
  h <- cv$t[k + 1L] - cv$t[k]
  if (is.null(cv$m)) {
    s <- (yi - cv$y[k]) / (cv$y[k + 1L] - cv$y[k])
  } else {
    # Bisection, as the Hermite cubic is monotone on each interval.
    a <- numeric(length(yi))
    b <- rep(1, length(yi))
    y0 <- cv$y[k]
    y1 <- cv$y[k + 1L]
    m0 <- cv$m[k]
    m1 <- cv$m[k + 1L]
    for (iter in seq_len(52L)) {
      mid <- (a + b) / 2
      below <- hermite(mid, h, y0, y1, m0, m1) <= yi
      a[below] <- mid[below]
      b[!below] <- mid[!below]
    }
    s <- (a + b) / 2
  }
  out[inside] <- cv$t[k] + s * h
  out
}

# One grid distribution: `x` at cumulative probabilities `p` with the options
# in `opt`. `type` is "quantile" when the quantile function is interpolated,
# or "cdf" when the cdf is.
grid_dist <- function(x, p, opt, type) {
  sc <- grid_scale(opt$scale)
  u <- sc$to(p)
  cv <- if (type == "quantile") {
    grid_curve(u, x, opt$interpolate, opt$tails)
  } else {
    grid_curve(x, u, opt$interpolate, opt$tails)
  }
  list(cv = cv, sc = sc, type = type, lower = opt$lower, upper = opt$upper,
       complete = opt$tails == "linear" || (p[1L] == 0 && p[length(p)] == 1))
}

grid_dist_quantile <- function(g, p) {
  u <- g$sc$to(p)
  q <- if (g$type == "quantile") curve_eval(g$cv, u) else curve_inverse(g$cv, u)
  q[!is.na(p) & (p < 0 | p > 1)] <- NaN
  pmin(pmax(q, g$lower), g$upper)
}

grid_dist_cdf <- function(g, q) {
  u <- if (g$type == "quantile") curve_inverse(g$cv, q) else curve_eval(g$cv, q)
  p <- g$sc$from(u)
  # Values beyond `lower` and `upper` are censored to them.
  p[!is.na(q) & q < g$lower] <- 0
  p[!is.na(q) & q >= g$upper] <- 1
  p
}

grid_dist_density <- function(g, at) {
  if (g$type == "quantile") {
    u <- curve_inverse(g$cv, at)
    d <- g$sc$dp(u) / curve_eval(g$cv, u, deriv = TRUE)
  } else {
    u <- curve_eval(g$cv, at)
    d <- g$sc$dp(u) * curve_eval(g$cv, at, deriv = TRUE)
  }
  d[!is.na(at) & (at < g$lower | at > g$upper)] <- 0
  d[is.infinite(u)] <- 0
  d
}

# Moments integrate the quantile function in the interpolation scale,
# E f(X) = int f(Q(u)) s^-1'(u) du, by Simpson's rule within each interval of
# the grid and adaptively over the tails. They need the whole distribution:
# tails, or a grid from probability 0 to 1.
grid_dist_moment <- function(g, f) {
  if (!g$complete) return(NA_real_)
  qu <- if (g$type == "quantile") {
    function(u) curve_eval(g$cv, u)
  } else {
    function(u) curve_inverse(g$cv, u)
  }
  h <- function(u) {
    out <- f(pmin(pmax(qu(u), g$lower), g$upper)) * g$sc$dp(u)
    out[g$sc$dp(u) == 0] <- 0
    out
  }
  uk <- unique(if (g$type == "quantile") g$cv$t else g$cv$y)
  m <- 16L
  w <- c(1, rep(c(4, 2), length.out = m - 1L), 1) / (3 * m)
  s <- seq(0, 1, length.out = m + 1L)
  len <- diff(uk)
  u <- outer(s, len) + rep(uk[-length(uk)], each = m + 1L)
  inner <- sum(colSums(w * matrix(h(u), m + 1L)) * len)
  lim <- if (identical(g$sc$from, stats::pnorm) || identical(g$sc$from, stats::plogis)) {
    c(-Inf, Inf)
  } else {
    c(0, 1)
  }
  tail_int <- function(a, b) {
    if (a >= b) return(0)
    stats::integrate(h, a, b, rel.tol = 1e-10, subdivisions = 1000L)$value
  }
  tryCatch(
    inner + tail_int(lim[1L], uk[1L]) + tail_int(uk[length(uk)], lim[2L]),
    error = function(e) NA_real_
  )
}

grid_dist_support <- function(g) {
  lim <- if (g$complete) {
    grid_dist_quantile(g, c(0, 1))
  } else {
    pmin(pmax(range(if (g$type == "quantile") g$cv$y else g$cv$t), g$lower), g$upper)
  }
  list(lim = lim, closed = is.finite(lim))
}

# Apply `f(g, at)` to each distribution of a dist_quantile() or dist_cdf()
# record with non-default options, or `default(x, p, at)` to those with the
# default ones, and combine the results with `combine`.
grid_apply <- function(x, grid_field, type, at, f, default,
                       combine = function(res) unlist(res)) {
  xs <- x[["x"]]
  ps <- x[[grid_field]]
  n <- length(xs)
  opts <- vctrs::new_data_frame(list(
    interpolate = x[["interpolate"]], scale = x[["scale"]],
    tails = x[["tails"]], lower = x[["lower"]], upper = x[["upper"]]
  ))
  if (!is.null(at)) at <- vctrs::vec_recycle(at, n)
  res <- lapply(seq_len(n), function(i) {
    opt <- opts[i, ]
    ati <- if (is.null(at)) NULL else at[[i]]
    if (grid_is_default(opt$interpolate, opt$scale, opt$tails, opt$lower, opt$upper)) {
      default(xs[[i]], ps[[i]], ati)
    } else {
      f(grid_dist(xs[[i]], ps[[i]], opt, type), ati)
    }
  })
  combine(res)
}

grid_apply_support <- function(x, grid_field, type) {
  res <- grid_apply(x, grid_field, type, NULL,
    function(g, at) grid_dist_support(g),
    function(x, p, at) list(lim = range(x), closed = !near(range(p), 0)),
    combine = identity
  )
  new_support_region(
    rep_len(list(double()), length(res)),
    lapply(res, `[[`, "lim"),
    lapply(res, `[[`, "closed")
  )
}

# Variances integrate the quantile function, except with the default options,
# which keep the default method.
grid_variance <- function(x, grid_field, type, ...) {
  vapply(seq_len(length(x[["x"]])), function(i) {
    xi <- vctrs::vec_slice(x, i)
    opt <- list(interpolate = xi[["interpolate"]], scale = xi[["scale"]],
                tails = xi[["tails"]], lower = xi[["lower"]], upper = xi[["upper"]])
    if (grid_is_default(opt$interpolate, opt$scale, opt$tails, opt$lower, opt$upper)) {
      return(variance.dist_default(xi, ...))
    }
    g <- grid_dist(xi[["x"]][[1L]], xi[[grid_field]][[1L]], opt, type)
    m <- grid_dist_moment(g, identity)
    grid_dist_moment(g, function(q) (q - m)^2)
  }, double(1L))
}
