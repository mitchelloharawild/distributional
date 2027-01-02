# The c.d.f. and quantiles of standardised skew normal and skew t distributions.
# `df = Inf` is the skew normal.

# P(Z <= z), or P(Z > z) for the upper tail.
#
# With d = atan(alpha), P(Z <= z) for z <= 0 and alpha >= 0 is
#   1/pi * integral of (1 + z^2 / (df * cos(t)^2))^(-df/2) from t = d to pi/2,
# (for the skew normal this is Phi(z) - 2 T(z, alpha), with T being Owen's T).
# Other cases follow by reflection, so tail probabilities keep their precision.
skew_cdf <- function(z, alpha, df = Inf, tail = "lower") {
  n <- max(length(z), length(alpha), length(df))
  s <- if (tail == "lower") 1 else -1
  z <- rep_len(s * z, n)
  alpha <- rep_len(s * alpha, n)
  df <- rep_len(df, n)

  out <- rep(NA_real_, n)
  ok <- which(!is.na(z) & !is.na(alpha) & !is.na(df))
  if (!length(ok)) return(out)
  reflect <- z[ok] > 0
  s <- ifelse(reflect, -1, 1)
  p <- skew_lower_tail(s * z[ok], s * alpha[ok], df[ok])
  out[ok] <- ifelse(reflect, 1 - p, p)
  out
}

# P(Z <= z) for z <= 0
skew_lower_tail <- function(z, alpha, df) {
  # Integrate over u = pi/2 - t with the tanh-sinh rule, whose nodes `u` and
  # weights `w` on [0, 1] adapt to integrands that change quickly near 0
  h <- 0.035
  t <- seq(-94, 94) * h
  u <- 1 / (1 + exp(-pi * sinh(t)))
  w <- h * pi * cosh(t) * u * rev(u)

  # Start where the integrand is exp(-40) of its largest value, at `hi`
  hi <- atan2(1, abs(alpha))
  drop <- ifelse(is.finite(df), df * expm1(80 / df), 80) / z^2
  scale <- ifelse(is.finite(df), exp(80 / df), 1)
  lo <- asin(1 / sqrt((1 + alpha^2) * scale + drop))

  z2 <- z^2 / sin(lo + outer(hi - lo, u))^2
  f <- exp(-z2 / 2)
  t_df <- which(is.finite(df))
  f[t_df, ] <- exp(-df[t_df] / 2 * log1p(z2[t_df, , drop = FALSE] / df[t_df]))
  p <- (hi - lo) / pi * drop(f %*% w)
  p[z == -Inf] <- 0
  ifelse(alpha < 0, 2 * stats::pt(z, df) - p, p)
}

# The log density of the standardised distributions
skew_log_density <- function(z, alpha, df = Inf) {
  # Avoid 0 * Inf when `alpha` is 0 and `z` is infinite
  v <- pmin(pmax(z, -.Machine$double.xmax), .Machine$double.xmax)
  # sqrt((df + 1) / (df + z^2)) * z, written to be finite for large z
  v <- ifelse(is.finite(df) & v != 0, sign(v) * sqrt((df + 1) / (1 + df / v^2)), v)
  log(2) + stats::dt(z, df, log = TRUE) + stats::pt(alpha * v, df + 1, log.p = TRUE)
}

# Quantiles found by inverting the c.d.f. with Newton's method on the log scale,
# replaced by bisection for steps that leave the interval containing the root.
skew_quantile <- function(p, alpha, df = Inf, tail = "lower") {
  n <- max(length(p), length(alpha), length(df))
  p <- rep_len(p, n)
  p[p < 0 | p > 1] <- NaN
  # Reflect so that `p` is the probability of the smaller tail, on the left
  s <- rep(if (tail == "lower") 1 else -1, n)
  upper <- which(p > 0.5)
  s[upper] <- -s[upper]
  p[upper] <- 1 - p[upper]
  alpha <- s * rep_len(alpha, n)
  df <- rep_len(df, n)

  # The quantile is between those for alpha = 0 and an infinite alpha
  lo <- ifelse(alpha < 0, stats::qt(p / 2, df), stats::qt(p, df))
  hi <- ifelse(alpha < 0, stats::qt(p, df), stats::qt((1 + p) / 2, df))
  # It can be at one of these limits, so allow for their rounding error
  lo <- lo - 1e-8 * (1 + abs(lo))
  hi <- hi + 1e-8 * (1 + abs(hi))
  z <- (lo + hi) / 2
  z[p == 0] <- -Inf
  todo <- which(is.finite(z) & !is.na(p))
  for (iter in seq_len(200L)) {
    if (!length(todo)) break
    z_i <- z[todo]
    log_p <- log(skew_cdf(z_i, alpha[todo], df[todo]))
    err <- log_p - log(p[todo])
    lo[todo] <- ifelse(err < 0, z_i, lo[todo])
    hi[todo] <- ifelse(err < 0, hi[todo], z_i)
    new <- z_i - err * exp(log_p - skew_log_density(z_i, alpha[todo], df[todo]))
    bisect <- is.na(new) | new <= lo[todo] | new >= hi[todo]
    new[bisect] <- ((lo[todo] + hi[todo]) / 2)[bisect]
    z[todo] <- new
    todo <- todo[abs(new - z_i) > 1e-10 * (1 + abs(new))]
  }
  s * z
}
