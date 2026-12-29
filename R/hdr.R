#' Construct highest density regions
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Class constructor function to help with manually creating highest density
#' regions. A region is all points where the log density of the distribution is
#' at least `log_threshold`, which can describe regions of any shape with any
#' number of variates.
#'
#' @param dist The distribution(s).
#' @param log_threshold The log density at the boundary of each region.
#' @param size The coverage of the region between \[0, 100\].
#'
#' @return A "hdr" vector
#'
#' @author Mitchell O'Hara-Wild
#'
#' @seealso [`hdr.distribution()`] computes the threshold from the coverage.
#'
#' @examples
#' new_hdr(dist_normal(), log_threshold = dnorm(1.96, log = TRUE), size = 95)
#'
#' @export
new_hdr <- function(dist = new_dist(), log_threshold = double(), size = double()) {
  if (!is_distribution(dist)) {
    abort("`dist` must be a distribution.")
  }
  vec_assert(log_threshold, double())
  vec_assert(size, double())
  if (any(size < 0 | size > 100, na.rm = TRUE))
    abort("'size' must be between [0, 100].")

  out <- vec_recycle_common(dist = dist, log_threshold = log_threshold)
  out[["level"]] <- vctrs::vec_recycle(size, vec_size(out[["log_threshold"]]))
  vctrs::new_rcrd(out, class = "hdr")
}

#' Compute highest density regions
#'
#' Used to find the region with the highest density which has a particular
#' probability of containing a value from a distribution.
#'
#' @param x Object to create hdr from.
#' @param ... Additional arguments used by methods.
#'
#' @export
hdr <- function(x, ...){
  UseMethod("hdr")
}

#' @export
hdr.default <- function(x, ...){
  abort(sprintf(
    "Objects of type `%s` are not supported by `hdr()`, you can create a custom `hdr` with `new_hdr()`",
    class(x)[1L]
  ))
}

#' Is the object a hdr
#'
#' @param x An object.
#'
#' @export
is_hdr <- function(x) {
  inherits(x, "hdr")
}

#' @export
format.hdr <- function(x, justify = "right", ...) {
  dist <- field(x, "dist")
  vapply(seq_along(x), function(i) {
    level <- field(x, "level")[i]
    # Regions of several variates are shown by their distribution
    if (any(slot_dims(dist[i]) > 1L)) return(paste0("{", format(dist[i]), "}", level))
    int <- hilo(x[i])[[1L]]
    limit <- paste(
      format(field(int, "lower"), justify = justify, ...),
      format(field(int, "upper"), justify = justify, ...),
      sep = ", "
    )
    paste0(paste0("[", limit, "]", collapse = ""), level)
  }, character(1L))
}

#' @export
is.na.hdr <- function(x) {
  is.na(field(x, "log_threshold"))
}

#' @export
`$.hdr` <- function(x, name){
  field(x, name)
}

#' @importFrom utils .DollarNames
#' @export
.DollarNames.hdr <- function(x, pattern){
  utils::.DollarNames(vec_data(x), pattern)
}

#' @method vec_math hdr
#' @export
vec_math.hdr <- function(.fn, .x, ...){
  abort(c(
    sprintf("Cannot compute `%s()` of highest density regions.", .fn),
    "i" = "Transform the distribution, then use `hdr()`."
  ))
}

#' @method vec_arith hdr
#' @export
vec_arith.hdr <- function(op, x, y, ...){
  abort(c(
    "Arithmetic with highest density regions is not supported.",
    "i" = "Transform the distribution, then use `hdr()`."
  ))
}

#' Intervals of highest density regions
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The highest density region of a univariate distribution is one or more
#' intervals. These are found from where the density crosses the threshold of the
#' region.
#'
#' If the density is flat at the threshold, all of the flat part is in the region
#' and its coverage can be larger than its level. The intervals instead have the
#' requested coverage, by keeping only some of these equally dense points: those
#' beside denser points, or otherwise the central ones. For example, the 95%
#' interval of `dist_uniform(0, 1)` is \[0.025, 0.975\].
#'
#' @param x Highest density regions from [`hdr()`] of univariate distributions.
#' @param n The number of quantiles used to search for the intervals.
#' @param ... Not used.
#'
#' @return A list with a `hilo` vector for each region, containing its
#'   intervals. The `level` of a region's only interval is the level of the
#'   region. If there are several intervals, their levels are the probability in
#'   each of them.
#'
#' @seealso [`hdr.distribution()`], [`hilo.distribution()`]
#'
#' @examples
#' dist <- dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.3, 0.7))
#' region <- hdr(dist, 95)
#' region
#'
#' intervals <- hilo(region)[[1]]
#' intervals$lower
#' intervals$upper
#' intervals$level
#'
#' @export
hilo.hdr <- function(x, n = 512, ...){
  dist <- field(x, "dist")
  out <- lapply(seq_along(x), function(i) {
    level <- field(x, "level")[i]
    threshold <- field(x, "log_threshold")[i]
    if (is.na(threshold) || is.na(dist[i])) return(new_hilo(NA_real_, NA_real_, level))
    if (any(slot_dims(dist[i]) > 1L)) {
      abort("The highest density region of a multivariate distribution can't be given as intervals.")
    }
    hdr_intervals(dist[i], threshold, level, n)
  })
  new_list_of(out, ptype = new_hilo())
}

# The intervals of a univariate `dist` with a log density of at least `threshold`
hdr_intervals <- function(dist, threshold, level, n) {
  raw <- hdr_unwrap(dist_elem(dist, 1L))
  dist <- wrap_dist(list(raw))
  if (is_unimodal(raw)) {
    if (threshold == -Inf) {
      lim <- as.double(quantile(dist, c(0, 1))[[1L]])
      if (!anyNA(lim)) return(new_hilo(lim[1L], lim[2L], level))
    }
    # The threshold may not be from `level` if given to `new_hdr()`
    int <- hdr_unimodal(dist, level / 100)
    if (!is.null(int) && abs(int$log_threshold - threshold) < 1e-8) {
      return(new_hilo(int$lower, int$upper, level))
    }
  }
  pts <- if (is_lattice(raw)) lattice_points(raw)
  if (length(pts)) {
    mass <- point_mass(rep(dist, length(pts)), pts)
    keep <- mass > 0
    pts <- as.double(pts[keep])
    mass <- mass[keep]
    runs <- hdr_runs(log(mass) >= threshold - 1e-10, mass)
    lower <- pts[runs$start]
    upper <- pts[runs$end]
    # An infinite support is only enumerated between its tail quantiles
    if (threshold == -Inf) {
      lower[1L] <- quantile(dist, 0)
      upper[length(upper)] <- quantile(dist, 1)
    }
    if (length(lower) > 1L) {
      level <- 100 * vapply(seq_along(lower), function(i) {
        sum(mass[runs$start[i]:runs$end[i]])
      }, numeric(1L))
    }
    return(new_hilo(lower, upper, level))
  }

  p <- c(seq(0.5 / n, 1 - 0.5 / n, length.out = n), 0.5)
  x <- sort(unique(as.double(quantile(dist, p)[[1L]])))
  if (!length(x)) return(new_hilo(NA_real_, NA_real_, level))
  # All of the quantiles of a point mass are its point
  if (length(x) == 1L) return(new_hilo(x, x, level))
  y <- density(dist, x, log = TRUE)[[1L]]
  # Gaps in the support are between the quantiles
  mid <- x[-1L] - diff(x) / 2
  pts <- c(x, mid)
  pts_y <- c(y, density(dist, c(mid, mid[1L]), log = TRUE)[[1L]][seq_along(mid)])
  o <- which(!duplicated(pts))
  o <- o[order(pts[o])]
  pts <- pts[o]
  pts_y <- pts_y[o]
  lim <- as.double(quantile(dist, c(0, 1))[[1L]])
  int <- NULL
  # The quantiles are equally likely, so several are tied only if the density is flat
  if (is.finite(threshold) && mean(abs(y - threshold) < 1e-6, na.rm = TRUE) > 0.005) {
    int <- hdr_trim_ties(
      dist, level / 100,
      inner = hdr_limits(dist, threshold + 1e-6, pts, pts_y, lim),
      outer = hdr_limits(dist, threshold - 1e-6, pts, pts_y, lim)
    )
  }
  if (is.null(int)) int <- hdr_limits(dist, threshold - 1e-10, pts, pts_y, lim)
  # A region smaller than the distance between the quantiles
  if (!length(int$lower)) {
    mode <- x[which.max(y)]
    int <- hdr_limits(dist, threshold - 1e-10, pts, pts_y, lim, inside = mode)
  }

  if (length(int$lower) > 1L) {
    level <- pmin(pmax(100 * hdr_mass(dist, int$lower, int$upper), 0), 100)
  }
  new_hilo(int$lower, int$upper, level)
}

# The limits of each interval of `dist` with a log density of at least `threshold`,
# searching from the points `x` with log densities `y`. Points equal to `inside` are
# always included.
hdr_limits <- function(dist, threshold, x, y, lim, inside = NULL) {
  above <- function(y) !is.na(y) & y > -Inf & y >= threshold
  f <- function(at) above(density(dist, c(at, at[1L]), log = TRUE)[[1L]][seq_along(at)])
  is_in <- above(y) | x %in% inside
  whole <- threshold == -Inf && !anyNA(lim)
  if (!whole) {
    new <- setdiff(hdr_extend(x, lim, f), x)
    if (length(new)) {
      o <- order(c(x, new))
      is_in <- c(is_in, f(new))[o]
      x <- c(x, new)[o]
    }
  }
  runs <- hdr_runs(is_in, x)

  # Limits are between the first point outside and last point inside
  lower <- x[runs$start]
  upper <- x[runs$end]
  # The whole support ends at its limits, where the density can round to 0
  if (whole) {
    lower[1L] <- lim[1L]
    upper[length(upper)] <- lim[2L]
  }
  i <- runs$start > 1L
  lower[i] <- hdr_bisect(lower[i], x[runs$start[i] - 1L], f)
  i <- runs$end < length(x)
  upper[i] <- hdr_bisect(upper[i], x[runs$end[i] + 1L], f)
  list(lower = lower, upper = upper)
}

# The probability in each interval of a continuous `dist`
hdr_mass <- function(dist, lower, upper) {
  if (!length(lower)) return(numeric())
  mass <- point_mass(rep(dist, length(lower)), lower)
  mass[is.na(mass)] <- 0
  cdf(dist, upper)[[1L]] - cdf(dist, lower)[[1L]] + mass
}

# Trim the equally dense parts of `outer` which aren't in `inner`, to give
# intervals with probability `p`. `NULL` if this isn't possible.
hdr_trim_ties <- function(dist, p, inner, outer) {
  total <- sum(hdr_mass(dist, inner$lower, inner$upper))
  excess <- sum(hdr_mass(dist, outer$lower, outer$upper)) - total
  keep <- (p - total) / excess
  if (is.na(keep) || keep <= 0 || keep >= 1) return(NULL)

  lower <- inner$lower
  upper <- inner$upper
  for (i in seq_along(outer$lower)) {
    a <- outer$lower[i]
    b <- outer$upper[i]
    within <- inner$lower >= a & inner$upper <= b
    # The flat parts are between the denser parts
    from <- c(a, inner$upper[within])
    to <- c(inner$lower[within], b)
    for (j in which(to > from)) {
      cum <- cdf(dist, c(from[j], to[j]))[[1L]]
      width <- keep * diff(cum)
      denser <- c(j > 1L, j < length(from))
      # Keep the points beside denser parts, or the centre if there are none
      prob <- if (all(denser)) {
        c(cum[1L] + width / 2, cum[2L] - width / 2)
      } else if (denser[1L]) {
        cum[1L] + width
      } else if (denser[2L]) {
        cum[2L] - width
      } else {
        mean(cum) + c(-1, 1) * width / 2
      }
      at <- pmin(pmax(as.double(quantile(dist, prob)[[1L]]), from[j]), to[j])
      if (any(denser)) {
        lower <- c(lower, if (denser[1L]) from[j], if (denser[2L]) at[length(at)])
        upper <- c(upper, if (denser[1L]) at[1L], if (denser[2L]) to[j])
      } else {
        lower <- c(lower, at[1L])
        upper <- c(upper, at[2L])
      }
    }
  }

  # Join the kept points to the denser parts
  o <- order(lower, upper)
  lower <- lower[o]
  upper <- upper[o]
  start <- c(TRUE, lower[-1L] > cummax(upper)[-length(upper)])
  list(lower = lower[start], upper = as.double(tapply(upper, cumsum(start), max)))
}

# The first and last positions of each run of `TRUE`
hdr_runs <- function(inside, x) {
  runs <- rle(inside)
  end <- cumsum(runs$lengths)
  start <- end - runs$lengths + 1L
  list(start = start[runs$values], end = end[runs$values])
}

# Extend the points `x` to the limits `lim`, or outside the region if infinite
hdr_extend <- function(x, lim, f) {
  width <- x[length(x)] - x[1L]
  for (side in 1:2) {
    edge <- if (side == 1L) x[1L] else x[length(x)]
    end <- lim[side]
    if (is.na(end)) next
    if (is.infinite(end)) {
      steps <- edge + sign(end) * width * 2^(0:50)
      out <- which(!f(c(edge, steps)))
      end <- if (length(out)) c(edge, steps)[seq_len(out[1L])] else c(edge, steps, end)
    }
    x <- sort(unique(c(x, end)))
  }
  x
}

# Search between points `inside` and `outside` of the region, by dividing each range
# into 16 with the points evaluated together
hdr_bisect <- function(inside, outside, f) {
  n <- length(inside)
  if (!n) return(inside)
  for (i in seq_len(13L)) {
    mid <- rep(inside, each = 15L) + rep(outside - inside, each = 15L) * (1:15 / 16)
    if (all(mid == rep(inside, each = 15L) | mid == rep(outside, each = 15L))) break
    # The first point outside of the region in each range
    is_out <- rbind(matrix(!f(mid), nrow = 15L), TRUE)
    k <- max.col(t(is_out), ties.method = "first")
    points <- rbind(inside, matrix(mid, nrow = 15L), outside)
    inside <- points[cbind(k, seq_len(n))]
    outside <- points[cbind(k + 1L, seq_len(n))]
  }
  inside
}

# The base distribution of identity transformations (used widely in ggdist)
hdr_unwrap <- function(x) {
  while (inherits(x, "dist_transformed") && is_identity(x[["transform"]][[1L]])) {
    x <- dist_elem(x[["dist"]], 1L)
  }
  x
}

# Whether a raw distribution is from a continuous family known to have one mode
is_unimodal <- function(x) {
  isTRUE(switch(class(x)[1L],
    dist_normal = , dist_student_t = , dist_cauchy = , dist_logistic = ,
    dist_laplace = , dist_uniform = , dist_exponential = , dist_gamma = ,
    dist_inverse_gamma = , dist_inverse_exponential = , dist_inverse_gaussian = ,
    dist_lognormal = , dist_weibull = , dist_pareto = , dist_burr = ,
    dist_gumbel = , dist_gev = TRUE,
    dist_beta = pmax(x[["shape1"]], x[["shape2"]]) >= 1,
    dist_chisq = x[["ncp"]] == 0,
    dist_f = is.null(x[["ncp"]]),
    dist_gpd = x[["shape"]] > -1,
    dist_truncated = is_unimodal(dist_elem(x[["dist"]], 1L)),
    FALSE
  ))
}

# The shortest interval with probability `p` of a unimodal `dist`, which has equal
# densities at both limits or starts at the limit of a monotonic density. `NULL` if
# it can't be found, such as when a limit is too far in the tail.
hdr_unimodal <- function(dist, p) {
  if (is.na(p) || p <= 0 || p >= 1) return(NULL)
  # The limits and their log densities, for lower tail probabilities `a`
  at <- function(a) {
    x <- as.double(quantile(dist, c(a, a + p))[[1L]])
    y <- density(dist, x, log = TRUE)[[1L]]
    i <- seq_along(a)
    list(lower = x[i], upper = x[-i], y_lower = y[i], y_upper = y[-i], diff = y[i] - y[-i])
  }
  result <- function(x, i) {
    y <- c(x$y_lower[i], x$y_upper[i])
    out <- list(lower = x$lower[i], upper = x$upper[i], log_threshold = min(y))
    if (all(is.finite(unlist(out)))) out
  }

  # The central interval of symmetric distributions, and the ends
  end <- (1 - p) * 1e-12
  a <- c((1 - p) / 2, end, 1 - p - end, 0, 1 - p)
  x <- at(a)
  if (anyNA(x$diff[1:3])) return(NULL)
  if (abs(x$diff[1L]) < 1e-10) return(result(x, 1L))
  # Decreasing and increasing densities
  if (x$diff[2L] >= 0) {
    if (!isTRUE(x$diff[4L] >= 0)) return(NULL)
    return(list(lower = x$lower[4L], upper = x$upper[4L], log_threshold = x$y_upper[4L]))
  }
  if (x$diff[3L] <= 0) {
    if (!isTRUE(x$diff[5L] <= 0)) return(NULL)
    return(list(lower = x$lower[5L], upper = x$upper[5L], log_threshold = x$y_lower[5L]))
  }

  # Divide the range containing the change in sign, then interpolate
  lim <- if (x$diff[1L] < 0) a[c(1L, 3L)] else a[c(2L, 1L)]
  for (i in seq_len(12L)) {
    a <- seq(lim[1L], lim[2L], length.out = 33L)
    x <- at(a)
    if (anyNA(x$diff)) return(NULL)
    k <- which(x$diff >= 0)[1L]
    if (is.na(k) || k == 1L) return(NULL)
    lim <- a[c(k - 1L, k)]
    if (diff(lim) <= 1e-6 * min(lim[1L], 1 - p - lim[2L])) break
  }
  g <- x$diff[c(k - 1L, k)]
  a <- if (all(is.finite(g))) lim[1L] - g[1L] * diff(lim) / diff(g) else lim[2L]
  result(at(a), 1L)
}
