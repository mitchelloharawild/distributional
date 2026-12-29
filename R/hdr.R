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
  raw <- dist_elem(dist, 1L)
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
  pts <- sort(unique(c(x, x[-1L] - diff(x) / 2)))
  lim <- as.double(quantile(dist, c(0, 1))[[1L]])
  int <- NULL
  # The quantiles are equally likely, so several are tied only if the density is flat
  if (is.finite(threshold) && mean(abs(y - threshold) < 1e-6, na.rm = TRUE) > 0.005) {
    int <- hdr_trim_ties(
      dist, level / 100,
      inner = hdr_limits(dist, threshold + 1e-6, pts, lim),
      outer = hdr_limits(dist, threshold - 1e-6, pts, lim)
    )
  }
  if (is.null(int)) int <- hdr_limits(dist, threshold - 1e-10, pts, lim)
  # A region smaller than the distance between the quantiles
  if (!length(int$lower)) {
    mode <- x[which.max(y)]
    int <- hdr_limits(dist, threshold - 1e-10, sort(c(pts, mode)), lim, inside = mode)
  }

  if (length(int$lower) > 1L) {
    level <- pmin(pmax(100 * hdr_mass(dist, int$lower, int$upper), 0), 100)
  }
  new_hilo(int$lower, int$upper, level)
}

# The limits of each interval of `dist` with a log density of at least `threshold`,
# searching from the points `x`. Points equal to `inside` are always included.
hdr_limits <- function(dist, threshold, x, lim, inside = NULL) {
  f <- function(at) {
    y <- density(dist, c(at, at[1L]), log = TRUE)[[1L]][seq_along(at)]
    !is.na(y) & y > -Inf & y >= threshold
  }
  whole <- threshold == -Inf && !anyNA(lim)
  if (!whole) x <- hdr_extend(x, lim, f)
  runs <- hdr_runs(f(x) | x %in% inside, x)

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

# Bisect between points `inside` and `outside` of the region
hdr_bisect <- function(inside, outside, f) {
  if (!length(inside)) return(inside)
  for (i in seq_len(50L)) {
    mid <- inside + (outside - inside) / 2
    if (all(mid == inside | mid == outside)) break
    is_in <- f(mid)
    inside[is_in] <- mid[is_in]
    outside[!is_in] <- mid[!is_in]
  }
  inside
}
