# The probability P(X = at) of each distribution in `x` at `at`, paired by position.
#
# This is the probability of the known point masses at `at`, such as the values of a
# sample, and the point masses there of the distributions that remain (see
# `point_mass_parts()`). Methods for families are given what remains, and only need
# to be added if the default isn't suitable.
point_mass_at <- function(x, at, ...) {
  UseMethod("point_mass_at")
}

#' @export
point_mass_at.distribution <- function(x, at, ...) {
  args <- vctrs::vec_recycle_common(x = x, at = at)
  at <- args$at
  parts <- point_mass_parts(args$x, detect = FALSE)
  # Missing draws of a sample aren't at any value
  p <- ifelse(is.na(parts$p) | (parts$x == at[parts$id]) %in% TRUE, parts$p, 0)
  rest <- dist_paired(point_mass_at, parts$rest, at = at[parts$rest_id], .ptype = double())
  out <- sum_by(c(p, parts$rest_p * rest), c(parts$id, parts$rest_id), length(at))
  out[is.na(at)] <- NA_real_
  out
}

# The size of the jump in the c.d.f. at `at`, or the density for distributions on the
# integers. The jump keeps its probability in a much wider interval, unlike the
# probability of a continuous distribution.
#' @export
point_mass_at.dist_default <- function(x, at, ...) {
  dist <- wrap_dist(list(x))
  at <- vec_recycle(at, vec_size(x))
  out <- ifelse(is.na(at), NA_real_, 0)
  int <- which(lattice_integer(at))
  if (length(int)) {
    # A distribution is often repeated, for its mass at several values
    id <- as.vector(vec_group_id(vec_slice(x, int)))
    int <- int[is_lattice(dist[int[!duplicated(id)]])[id]]
    out[int] <- dist_paired(density, dist[int], at = round(at[int]), .ptype = double())
  }

  i <- setdiff(which(is.finite(at)), int)
  scale <- pmax(abs(at), 1)
  jump <- function(i, below, above) {
    upper <- dist_paired(cdf, dist[i], q = at[i] + above * scale[i], .ptype = double())
    lower <- dist_paired(cdf, dist[i], q = at[i] - below * scale[i], .ptype = double())
    # The c.d.f. can be undefined below the support
    ifelse(upper == 0, 0, upper - lower)
  }
  p <- jump(i, 1e-10, 0)
  p[which(p <= 1e-8)] <- 0
  use <- which(p > 0)
  p[use[which(p[use] <= 0.9 * jump(i[use], 4e-7, 4e-7))]] <- 0
  out[i] <- p
  out
}

# Which values of `at` are integers? As in R's discrete p-functions (such as
# `ppois()`), these include values within 1e-7 (relative) of an integer.
lattice_integer <- function(at) {
  is.finite(at) & abs(at - round(at)) < 1e-7 * pmax(1, abs(at))
}

# Split univariate distributions into their point masses, and the parts that remain.
# This gives a list of:
# * `x`, the location of each point mass, with probability `p` in distribution `id`.
#   These are `NA` if a distribution has point masses which can't be found.
# * `rest`, distributions without point masses (or on the integers), with
#   probability `rest_p` in distribution `rest_id`.
# * `n`, the number of draws of each distribution that is a sample, or `NA`. The
#   variance of these has a divisor of n - 1, and their density is smoothed.
# * `whole`, whether each distribution is unchanged, as the only part of `rest`.
#
# The point masses of families without a method are found from their c.d.f., which
# is slow. If not `detect`, they are left in `rest`.
#
# Methods for families only need to be added if this isn't suitable. They give `NULL`
# if none of the distributions are split.
point_mass_parts <- function(x, detect = TRUE) {
  UseMethod("point_mass_parts")
}

#' @export
point_mass_parts.distribution <- function(x, detect = TRUE) {
  row <- as.vector(vecvec:::vv_index(x))
  size <- vapply(x@x, vec_size, integer(1L))
  slot <- rep(seq_along(size), size)[row]
  first <- cumsum(size) - size
  at <- lapply(seq_along(size), function(s) which(slot == s))
  parts <- lapply(seq_along(size), function(s) {
    if (!length(at[[s]])) return(NULL)
    split <- point_mass_parts(vec_slice(x@x[[s]], row[at[[s]]] - first[s]), detect)
    if (!is.null(split)) parts_scale(split, at[[s]])
  })
  is_split <- !vapply(parts, is.null, logical(1L))

  # Missing distributions and those of other families aren't split
  whole <- which(!slot %in% which(is_split))
  n <- length(whole)
  parts <- c(parts[is_split], if (n || !any(is_split)) list(list(
    id = integer(), x = numeric(), p = numeric(),
    rest = x[whole], rest_id = whole, rest_p = rep(1, n),
    n = rep(NA_integer_, n), whole = rep(TRUE, n)
  )))
  out <- parts_bind(parts)
  # The results for each distribution are in the order of the slots
  o <- order(c(unlist(at[is_split]), whole))
  out$n <- out$n[o]
  out$whole <- out$whole[o]
  out
}

# The parts of distributions that have probability `p` in the distributions `id`
parts_scale <- function(parts, id, p = rep(1, length(id))) {
  parts$p <- parts$p * p[parts$id]
  parts$id <- id[parts$id]
  parts$rest_p <- parts$rest_p * p[parts$rest_id]
  parts$rest_id <- id[parts$rest_id]
  parts
}

parts_bind <- function(parts) {
  if (length(parts) == 1L) return(parts[[1L]])
  fields <- setdiff(names(parts[[1L]]), "rest")
  out <- lapply(stats::setNames(fields, fields), function(f) unlist(lapply(parts, `[[`, f)))
  rest <- Filter(length, lapply(parts, `[[`, "rest"))
  out$rest <- if (length(rest)) class_distribution(rest) else parts[[1L]]$rest
  out
}

# Replace the parts `rest[i]`, which are on the integers, with a point mass at each
# integer. These are `NA` if there are too many.
parts_enumerate <- function(parts, i) {
  if (!length(i)) return(parts)
  x <- lapply(i, function(j) lattice_points(dist_elem(parts$rest, j)) %||% NA_real_)
  p <- Map(function(j, x) parts$rest_p[j] * density(parts$rest[j], x)[[1L]], i, x)
  id <- parts$rest_id[i]
  parts$id <- c(parts$id, rep(id, lengths(x)))
  parts$x <- c(parts$x, as.double(unlist(x)))
  parts$p <- c(parts$p, as.double(unlist(p)))
  parts[c("rest", "rest_id", "rest_p")] <- lapply(parts[c("rest", "rest_id", "rest_p")], `[`, -i)
  parts$whole[id] <- FALSE
  parts
}

# Remove parts without probability, and mark the `n` distributions as split
parts_drop_empty <- function(parts, n) {
  use <- which(is.na(parts$p) | parts$p > 0)
  parts[c("id", "x", "p")] <- lapply(parts[c("id", "x", "p")], `[`, use)
  use <- which(is.na(parts$rest_p) | parts$rest_p > 0)
  parts[c("rest", "rest_id", "rest_p")] <- lapply(parts[c("rest", "rest_id", "rest_p")], `[`, use)
  parts$n <- rep(NA_integer_, n)
  parts$whole <- rep(FALSE, n)
  parts
}

#' @export
point_mass_parts.dist_default <- function(x, detect = TRUE) {
  if (!detect || !vec_size(x)) return(NULL)
  # Those on the integers don't need to be split
  i <- which(!is_lattice(wrap_dist(list(x))))
  if (!length(i)) return(NULL)
  found <- point_mass_search(vec_slice(x, i))
  found$id <- i[found$id]
  if (nrow(found)) point_mass_remove(x, found)
}

# Split the point masses `found` (a data frame of `id`, `x` and `p`) from `x`
point_mass_remove <- function(x, found) {
  n <- vec_size(x)
  x <- wrap_dist(list(x))
  found <- found[order(found$id, found$x), ]
  i <- unique(found$id)
  total <- sum_by(found$p, found$id, n)[i]
  dist <- x[found$id]
  above <- dist_paired(cdf, dist, q = found$x, tail = "upper")
  below <- pmax(dist_paired(cdf, dist, q = found$x) - found$p, 0)
  by_dist <- function(v) unname(split(v, factor(found$id, i)))
  rest <- new_dist(
    dist = x[i], x = by_dist(found$x), p = by_dist(found$p),
    below = by_dist(below), above = by_dist(above), total = total, class = "dist_remainder"
  )

  # Point masses are left if there were too many to find
  use <- which(total < 1 - 1e-12)
  left <- if (length(use)) use[unique(point_mass_search(dist_record(rest[use]))$id)]
  found[found$id %in% i[left], c("x", "p")] <- NA_real_

  keep <- !seq_len(n) %in% i
  list(
    id = found$id, x = found$x, p = found$p,
    rest = class_distribution(Filter(length, list(x[keep], rest[use]))),
    rest_id = c(which(keep), i[use]), rest_p = c(rep(1, sum(keep)), 1 - total[use]),
    n = rep(NA_integer_, n), whole = keep
  )
}

# The point masses of a sample are its draws
#' @export
point_mass_parts.dist_sample <- function(x, detect = TRUE) {
  draws <- x[["x"]]
  if (length(dim(draws)) != 2L) return(NULL)
  n <- nrow(draws)
  m <- ncol(draws)
  list(
    id = rep(seq_len(n), m), x = as.double(draws), p = rep(1 / rowSums(!is.na(draws)), m),
    rest = dist_missing(0L), rest_id = integer(), rest_p = numeric(),
    n = rep(m, n), whole = rep(FALSE, n)
  )
}

#' @export
point_mass_parts.dist_degenerate <- function(x, detect = TRUE) {
  if (!is.numeric(x[["x"]])) return(NULL)
  n <- vec_size(x)
  list(
    id = seq_len(n), x = as.double(x[["x"]]), p = rep(1, n),
    rest = dist_missing(0L), rest_id = integer(), rest_p = numeric(),
    n = rep(NA_integer_, n), whole = rep(FALSE, n)
  )
}

#' @export
point_mass_parts.dist_inflated <- function(x, detect = TRUE) {
  n <- vec_size(x)
  if (!is.numeric(x[["x"]]) || dist_is_multivariate(x)) return(NULL)
  out <- parts_scale(point_mass_parts(x[["dist"]], detect), seq_len(n), 1 - x[["p"]])
  out$id <- c(out$id, seq_len(n))
  out$x <- c(out$x, x[["x"]])
  out$p <- c(out$p, x[["p"]])
  parts_drop_empty(out, n)
}

#' @export
point_mass_parts.dist_mixture <- function(x, detect = TRUE) {
  if (mixture_n_variates(x) > 1L) return(NULL)
  parts <- mixture_parts(x)
  parts_drop_empty(parts_scale(point_mass_parts(parts$flat, detect), parts$idx, parts$w), parts$n)
}

# The parts within the bounds, relative to their total probability
#' @export
point_mass_parts.dist_truncated <- function(x, detect = TRUE) {
  if (dist_is_multivariate(x)) return(NULL)
  inner <- point_mass_parts(x[["dist"]], detect)
  i <- which(!inner$whole)
  if (!length(i)) return(NULL)
  n <- vec_size(x)
  lower <- x[["lower"]]
  upper <- x[["upper"]]

  use <- which(inner$rest_id %in% i)
  rest <- inner$rest[use]
  id <- inner$rest_id[use]
  p <- numeric()
  if (length(use)) {
    rest <- dist_truncated(rest, lower[id], upper[id])
    p <- inner$rest_p[use] * truncated_probs(dist_record(rest), is_lattice(inner$rest[use]))$mass
  }
  inside <- is.na(inner$x) | (inner$x >= lower[inner$id] & inner$x <= upper[inner$id])
  parts <- parts_drop_empty(list(
    id = inner$id[inside], x = inner$x[inside], p = inner$p[inside],
    rest = rest, rest_id = id, rest_p = p
  ), n)
  total <- sum_by(c(parts$p, parts$rest_p), c(parts$id, parts$rest_id), n)
  # These are unknown if the probability within the bounds is too small
  none <- i[which(total[i] == 0)]
  parts$p <- c(parts$p / total[parts$id], rep(NA_real_, length(none)))
  parts$x <- c(parts$x, rep(NA_real_, length(none)))
  parts$id <- c(parts$id, none)
  parts$rest_p <- parts$rest_p / total[parts$rest_id]
  parts$n <- ifelse(is.na(inner$n), NA_integer_, tabulate(parts$id, n))

  parts$whole <- inner$whole
  parts$rest <- class_distribution(Filter(length, list(wrap_dist(list(x))[parts$whole], parts$rest)))
  parts$rest_id <- c(which(parts$whole), parts$rest_id)
  parts$rest_p <- c(rep(1, sum(parts$whole)), parts$rest_p)
  parts
}

# The parts are transformed if the transformations are strictly monotonic, as others
# can have more point masses
#' @export
point_mass_parts.dist_transformed <- function(x, detect = TRUE) {
  if (!detect || dist_is_multivariate(x)) return(NULL)
  dir <- transformed_by_group(x, function(dist, tf, inv, idx) {
    if (is.null(inv)) rep(0L, length(dist)) else transformed_dir(tf, dist, inv = inv)
  })
  if (!all(dir %in% c(-1L, 1L))) return(NextMethod())
  tf <- x[["transform"]]
  parts <- point_mass_parts(x[["dist"]])
  transformed <- function(i) {
    id <- parts$rest_id[i]
    new_dist(dist = parts$rest[i], transform = tf[id], inverse = x[["inverse"]][id], class = "dist_transformed")
  }
  i <- which(is_lattice(parts$rest))
  parts <- parts_enumerate(parts, i[!is_lattice(transformed(i))])
  if (all(parts$whole)) return(NULL)
  for (j in split(seq_along(parts$x), fn_group_id(tf)[parts$id])) {
    parts$x[j] <- as.double(tf[[parts$id[j[1L]]]](parts$x[j]))
  }
  parts$rest <- transformed(seq_along(parts$rest))
  parts
}

# The point masses of a sum are the sums of those of its terms. They are `NA` if those
# of a term can't be found.
#' @export
point_mass_parts.dist_convolved <- function(x, detect = TRUE) {
  if (!detect) return(NULL)
  points <- lapply(x[["dist"]], function(dists) {
    if (!all(convolve_support(dists)$lattice)) convolve_points(dists)
  })
  y <- lapply(points, `[[`, "y")
  found <- vctrs::new_data_frame(list(
    id = rep(seq_along(y), lengths(y)), x = as.double(unlist(y)),
    p = as.double(unlist(lapply(points, `[[`, "mass")))
  ))
  if (nrow(found)) point_mass_remove(x, found)
}

#' @export
point_mass_parts.dist_tweedie <- function(x, detect = TRUE) {
  n <- vec_size(x)
  if (!detect) return(NULL)
  found <- vctrs::new_data_frame(list(id = seq_len(n), x = numeric(n), p = cdf(x, 0)))
  found <- found[which(found$p > 0), ]
  if (nrow(found)) point_mass_remove(x, found)
}

#' @export
point_mass_parts.dist_remainder <- function(x, detect = TRUE) NULL

# The mean or variance (`stat`) of distributions from their parts, where the point
# masses have moved to `y`. `rest(stat)` gives the statistic of each of the others.
parts_moments <- function(parts, y, rest, stat) {
  n <- length(parts$n)
  id <- c(parts$id, parts$rest_id)
  p <- c(parts$p, parts$rest_p)
  known <- length(parts$rest_id) > 0L
  m <- c(y, if (known) rest("mean"))
  out <- sum_by(p * m, id, n)
  if (stat == "variance") {
    mu <- out
    v <- c(0 * y, if (known) rest("variance"))
    out <- sum_by(p * (v + (m - mu[id])^2), id, n)
    out[!is.finite(mu)] <- NA_real_
    draws <- which(!is.na(parts$n))
    out[draws] <- out[draws] * parts$n[draws] / (parts$n[draws] - 1)
  }
  # Parts which diverge in opposite directions are undefined
  out[is.nan(out)] <- NA_real_
  out
}

# ------------------------------------------------------------------------------
# Distributions without their point masses
# ------------------------------------------------------------------------------

# A field of `dist_remainder` for each point mass, as a matrix with a row for each
# distribution
remainder_matrix <- function(x, name) {
  v <- field(x, name)
  out <- matrix(NA_real_, length(v), max(lengths(v), 0L))
  out[cbind(rep(seq_along(v), lengths(v)), sequence(lengths(v)))] <- unlist(v)
  out
}

#' @export
format.dist_remainder <- function(x, ...) format(x[["dist"]], ...)

#' @export
support.dist_remainder <- function(x, ...) support(x[["dist"]])

#' @export
cdf.dist_remainder <- function(x, q, ..., tail = "lower") {
  at <- remainder_matrix(x, "x")
  inside <- if (tail == "lower") at <= q else at > q
  p <- dist_paired(cdf, x[["dist"]], q = q, ..., tail = tail)
  p <- p - rowSums(remainder_matrix(x, "p") * inside, na.rm = TRUE)
  pmin(pmax(p / (1 - x[["total"]]), 0), 1)
}

# The point masses are flat parts of the quantile function, which are skipped
#' @export
quantile.dist_remainder <- function(x, p, ..., tail = "lower") {
  mass <- remainder_matrix(x, "p")
  start <- remainder_matrix(x, if (tail == "lower") "below" else "above")
  p <- vec_recycle(p, vec_size(x)) * (1 - x[["total"]])
  for (k in if (tail == "lower") seq_len(ncol(mass)) else rev(seq_len(ncol(mass)))) {
    after <- which(p > start[, k])
    p[after] <- p[after] + mass[after, k]
  }
  dist_paired(quantile, x[["dist"]], p = pmin(p, 1), ..., tail = tail)
}

#' @export
density.dist_remainder <- function(x, at, ...) {
  at <- vec_recycle(at, vec_size(x))
  # The density at a point mass is that of the values just above it
  on <- which(rowSums(remainder_matrix(x, "x") == at, na.rm = TRUE) > 0)
  at[on] <- at[on] + 1e-8 * pmax(abs(at[on]), 1)
  dist_paired(density, x[["dist"]], at = at, ...) / (1 - x[["total"]])
}

# ------------------------------------------------------------------------------
# Finding point masses
# ------------------------------------------------------------------------------

# The point masses of distributions `x` of a family, as a data frame of the location
# `x` and probability `p` of each in distribution `id`.
#
# Point masses are found by repeatedly halving the cells between quantiles in which
# the c.d.f. isn't smooth (it has large 5th differences). A cell with a point mass
# keeps its probability however narrow it is. Those of less than `tol` aren't found,
# as a c.d.f. that is computed numerically can have jumps of up to this size.
point_mass_search <- function(x, tol = 1e-4) {
  n <- vec_size(x)
  none <- vctrs::new_data_frame(list(id = integer(), x = numeric(), p = numeric()))
  z <- -4:4
  m <- length(z)
  q <- tryCatch(suppressWarnings(
    quantile(vec_slice(x, rep(seq_len(n), each = m)), rep(stats::pnorm(z), n))
  ), error = function(e) NULL)
  # Not found for multivariate distributions, or those without quantiles
  if (length(q) != m * n) return(none)
  q <- matrix(as.double(q), m)
  # Look beyond the outer quantiles, as they could be at a point mass
  beyond <- pmax(q[m, ] - q[1L, ], 1e-6 * pmax(abs(q[1L, ]), 1))
  q <- rbind(q[1L, ] - beyond, q, q[m, ] + beyond)

  # The cells of distributions `id`, with a row of 9 points `at` for each
  id <- rep(seq_len(n), each = m + 1L)
  lower <- as.vector(q[-(m + 2L), ])
  upper <- as.vector(q[-1L, ])
  use <- which(upper > lower)
  if (!length(use)) return(none)
  id <- id[use]
  at <- cbind(lower[use] + outer(upper[use] - lower[use], 0:7 / 8), upper[use])
  p <- function(at) {
    out <- tryCatch(
      suppressWarnings(cdf(vec_slice(x, rep(id, ncol(at))), as.vector(at))),
      error = function(e) NA_real_
    )
    matrix(out, nrow(at), ncol(at))
  }
  y <- p(at)
  # Narrow enough for `point_mass_at()` to include the jump
  while (any(at[, 9L] - at[, 1L] > 1e-11 * pmax(abs(at[, 9L]), 1))) {
    rough <- do.call(pmax, as.data.frame(abs(y %*% t(diff(diag(9), differences = 5L)))))
    use <- which(rough > tol & rowSums(y[, -1L, drop = FALSE] - y[, -9L, drop = FALSE] > tol) > 0)
    # At most 8 cells for each distribution
    use <- use[order(id[use], -rough[use])]
    use <- use[sequence(tabulate(id[use], n)) <= 8L]
    if (!length(use)) return(none)
    id <- id[use]
    at <- at[use, , drop = FALSE]
    mid <- at[, -9L, drop = FALSE] / 2 + at[, -1L, drop = FALSE] / 2
    o <- order(c(1:9, 1:8 + 0.5))
    at <- cbind(at, mid)[, o, drop = FALSE]
    y <- cbind(y[use, , drop = FALSE], p(mid))[, o, drop = FALSE]
    at <- rbind(at[, 1:9], at[, 9:17])
    y <- rbind(y[, 1:9], y[, 9:17])
    id <- rep(id, 2L)
  }
  mass <- y[, 9L] - y[, 1L]
  use <- which(mass > tol)
  if (!length(use)) return(none)

  # The quantile function gives the exact location, if it isn't approximate
  id <- id[use]
  loc <- at[use, 9L]
  q <- suppressWarnings(as.double(quantile(vec_slice(x, id), y[use, 1L] + mass[use] / 2)))
  near <- which(abs(q - loc) <= 1e-10 * pmax(abs(loc), 1))
  loc[near] <- q[near]
  p <- point_mass_at(wrap_dist(list(vec_slice(x, id))), loc)
  found <- vctrs::new_data_frame(list(id = id, x = loc, p = p))
  found <- found[which(p > tol), ]
  found[!duplicated(found[c("id", "x")]), ]
}
