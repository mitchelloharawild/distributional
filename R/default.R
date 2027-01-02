# These defaults are inherently per-distribution numerical methods. When they
# are used by a vectorised (ported) family with more than one element sharing
# the call, they loop over `vec_slice(x, i)`, pairing `vec_slice()` of the
# broadcast argument (size `n` or 1) with each element.
default_arg_slice <- function(arg, i) {
  if (vctrs::vec_size(arg) == 1L) arg else vctrs::vec_slice(arg, i)
}

# Combine per-element results into a vector, or a matrix with one row each.
default_bind <- function(res) {
  if (any(vapply(res, is.matrix, logical(1L)))) {
    do.call(rbind, res)
  } else {
    unlist(res)
  }
}

# Call `.f(x_i, arg_i, ...)` for each distribution `x_i` of `x` (as a size 1
# `distribution` vector slice), where `arg_i` is the argument paired with it by
# position (`arg` is omitted if `.f` doesn't take one), and combine the results
# with `.combine()`, which takes the list of results.
per_dist <- function(x, .f, arg, ..., .combine = default_bind) {
  has_arg <- !missing(arg)
  res <- lapply(vctrs::vec_seq_along(x), function(i) {
    if (!has_arg) {
      .f(vctrs::vec_slice(x, i), ...)
    } else {
      .f(vctrs::vec_slice(x, i), default_arg_slice(arg, i), ...)
    }
  })
  .combine(res)
}
bind_c <- function(res) vctrs::vec_c(!!!res)
# Univariate results are a vector; multivariate ones a list of matrices
bind_covariance <- function(res) {
  if (any(vapply(res, is.matrix, logical(1L)))) res else unlist(res)
}

#' @export
density.dist_default <- function(x, ...){
  abort(
    sprintf("The distribution class `%s` does not support `density()`",
            class(x)[1])
  )
}

#' @export
log_density.dist_default <- function(x, ...){
  log(density(x, ...))
}

#' @export
quantile.dist_default <- function(x, p, ..., tail = "lower"){
  if(tail == "upper") return(quantile(x, 1 - p, ...))
  if (vctrs::vec_size(x) != 1L) return(per_dist(x, quantile, p, ...))
  if (quantile_from_draws(x)) {
    if (!has_dist_method(x, "generate")) abort_no_dist_method(x, "quantile")
    # Use sample quantiles of random draws
    r <- generate(x, times = 1e5)[[1L]]
    return(stats::quantile(r, p, names = FALSE))
  }

  # Invert the cdf (or the integrated density) by root finding, bracketed by
  # the support limits when they are known.
  known_lims <- has_dist_method(x, "support")
  lims <- if (known_lims) field(support(x), "lim")[[1L]] else c(-Inf, Inf)
  interval <- c(
    if (is.finite(lims[1])) lims[1] else min(-1, lims[2] - 1),
    if (is.finite(lims[2])) lims[2] else max(1, lims[1] + 1)
  )
  vapply(p, function(p) {
    if (is.na(p) || p < 0 || p > 1) return(NA_real_)
    if (p == 0 || p == 1) {
      if (known_lims) return(lims[p + 1])
      integrated <- !has_dist_method(x, "cdf")
      return(cdf_boundary(function(q) {
        if (integrated) cdf_from_density(x, q, refine = TRUE) else cdf(x, q, ...)
      }, p))
    }
    stats::uniroot(
      function(pos) cdf(x, pos, ...) - p,
      interval = interval, extendInt = "upX", tol = 1e-10
    )$root
  }, numeric(1L))
}
#' @export
log_quantile.dist_default <- function(x, p, ...){
  quantile(x, exp(p), ...)
}
#' @export
cdf.dist_default <- function(x, q, times = 1e5, ..., tail = "lower"){
  if(tail == "upper") return(1 - cdf(x, q, times = times, ...))
  if (vctrs::vec_size(x) != 1L) return(per_dist(x, cdf, q, times = times, ...))
  if (is.numeric(q) && !is.matrix(q)) {
    if (has_dist_method(x, "quantile")) return(cdf_from_quantile(x, q, ...))
    if (has_dist_method(x, "density")) return(cdf_from_density(x, q))
  }
  if (!has_dist_method(x, "generate")) abort_no_dist_method(x, "cdf")

  # Use Monte Carlo integration
  r <- generate(x, times = times)[[1L]]
  if(is.list(q)) {
    # Turn into matrix
    q <- do.call(rbind, q)
  }
  if(!is.matrix(r)) {
    return(vapply(q, function(q) mean(r <= q), numeric(1L)))
  }
  out <- numeric(NROW(q))
  for(i in seq_along(out)) {
    out[i] <- mean(apply(sweep(r, 2, q[i,]) < 0, 1, all))
  }
  return(out)
}
#' @export
log_cdf.dist_default <- function(x, q, ...){
  log(cdf(x, q, ...))
}

#' @export
generate.dist_default <- function(x, times, ...){
  if (quantile_from_draws(x)) abort_no_dist_method(x, "generate")
  times <- vctrs::vec_recycle(times, vctrs::vec_size(x))
  # Inverse transform sampling, with each distribution repeated `times` times
  p <- stats::runif(sum(times))
  if (!length(p)) return(rep_len(list(double()), length(times)))
  x_rep <- vctrs::vec_slice(x, rep(vctrs::vec_seq_along(x), times))
  draws <- quantile(x_rep, p, ...)
  if (!is.numeric(draws) || length(draws) != length(p)) {
    abort(sprintf(
      "The distribution class `%s` needs a `generate()` method, as its `quantile()` doesn't give one number for each distribution.",
      class(x)[1]
    ))
  }
  vctrs::vec_chop(draws, sizes = times)
}

# Split each sample into its draws, for distributions with `d` variates. These
# are the values of a univariate sample (whatever its shape), or the rows of a
# multivariate one, which `density()` takes as 1 row matrices.
sample_draws <- function(sample, d) {
  if (d == 1L) return(sample)
  lapply(sample, function(s) {
    if (vctrs::vec_is_empty(s)) return(list())
    if (!is.matrix(s) || ncol(s) != d) {
      abort(sprintf(
        "Each sample of a distribution with %i variates must be a matrix with %i columns and one row for each draw (such as `sample = list(cbind(...))`).",
        d, d
      ))
    }
    lapply(seq_len(nrow(s)), function(j) s[j, , drop = FALSE])
  })
}

# The number of variates may need a random draw, which some distributions don't
# support (such as `dist_wrap()` without an `r` function). Their likelihood only
# needs a density, so they are taken as univariate.
likelihood_dim <- function(x) {
  tryCatch(slot_dim(x), error = function(e) 1L)
}

# Does the class of `x` implement `generic`, other than with the numerical
# fallbacks for dist_default? The fallbacks use this to avoid calling back into
# the method being computed, which would otherwise recurse infinitely.
has_dist_method <- function(x, generic) {
  cls <- class(x)
  cls <- cls[seq_len(match("dist_default", cls, nomatch = length(cls) + 1L) - 1L)]
  for (cl in cls) {
    if (!is.null(utils::getS3method(generic, cl, optional = TRUE))) return(TRUE)
  }
  FALSE
}

# Can quantiles only be estimated from random draws (via `generate()`)?
quantile_from_draws <- function(x) {
  !has_dist_method(x, "quantile") && !has_dist_method(x, "cdf") &&
    !has_dist_method(x, "density")
}

abort_no_dist_method <- function(x, generic) {
  abort(sprintf(
    paste(
      "The distribution class `%s` does not support `%s()`.",
      "Implement at least one of `cdf()`, `quantile()`, `generate()` or",
      "`density()` to compute it numerically."
    ),
    class(x)[1], generic
  ))
}

# Find where `cdf(q)` stops being exactly 0 (`p = 0`) or starts being exactly
# 1 (`p = 1`), which is the lower or upper limit of the support.
cdf_boundary <- function(cdf, p) {
  dir <- if (p == 0) -1 else 1
  inside <- function(q) cdf(q) == p
  # Step away from 0, doubling the step size until the boundary is crossed
  start_inside <- inside(0)
  q_prev <- q <- 0
  step <- 1
  repeat {
    q_prev <- q
    q <- q + step * if (start_inside) -dir else dir
    step <- step * 2
    if (!is.finite(q)) return(if (start_inside) -dir * Inf else dir * Inf)
    if (inside(q) != start_inside) break
  }
  # Bisect the boundary between the last two points
  stats::uniroot(
    function(q) if (inside(q)) dir else -dir,
    interval = sort(c(q_prev, q)), tol = 1e-10
  )$root
}

# The cdf at `q` of one distribution is the largest `p` with `Q(p) <= q`, found
# by bisection (which also holds at the steps of discrete quantile functions)
cdf_from_quantile <- function(x, q, ...) {
  # Methods are called on the record itself, as mapping over points through
  # `distribution` calls dim(), which may recurse into these fallbacks
  lims <- quantile(vctrs::vec_rep(x, 2L), c(0, 1), ...)
  eps <- .Machine$double.eps
  vapply(q, function(q) {
    if (is.na(q)) return(NA_real_)
    if (q < lims[1]) return(0)
    if (q >= lims[2]) return(1)
    above <- function(p) if (quantile(x, p, ...) <= q) -1 else 1
    if (above(eps) > 0) return(0)
    if (above(1 - eps) < 0) return(1)
    stats::uniroot(above, interval = c(eps, 1 - eps), tol = 1e-10)$root
  }, numeric(1L))
}

# The cdf of one distribution by integrating its density from the lower limit
# of the support. This can miss a small part of the density beside a limit that isn't
# known, so `refine` uses short intervals below `q` to find the limits.
cdf_from_density <- function(x, q, refine = FALSE) {
  # As above, the density is evaluated on (copies of) the record itself
  dens <- function(at) density(vctrs::vec_rep(x, length(at)), at)
  lims <- if (has_dist_method(x, "support")) field(support(x), "lim")[[1L]] else c(-Inf, Inf)
  vapply(q, function(q) {
    if (is.na(q)) return(NA_real_)
    if (q <= lims[1]) return(0)
    if (q >= lims[2]) return(1)
    ends <- c(lims[1], if (refine) q - c(1, 1e-3, 1e-6) * max(1, abs(q)), q)
    ends <- unique(pmax(ends, lims[1]))
    min(1, sum(vapply(seq_along(ends)[-1L], function(i) {
      stats::integrate(dens, ends[i - 1L], ends[i])$value
    }, numeric(1L))))
  }, numeric(1L))
}

# `sample` is a list of samples paired with the distributions by position
#' @export
likelihood.dist_default <- function(x, sample, ...){
  sample <- sample_draws(sample, likelihood_dim(x))
  vapply(vctrs::vec_seq_along(x), function(i) {
    prod(vapply(sample[[i]], density, numeric(1L), x = vctrs::vec_slice(x, i)))
  }, numeric(1L))
}

#' @export
log_likelihood.dist_default <- function(x, sample, ...){
  sample <- sample_draws(sample, likelihood_dim(x))
  vapply(vctrs::vec_seq_along(x), function(i) {
    sum(vapply(sample[[i]], log_density, numeric(1L), x = vctrs::vec_slice(x, i)))
  }, numeric(1L))
}

#' @export
parameters.dist_default <- function(x, ...) {
  flds <- vctrs::fields(x)
  cols <- lapply(flds, function(f) {
    col <- vctrs::field(x, f)
    # Array parameters (such as the n x k matrix `mu`) are listed, with the
    # vector or array of each distribution
    if (length(dim(col)) > 1L) col <- lapply(seq_len(nrow(col)), param_slice, x = col)
    col
  })
  names(cols) <- flds
  vctrs::new_data_frame(cols, n = vctrs::vec_size(x))
}

#' @export
family.dist_default <- function(object, recursive = FALSE, ...) {
  fam <- substring(class(object)[1], first = 6)
  if (!recursive) return(rep_len(fam, vctrs::vec_size(object)))

  # The recursive form describes one distribution at a time; loop when this
  # default is used by a vectorised (ported) family with more than one
  # element sharing the call.
  if (vctrs::vec_size(object) != 1L) {
    return(per_dist(object, family, recursive = TRUE, .combine = identity))
  }

  # Identify fields which hold embedded distribution(s), and recurse into
  # them: either a single distribution (e.g. dist_inflated()'s `dist`, stored
  # as a raw record or a `distribution` vector), or a list of distributions
  # (e.g. dist_mixture()'s `dist`).
  flds <- vctrs::fields(object)
  nested <- lapply(flds, function(f) {
    z <- dist_field_get(object, f)
    if (is_distribution(z)) {
      family(z, recursive = TRUE)[[1L]]
    } else if (inherits(z, "dist_default")) {
      family(z, recursive = TRUE)
    } else if (is.list(z) && length(z) && all(vapply(z, inherits, logical(1L), "dist_default"))) {
      unname(lapply(z, family, recursive = TRUE))
    } else {
      NULL
    }
  })
  names(nested) <- flds
  nested <- nested[!vapply(nested, is.null, logical(1L))]

  if (!length(nested)) fam else c(list(family = fam), nested)
}

#' @export
support.dist_default <- function(x, ...) {
  # `quantile()`/`density()` below assume a single distribution (`c(0, 1)` is
  # a *constant* pair of probabilities here, not one-per-element); loop when
  # this default is used by a vectorised (ported) family with more than one
  # element sharing the call.
  if (vctrs::vec_size(x) != 1L) {
    return(per_dist(x, support, ..., .combine = bind_c))
  }
  # `x` is a single raw distribution here, so its methods can't be mapped over
  # several points. Go through `distribution` which maps (one list element).
  dx <- wrap_dist(list(x))
  lims <- quantile(dx, c(0, 1))[[1L]]
  closed <- if(any(is.na(lims))) {
    c(FALSE, FALSE)
  } else {
    # Default to open limits on error
    lim_dens <- tryCatch(
      suppressWarnings(density(dx, lims)[[1L]]),
      error = function(e) c(0,0)
    )
    !near(lim_dens, 0)
  }
  new_support_region(
    # The type of the distribution's values, without changing the random seed
    list(vctrs::vec_init(restore_rng(generate(dx, 1)[[1L]]), n = 0L)),
    list(lims),
    list(closed)
  )
}

#' @export
is_dist_symmetric.dist_default <- function(x, ...){
  if (vctrs::vec_size(x) != 1L) return(per_dist(x, is_dist_symmetric, ...))
  if (dist_is_multivariate(x)) return(NA)
  tryCatch(suppressWarnings({
    pts <- if (is_lattice(x)) lattice_points(x)
    if (length(pts)) {
      # The points and their masses are the same when reversed
      mass <- density(vctrs::vec_rep(x, length(pts)), pts)
      pts <- as.double(pts[mass > 0])
      mass <- mass[mass > 0]
      return(all(abs(mass - rev(mass)) < 1e-10) && diff(range(pts + rev(pts))) < 1e-8)
    }
    # Quantiles in each tail are the same distance from the centre
    p <- c(0.001, 0.01, seq(0.0301, 0.4901, by = 0.02))
    q <- quantile(wrap_dist(list(x)), c(p, 1 - p))[[1L]]
    if (!is.numeric(q)) return(NA)
    q <- matrix(q, ncol = 2L)
    diff(range(rowSums(q))) <= 1e-5 * (q[2L, 2L] - q[2L, 1L])
  }), error = function(e) NA)
}

#' @export
is_dist_unimodal.dist_default <- function(x, ...) rep_len(NA, vctrs::vec_size(x))

#' @export
is_dist_discrete.dist_default <- function(x, ...) {
  out <- tryCatch(
    !vapply(field(support(x), "x"), is.double, logical(1L)),
    error = function(e) rep_len(NA, vctrs::vec_size(x))
  )
  # Continuous families can also have parameters that give a single point
  todo <- which(!out)
  if (length(todo)) {
    point <- is_dist_degenerate(vctrs::vec_slice(x, todo))
    out[todo] <- if (dist_is_multivariate(x)) point %in% TRUE else point
  }
  out
}

#' @export
is_dist_continuous.dist_default <- function(x, ...) !is_dist_discrete(x)

#' @export
is_dist_degenerate.dist_default <- function(x, ...) {
  unknown <- rep_len(NA, vctrs::vec_size(x))
  if (dist_is_multivariate(x)) return(unknown)
  dx <- wrap_dist(list(x))
  tryCatch(suppressWarnings({
    lower <- quantile(dx, .Machine$double.eps)
    upper <- quantile(dx, 1 - .Machine$double.neg.eps)
    if (is.numeric(lower) || is.logical(lower)) lower == upper else unknown
  }), error = function(e) unknown)
}

#' @export
is_dist_multivariate.dist_default <- function(x, ...) {
  (n_variates(x) > 1L) %in% TRUE
}

#' @export
mean.dist_default <- function(x, ...){
  if (vctrs::vec_size(x) != 1L) {
    return(per_dist(x, mean, ...))
  }
  dx <- wrap_dist(list(x))
  x_sup <- support(x)
  dist_type <- field(x_sup, "x")[[1]]
  if (!is.numeric(dist_type)) return(NA_real_)
  if (is.double(dist_type)) {
    if (has_quantile(dx)) return(quantile_moment(dx, "mean"))
    limits <- field(x_sup, "lim")[[1]]
    tryCatch(
      if (has_dist_method(x, "density")) {
        stats::integrate(function(at) density(dx, at)[[1L]] * at, limits[1], limits[2])$value
      } else if (quantile_from_draws(x)) {
        mean(generate(x, times = 1e5)[[1L]])
      } else {
        # Integrate the quantile function, E(X) = int_0^1 Q(u) du
        stats::integrate(function(u) quantile(dx, u)[[1L]], 0, 1)$value
      },
      error = function(e) NA_real_
    )
  } else {
    out <- lattice_moments(x, x_sup)$mean
    if (!is.nan(out)) return(out)
    mean(quantile(dx, stats::ppoints(1000))[[1L]], na.rm = TRUE)
  }
}
#' @export
variance.dist_default <- function(x, ...){
  if (vctrs::vec_size(x) != 1L) {
    return(per_dist(x, variance, ...))
  }
  x <- covariance(x, ...)
  if(is.matrix(x[[1]]) && ncol(x[[1]]) > 1){
    matrix(diag(x[[1]]), nrow = 1)
  } else x
}
#' @export
covariance.dist_default <- function(x, ...){
  if (vctrs::vec_size(x) != 1L) {
    return(per_dist(x, covariance, ..., .combine = bind_covariance))
  }
  dx <- wrap_dist(list(x))
  x_sup <- support(x)
  dist_type <- field(x_sup, "x")[[1]]
  if (!is.numeric(dist_type)) return(NA_real_)
  else if (is.matrix(dist_type)) stats::cov(generate(x, times = 1000)[[1L]])
  else if (is.double(dist_type)) {
    if (quantile_from_draws(x)) return(stats::var(generate(x, times = 1e5)[[1L]]))
    if (has_quantile(dx)) return(quantile_moment(dx, "variance"))
    limits <- field(x_sup, "lim")[[1]]
    mu <- mean(x)
    if (!is.finite(mu)) return(NA_real_)
    if (!has_dist_method(x, "density")) {
      # Integrate the quantile function, Var(X) = int_0^1 (Q(u) - E(X))^2 du
      return(tryCatch(
        stats::integrate(function(u) (quantile(dx, u)[[1L]] - mu)^2, 0, 1)$value,
        error = function(e) NA_real_
      ))
    }
    tryCatch(
      stats::integrate(function(at) density(dx, at)[[1L]] * (at - mu)^2, limits[1], limits[2])$value,
      error = function(e) NA_real_
    )
  } else {
    out <- lattice_moments(x, x_sup)$variance
    if (!is.nan(out)) return(out)
    stats::var(quantile(dx, stats::ppoints(1000))[[1L]], na.rm = TRUE)
  }
}

#' @export
median.dist_default <- function(x, na.rm = FALSE, ...){
  quantile(x, p = 0.5, ...)
}

# `x` is a slot of distributions, giving a list with all modes of each
#' @export
modes.dist_default <- function(x, n = 512, ...){
  if (vctrs::vec_size(x) != 1L) return(per_dist(x, modes, n = n, ..., .combine = bind_c))
  if (dist_is_multivariate(x)) {
    abort(sprintf(
      "The modes of multivariate `%s` distributions are not supported.", family(x)
    ))
  }
  dx <- wrap_dist(list(x))
  if (anyNA(suppressWarnings(quantile(dx, 0.5)))) return(list(NA_real_))
  list(if (is_dist_discrete(x) %in% TRUE) {
    modes_discrete(x, n)
  } else if (is_dist_continuous(x) %in% FALSE) {
    modes_mixed(x, n)
  } else {
    modes_search(x, n)
  })
}

# The highest mode of each distribution in the slot `x`, or the first if tied
global_mode <- function(x, n, ...) {
  out <- modes(x, n = n, ...)
  if (is.matrix(out[[1L]])) return(do.call(rbind, out))
  for (i in which(lengths(out) > 1L)) {
    out[[i]] <- modes_highest(vctrs::vec_slice(x, i), out[[i]])
  }
  as.double(unlist(out))
}

# The highest of the modes `at` of one raw distribution `x`. Point masses are higher
# than any density.
modes_highest <- function(x, at) {
  x <- hdr_unwrap(x)
  y <- if (is_dist_continuous(x) %in% FALSE) log(modes_mass(x, at))
  if (is.null(y) || all(y == -Inf)) {
    y <- log_density(vctrs::vec_rep(x, length(at)), at)
    # The density beside a limit that isn't in the support
    if (any(y == -Inf)) {
      beside <- c(at - 1e-9 * diff(range(at)), at + 1e-9 * diff(range(at)))
      beside <- log_density(vctrs::vec_rep(x, length(beside)), beside)
      y <- pmax(y, apply(matrix(beside, ncol = 2L), 1L, max))
    }
  }
  at[which(y == Inf | y >= max(y) - 1e-8)[1L]]
}

# The point masses of one raw distribution `x`, and the peaks in the density of what
# remains. Only the most likely values of parts on the integers are used.
modes_mixed <- function(x, n) {
  parts <- point_mass_parts(wrap_dist(list(x)))
  lattice <- is_lattice(parts$rest)
  found <- parts$x
  parts <- parts_enumerate(parts, which(lattice))
  if (anyNA(parts$x)) {
    rlang::warn("Cannot find all point masses of a distribution, so its modes are `NA`.")
    return(NA_real_)
  }
  out <- found
  if (any(lattice)) {
    pts <- sort(unique(parts$x[seq_along(parts$x) > length(found)]))
    out <- c(out, pts[modes_runs(modes_mass(x, pts))])
  }

  if (length(parts$rest)) {
    rest <- parts$rest
    if (length(rest) > 1L) {
      rest <- inject(dist_mixture(!!!vec_chop(rest), weights = parts$rest_p / sum(parts$rest_p)))
    }
    peaks <- modes_search(dist_elem(rest, 1L), n)
    # Peaks beside a point mass are the same peak
    scale <- diff(quantile(rest, c(0.25, 0.75))[[1L]])
    beside <- vapply(peaks, function(m) any(abs(m - out) < 1e-4 * scale), logical(1L))
    out <- c(out, peaks[!beside %in% TRUE])
  }
  sort(unique(out))
}

# Search for the peaks in the density of one raw distribution `x`
modes_search <- function(x, n) {
  dx <- wrap_dist(list(x))
  f <- function(at, id) {
    # Precision warnings for the far tails don't affect the search
    y <- suppressWarnings(log_density(dx, c(at, at[1L])), classes = "simpleWarning")
    y <- y[[1L]][seq_along(at)]
    replace(y, is.na(y), -Inf)
  }
  pts <- mode_points(x, n)
  # Gaps in the support are between the quantiles
  pts <- sort(unique(c(pts, pts[-1L] - diff(pts) / 2)))
  if (length(pts) < 2L) return(pts)
  y <- f(pts)
  i <- modes_peaks(y)
  if (!length(i)) return(NA_real_)
  if (isTRUE(is_dist_unimodal(x))) i <- i[which.max(y[i])]
  modes_refine(f, list(pts), list(y), list(i))[[1L]]
}

# The positions of the peaks in the log densities `y`, which are higher than the lowest
# points on either side by more than `tol` so that numerical error is ignored
modes_peaks <- function(y, tol = 1e-6) {
  out <- integer()
  high <- low <- 1L
  rising <- TRUE
  for (i in seq_along(y)) {
    if (rising) {
      if (y[i] > y[high]) high <- i
      if (y[i] < y[high] - tol) {
        out <- c(out, high)
        low <- i
        rising <- FALSE
      }
    } else {
      if (y[i] < y[low]) low <- i
      if (y[i] > y[low] + tol) {
        high <- i
        rising <- TRUE
      }
    }
  }
  if (rising && y[high] > -Inf) c(out, high) else out
}

# Find the highest point near each of the peaks `i` in the log densities `y` at `x`, or
# the middle of flat peaks. The range around each peak is repeatedly divided into 16, with
# all points evaluated together. `x`, `y` and `i` are lists with an element for each
# distribution, and `f(at, id)` gives the log densities of the distributions `id`.
modes_refine <- function(f, x, y, i) {
  id <- rep(seq_along(i), lengths(i))
  at_peaks <- function(v, by = 0L) {
    unlist(Map(function(v, i) v[pmin(pmax(i + by, 1L), length(v))], v, i))
  }
  out <- at_peaks(x)
  top <- at_peaks(y)
  lower <- first <- at_peaks(x, -1L)
  upper <- last <- at_peaks(x, 1L)
  todo <- which(top < Inf & upper > lower)
  # Flat peaks with a large probability, with a tolerance for numerical error
  flat <- vapply(seq_along(id), function(k) {
    top[k] < Inf && diff(modes_flat_ends(NULL, x[[id[k]]], y[[id[k]]], out[k], top[k], 1e-7)) * exp(top[k]) > 0.01
  }, logical(1L))
  f_peak <- function(k) function(at) f(at, rep(id[k], length(at)))
  for (k in which(flat)) {
    out[k] <- mean(modes_flat_ends(f_peak(k), x[[id[k]]], y[[id[k]]], out[k], top[k], 1e-7))
  }
  todo <- setdiff(todo, which(flat))
  for (iter in seq_len(20L)) {
    if (!length(todo)) break
    at <- rep(lower[todo], each = 17L) + rep((upper - lower)[todo], each = 17L) * (0:16 / 16)
    at_y <- matrix(f(at, rep(id[todo], each = 17L)), nrow = 17L)
    at <- matrix(at, nrow = 17L)
    done <- logical(length(todo))
    for (j in seq_along(todo)) {
      k <- todo[j]
      # The current point is kept unless another is higher
      xk <- c(out[k], at[, j])
      yk <- c(top[k], at_y[, j])
      best <- which.max(yk)
      out[k] <- xk[best]
      top[k] <- yk[best]
      done[j] <- TRUE
      if (top[k] == Inf) next
      if (sum(at_y[, j] > top[k] - 1e-12) >= 3L) {
        out[k] <- modes_flat_centre(f_peak(k), c(xk, x[[id[k]]]), c(yk, y[[id[k]]]), out[k], top[k])
      } else if (!is.na(vertex <- modes_vertex(xk, yk))) {
        out[k] <- vertex
      } else {
        # The current point can be repeated in `at` with rounding error
        eps <- (upper[k] - lower[k]) / 1000
        lower[k] <- max(xk[xk < out[k] - eps], lower[k])
        upper[k] <- min(xk[xk > out[k] + eps], upper[k])
        done[j] <- upper[k] - lower[k] <= 4 * .Machine$double.eps * abs(out[k])
      }
    }
    todo <- todo[!done]
  }
  # Peaks can be at a limit which isn't in the support
  near <- 1e-9 * (last - first)
  out <- ifelse(out > first & out - first < near & lower == first, first, out)
  out <- ifelse(out < last & last - out < near & upper == last, last, out)
  unname(lapply(split(out, factor(id, seq_along(i))), function(v) sort(unique(v))))
}

# The middle of the flat peak around `at` with log density `top`, from the points `x`
# with log densities `y`
modes_flat_centre <- function(f, x, y, at, top) {
  ends <- modes_flat_ends(f, x, y, at, top, 1e-10)
  # Any density is level over a small enough range
  if (diff(ends) * exp(top) < 1e-8) return(at)
  # A smooth peak at a limit has a wider level range with a larger tolerance
  limit <- ends[ends %in% range(x)]
  if (length(limit) && diff(modes_flat_ends(f, x, y, at, top, 1e-8)) > 2 * diff(ends)) {
    limit <- limit[y[match(limit, x)] >= top - 1e-12]
    return(c(limit, at)[1L])
  }
  mean(ends)
}

# The ends of the range around `at` with log densities within `tol` of `top`. These are
# points in `x`, or found between them if there is a function `f` for the log density.
modes_flat_ends <- function(f, x, y, at, top, tol) {
  is_top <- function(y) y >= top - tol
  o <- order(x)
  x <- x[o]
  runs <- hdr_runs(is_top(y[o]), x)
  r <- which(x[runs$start] <= at & x[runs$end] >= at)[1L]
  ends <- c(runs$start[r], runs$end[r])
  if (is.null(f)) return(x[ends])
  beyond <- pmin(pmax(ends + c(-1L, 1L), 1L), length(x))
  hdr_bisect(x[ends], x[beyond], function(at) is_top(f(at)))
}

# The highest point of a cubic fitted to the log densities `y` at `x`, once they are level
# enough for it to be accurate. `NA` if they aren't, or have a corner. A peak at the end of
# `x` or a very small range isn't changed.
modes_vertex <- function(x, y) {
  best <- x[which.max(y)]
  height <- max(y) - min(y)
  if (height >= 1e-5) return(NA_real_)
  if (height < 1e-9 || best == min(x) || best == max(x)) return(best)
  z <- (x - best) / (max(x) - min(x))
  fit <- stats::lm.fit(cbind(1, z, z^2, z^3), y - max(y))
  if (anyNA(fit$coefficients)) return(NA_real_)
  # Narrower ranges aren't more accurate if there is numerical error between the points
  noisy <- length(rle(sign(diff(y[order(x)])))$lengths) > 2L
  if (!noisy && max(abs(fit$residuals)) > 0.1 * height) return(NA_real_)
  b <- fit$coefficients * 1:4 - fit$coefficients
  z <- 2 * b[[2L]] / (sqrt(pmax(b[[3L]]^2 - 4 * b[[2L]] * b[[4L]], 0)) - b[[3L]])
  out <- best + z * (max(x) - min(x))
  if (b[[3L]] < 0 && out > min(x) && out < max(x)) out else best
}

# The points used to search for the peaks in the density of one raw distribution `x`,
# which are close together where its values are likely
mode_points <- function(x, n) {
  UseMethod("mode_points")
}

#' @export
mode_points.dist_default <- function(x, n) {
  # The density of a convolution isn't accurate in the far tails
  whole <- if (inherits(x, "dist_remainder")) dist_elem(x[["dist"]], 1L) else x
  tail <- if (inherits(whole, "dist_convolved")) numeric() else 10^-(12:4)
  p <- c(0, tail, stats::ppoints(n - 1), 0.5, 1 - tail, 1)
  pts <- suppressWarnings(quantile(wrap_dist(list(x)), p), classes = "simpleWarning")
  pts <- as.double(pts[[1L]])
  sort(unique(pts[is.finite(pts)]))
}

# The possible values of a discrete distribution which are tied with, or more likely
# than, both of the values beside them
modes_discrete <- function(x, n) {
  pts <- discrete_points(x, n)
  pts[modes_runs(modes_mass(x, pts))]
}

# The possible values of one raw discrete distribution `x`, or those found by searching
# its quantiles until all values beside each mode are found
discrete_points <- function(x, n) {
  pts <- if (is_dist_lattice_based(x)) lattice_points(x)
  if (!is.null(pts)) return(as.double(pts))
  if (inherits(x, "dist_mixture")) {
    # The numerical quantiles of mixtures aren't exactly at the values
    pts <- sort(unlist(lapply(mixture_used(x), discrete_points, n = n)))
    return(pts[c(TRUE, diff(pts) > 1e-8 * pmax(1, abs(pts[-1L])))])
  }
  dx <- wrap_dist(list(x))
  p <- c(stats::ppoints(n), 10^-(4:12), 1 - 10^-(4:12))
  pts <- numeric()
  for (i in seq_len(20L)) {
    new <- as.double(quantile(dx, p)[[1L]])
    pts <- sort(unique(c(pts, new[is.finite(new)])))
    if (length(pts) == 1L) break
    mass <- modes_mass(x, pts)
    is_mode <- modes_runs(mass)
    # The probability between each pair of values
    upper <- cdf(dx, pts)[[1L]]
    lower <- upper[-length(pts)]
    upper <- (upper - mass)[-1L]
    gap <- which((is_mode[-1L] | is_mode[-length(pts)]) & upper - lower > 1e-12)
    if (!length(gap)) break
    p <- unlist(lapply(gap, function(j) {
      lower[j] + (upper[j] - lower[j]) * stats::ppoints(n)
    }))
  }
  pts
}

# The probability of each value `at` of one raw distribution `x`
modes_mass <- function(x, at) {
  if (is_dist_discrete(x) %in% TRUE && !is_dist_lattice_based(x)) {
    # The size of each step in the c.d.f.
    at <- c(at, at - 1e-7 * pmax(1, abs(at)))
    p <- matrix(cdf(wrap_dist(list(x)), at)[[1L]], ncol = 2L)
    return(p[, 1L] - p[, 2L])
  }
  mass <- point_mass_at(wrap_dist(list(vctrs::vec_rep(x, length(at)))), at)
  mass[is.na(mass)] <- 0
  mass
}

# Which of the probabilities `mass` are at least that of both neighbours, allowing for
# rounding error
modes_runs <- function(mass) {
  n <- length(mass)
  tol <- 1e-10 * pmax(mass[-1L], mass[-n]) + 1e-14 * max(mass)
  id <- cumsum(c(TRUE, abs(diff(mass)) > tol))
  height <- c(-Inf, mass[!duplicated(id)], -Inf)
  run <- unique(id) + 1L
  (height[run] > height[run - 1L] & height[run] > height[run + 1L])[id] & mass > 0
}

# Whether the values of `x` are integers, or transformations of integers
is_dist_lattice_based <- function(x) {
  while (inherits(x, "dist_transformed")) x <- dist_elem(x[["dist"]], 1L)
  is_lattice(x)
}

#' @export
hilo.dist_default <- function(x, size = 95, ...){
  lower <- quantile(x, (100-size)/200, ...)
  upper <- quantile(x, (100+size)/200, ...)
  if(is.matrix(lower) && is.matrix(upper)) {
    # One row of `hilo` columns per distribution
    return(vctrs::vec_rbind(!!!lapply(seq_len(nrow(lower)), function(i) {
      vctrs::new_data_frame(split(
        new_hilo(lower[i, ], upper[i, ], size = rep_len(default_arg_slice(size, i), ncol(lower))),
        seq_len(ncol(lower))))
    })))
  }
  new_hilo(lower, upper, size)
}

#' @export
hdr.dist_default <- function(x, size = 95, n = 512, times = 1e4, ...){
  size <- vctrs::vec_recycle(size, vctrs::vec_size(x))
  dist <- wrap_dist(list(x))
  threshold <- numeric(length(size))
  # Sizes of the same distribution share their draws, so regions are nested
  for (loc in vctrs::vec_group_loc(x)$loc) {
    xi <- vctrs::vec_slice(x, loc[1L])
    if (!has_dist_method(xi, "density") && !dist_is_multivariate(xi)) {
      est <- density_from_draws(xi)
      dist[loc] <- est
      xi <- dist_elem(est, 1L)
    }
    threshold[loc] <- if (dist_is_multivariate(xi)) {
      hdr_threshold_draws(xi, size[loc], times)
    } else {
      hdr_threshold(xi, size[loc], n)
    }
  }
  new_hdr(dist, threshold, size)
}

# A kernel density estimate from random draws of one raw distribution `x`, for
# families without a density. It is limited to the range of the draws, as these are
# in the support.
density_from_draws <- function(x) {
  r <- generate(x, times = 1e4)[[1L]]
  d <- stats::density(r, from = min(r), to = max(r))
  area <- sum(diff(d$x) * (d$y[-1L] + d$y[-length(d$y)]) / 2)
  dist_density(list(d$x), list(d$y / area))
}

# The threshold of one raw distribution `x`, estimated from random draws
hdr_threshold_draws <- function(x, size, times) {
  dx <- wrap_dist(list(x))
  y <- log_density(dx, generate(dx, times)[[1L]])[[1L]]
  if (anyNA(y)) return(rep_len(NA_real_, length(size)))
  hdr_threshold_mass(y, rep_len(1 / length(y), length(y)), size)
}

# The largest of the log densities `y` with a coverage of at least `size`%
hdr_threshold_mass <- function(y, mass, size) {
  ord <- order(y, decreasing = TRUE)
  total <- cumsum(mass[ord])
  k <- vapply(size, function(s) which(total >= s / 100 * (1 - 1e-12))[1L], integer(1L))
  # The total can be short of 1 by rounding error
  k[is.na(k)] <- length(y)
  ifelse(size == 100, -Inf, y[ord][k])
}

# The threshold of one raw univariate distribution `x`, without random draws
hdr_threshold <- function(x, size, n) {
  x <- hdr_unwrap(x)
  if (isTRUE(is_dist_unimodal(x)) && !is_lattice(x)) {
    dx <- wrap_dist(list(x))
    out <- vapply(size, function(s) {
      if (s %in% 100) return(-Inf)
      int <- hdr_unimodal(dx, s / 100)
      if (is.null(int)) NA_real_ else int$log_threshold
    }, numeric(1L))
    if (!anyNA(out)) return(out)
  }

  # Distributions on the integers have a threshold from their point masses
  pts <- if (is_lattice(x)) lattice_points(x)
  if (length(pts)) {
    mass <- density(vctrs::vec_rep(x, length(pts)), pts)
    if (!anyNA(mass)) {
      return(hdr_threshold_mass(log(mass[mass > 0]), mass[mass > 0], size))
    }
  }

  # Vectors of probabilities and points are mapped over a `distribution`
  dx <- wrap_dist(list(x))
  # Use more quantiles for sizes near 100, which need the density of the tails
  n <- max(n, ceiling(10 / (1 - pmin(max(c(size[size < 100], 0), na.rm = TRUE), 99.99) / 100)))
  tail <- 0.5 / n * 2^-(8:1)
  p <- c(tail, seq(0.5 / n, 1 - 0.5 / n, length.out = n), rev(1 - tail))
  dist_x <- quantile(dx, p)[[1L]]
  if (!is.numeric(dist_x) && !is.logical(dist_x)) {
    cli::cli_abort(
      "Highest density regions of {.cls {class(dist_x)[1L]}} values are not supported.",
      call = NULL
    )
  }
  if (anyNA(dist_x)) return(rep_len(NA_real_, length(size)))
  dist_y <- density(dx, dist_x, log = TRUE)[[1L]]
  # Only point masses have no density (such as `floor(dist_normal())`)
  if (all(dist_y == Inf, na.rm = TRUE)) {
    rlang::warn("Cannot compute the highest density region of a distribution with only point masses, returning `NA`.")
    return(rep_len(NA_real_, length(size)))
  }
  out <- hdr_threshold_grid(dist_y, p, size)

  ifelse(size == 100, -Inf, out)
}

# The threshold from interpolating log densities `y` at the quantiles of `p`
hdr_threshold_grid <- function(y, p, size) {
  y[is.na(y)] <- -Inf
  n <- length(y)
  hi <- pmax(y[-1L], y[-n])
  range <- hi - pmin(y[-1L], y[-n])
  coverage <- function(t) {
    above <- pmin((hi - t) / range, 1)
    above[hi < t] <- 0
    # Constant or infinite densities
    flat <- is.na(above) | range == 0
    above[flat] <- (hi >= t)[flat]
    sum(above * diff(p)) + (y[1L] >= t) * p[1L] + (y[n] >= t) * (1 - p[n])
  }
  finite <- y[is.finite(y)]
  vapply(size, function(s) {
    if (is.na(s)) return(NA_real_)
    lim <- range(finite)
    if (coverage(lim[2L]) >= s / 100) return(lim[2L])
    for (i in seq_len(60L)) {
      mid <- mean(lim)
      lim[if (coverage(mid) >= s / 100) 1L else 2L] <- mid
    }
    lim[1L]
  }, numeric(1L))
}

# The sorted points of a distribution `x` (one raw distribution) on the
# integers, which include all of its points with mass. A finite support is
# enumerated in full, and an infinite support between its tail quantiles at
# 1e-12 (as in `transformed_enumerate()`). `NULL` is returned when there are
# more than `max_points` points, or they can't be found.
lattice_points <- function(x, ...) {
  UseMethod("lattice_points")
}

#' @export
lattice_points.dist_default <- function(x, max_points = 1e6, ...) {
  dx <- wrap_dist(list(x))
  lim <- suppressWarnings(quantile(dx, c(0, 1))[[1L]])
  if (!all(is.finite(lim))) {
    lim <- suppressWarnings(c(
      quantile(dx, 1e-12)[[1L]], quantile(dx, 1e-12, tail = "upper")[[1L]]
    ))
  }
  if (!all(is.finite(lim))) return(NULL)
  # Quantiles found numerically (such as of mixtures) may not be integers
  lim <- c(floor(lim[1L] + 1e-7), ceiling(lim[2L] - 1e-7))
  if (lim[2L] - lim[1L] + 1 > max_points) return(NULL)
  seq(lim[1L], lim[2L])
}

# The points of a transformation of a distribution on the integers are the
# images of the points of the base distribution. This gives every point of a
# non-monotonic transformation (such as `(dist_poisson(3) - 3)^2`), whose
# quantiles are unknown, and only the points of its image (such as the even
# numbers for `2 * dist_poisson(3)`).
#' @export
lattice_points.dist_transformed <- function(x, max_points = 1e6, ...) {
  base <- apply_dist(x[["dist"]], function(d) {
    list(lattice_points(d, max_points = max_points))
  }, .ptype = list())[[1L]]
  if (is.null(base)) return(NULL)
  pts <- suppressWarnings(x[["transform"]][[1L]](base))
  # (this drops points for which the transformation is undefined)
  sort(unique(pts))
}

#' @export
format.dist_default <- function(x, ...){
  "?"
}

#' @export
print.dist_default <- function(x, ...){
  cat(format(x, ...))
}

# The number of variates of each distribution, for a `distribution` vector
# (`NA` for missing distributions) or the record of a family. `dim()` isn't
# used, as it describes the shape of a vector or an array of distributions.
n_variates <- function(x, ...) {
  UseMethod("n_variates")
}

#' @export
n_variates.distribution <- function(x, ...) {
  apply_slots(x, n_variates, list(), .ptype = integer())
}

#' @export
n_variates.dist_default <- function(x, ...){
  n <- vctrs::vec_size(x)
  if (inherits(x, univariate_dist_classes)) return(rep_len(1L, n))
  if (n == 0L) return(integer())
  first <- vctrs::vec_slice(x, 1L)
  # Extension packages may define a `dim()` method for their family instead
  d <- dim(first)
  # Otherwise the columns of a random draw, which describe the whole family. The
  # RNG state is restored so it does not affect the global random state.
  if (is.null(d)) d <- suppressWarnings(restore_rng(NCOL(generate(first, times = 1)[[1L]])))
  rep_len(as.integer(d), n)
}

#' @export
n_variates.dist_na <- function(x, ...) {
  # Unfurled missing distributions have a placeholder column per variate
  k <- if (length(x)) ncol(x[["placeholder"]])
  rep_len(k %||% NA_integer_, vctrs::vec_size(x))
}

#' @export
n_variates.dist_transformed <- function(x, ...) {
  n_variates(x[["dist"]])
}

#' @export
n_variates.dist_inflated <- n_variates.dist_transformed

# The composition f(g(x)) of two inverses, or `NULL` if either is unknown
compose_inverse <- function(f, g) {
  if (is.null(f) || is.null(g)) return(NULL)
  new_function(exprs(x = ), expr((!!f)((!!g)(x))))
}

#' Attempt to get the inverse of f(x) by name. Returns `NULL`
#' if there is no known inverse.
#' @param f string. Name of a function.
#' @noRd
get_unary_inverse <- function(f) {
  switch(f,
    sqrt = function(x) x^2,
    exp = log,
    log = function(x, base = exp(1)) base ^ x,
    log2 = function(x) 2^x,
    log10 = function(x) 10^x,
    expm1 = log1p,
    log1p = expm1,
    cos = acos,
    sin = asin,
    tan = atan,
    acos = cos,
    asin = sin,
    atan = tan,
    cosh = acosh,
    sinh = asinh,
    tanh = atanh,
    acosh = cosh,
    asinh = sinh,
    atanh = tanh,

    NULL
  )
}

#' Attempt to get the inverse of f(x, constant) by name. Returns `NULL`
#' if there is no known inverse.
#' @param f string. Name of a function.
#' @param constant a constant value
#' @noRd
get_binary_inverse_1 <- function(f, constant) {
  force(constant)

  switch(f,
    `+` = function(x) x - constant,
    `-` = function(x) x + constant,
    `*` = function(x) x / constant,
    `/` = function(x) x * constant,
    `^` = function(x) {
      # Odd integer powers are monotonic over the reals, so their real root
      # must be defined for negative x (where `x^(1/k)` is NaN in R).
      if (length(constant) == 1L && is.finite(constant) && constant %% 2 == 1) {
        sign(x) * abs(x) ^ (1/constant)
      } else {
        x ^ (1/constant)
      }
    },

    NULL
  )
}

#' Attempt to get the inverse of f(constant, x) by name. Returns `NULL`
#' if there is no known inverse.
#' @param f string. Name of a function.
#' @param constant a constant value
#' @noRd
get_binary_inverse_2 <- function(f, constant) {
  force(constant)

  switch(f,
    `+` = function(x) x - constant,
    `-` = function(x) constant - x,
    `*` = function(x) x / constant,
    `/` = function(x) constant / x,
    `^` = function(x) log(x, base = constant),

    NULL
  )
}

# Whether any distribution of a record is multivariate
dist_is_multivariate <- function(x) {
  any(n_variates(x) > 1L, na.rm = TRUE)
}

# Group the positions of a list of functions `fns` by `identical()` functions,
# returning a group id for each position (in order of first appearance).
#
# There can be many different functions (such as the back-transformations of
# forecasts from thousands of models), so comparing each function with every
# other is avoided. Positions which share a function object are found by its
# address, and the objects are only compared with those having the same key: the
# environment and the code of the function.
fn_group_id <- function(fns) {
  address <- vapply(fns, rlang::obj_address, character(1L), USE.NAMES = FALSE)
  object <- match(address, unique(address))
  fns <- fns[!duplicated(object)]
  if (length(fns) <= 1L) return(object)
  key <- vapply(fns, function(f) {
    if (is.primitive(f)) return("primitive")
    # A transformation without an inverse
    if (is.null(f)) return("NULL")
    code <- deparse(body(f), control = c("keepInteger", "digits17"))
    paste(c(rlang::obj_address(environment(f)), code), collapse = "\n")
  }, character(1L), USE.NAMES = FALSE)
  id <- seq_along(fns)
  for (i in split(id, match(key, key))) {
    for (k in seq_along(i)[-1L]) {
      for (j in unique(id[i[seq_len(k - 1L)]])) {
        if (identical(fns[[i[k]]], fns[[j]])) {
          id[i[k]] <- j
          break
        }
      }
    }
  }
  match(id, unique(id))[object]
}

# Build one function with `.f(i)` for each group of positions sharing the same
# `...` keys (vectors or group ids of equal size), and return them as a list
# with one (shared) function object per position. Sharing the function objects
# lets `transformed_by_group()` handle the positions of a group together.
fns_by_group <- function(.f, ...) {
  keys <- list(...)
  names(keys) <- paste0("k", seq_along(keys))
  group <- vctrs::vec_group_id(vctrs::new_data_frame(keys))
  first <- match(seq_len(attr(group, "n")), group)
  lapply(first, .f)[group]
}

#' @method Math dist_default
#' @export
Math.dist_default <- function(x, ...) {
  if(dist_is_multivariate(x)) stop("Transformations of multivariate distributions are not yet supported.")

  trans <- new_function(exprs(x = ), body = expr((!!sym(.Generic))(x, !!!dots_list(...))))

  inverse_fun <- get_unary_inverse(.Generic)
  inverse <- if (!is.null(inverse_fun)) {
    new_function(exprs(x = ), body = expr((!!inverse_fun)(x, !!!dots_list(...))))
  }

  dist_record(dist_transformed(wrap_dist(list(x)), trans, inverse))
}

# Families from other packages may have their own S3 `Ops` method, which conflicts
# with the S7 methods for arithmetic (see R/arithmetic.R) of other families.
# `chooseOpsMethod()` only exists in R >= 4.3.0, so this method is registered
# conditionally in `.onLoad()` (R/zzz.R) rather than in the NAMESPACE.
# `@exportS3Method NULL` tells roxygen that it isn't exported on purpose.
#' @exportS3Method NULL
#' @noRd
chooseOpsMethod.dist_default <- function(x, y, mx, my, cl, reverse) {
  # A missing operand gives a missing result, whichever side it is on
  inherits(x, "dist_na") || !inherits(y, "dist_na")
}
