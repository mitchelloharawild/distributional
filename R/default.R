# These defaults are inherently per-distribution numerical methods. When they
# are used by a vectorised (ported) family with more than one element sharing
# the call, they loop over `vec_slice(x, i)`, pairing `vec_slice()` of the
# broadcast argument (size `n` or 1) with each element. See `_dev/dist-port.md`.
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
      return(cdf_boundary(function(q) cdf(x, q, ...), p))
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
  lapply(vctrs::vec_seq_along(x), function(i) {
    vapply(stats::runif(times[[i]], 0, 1), quantile, numeric(1L), x = vctrs::vec_slice(x, i), ...)
  })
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
# of the support
cdf_from_density <- function(x, q) {
  # As above, the density is evaluated on (copies of) the record itself
  dens <- function(at) density(vctrs::vec_rep(x, length(at)), at)
  lims <- if (has_dist_method(x, "support")) field(support(x), "lim")[[1L]] else c(-Inf, Inf)
  vapply(q, function(q) {
    if (is.na(q)) return(NA_real_)
    if (q <= lims[1]) return(0)
    if (q >= lims[2]) return(1)
    min(1, stats::integrate(dens, lims[1], q)$value)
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
  # element sharing the call. See `_dev/vecvec.md` section 3.4.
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
  # element sharing the call. See `_dev/vecvec.md` section 3.4.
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
    list(vctrs::vec_init(generate(dx, 1)[[1L]], n = 0L)),
    list(lims),
    list(closed)
  )
}

#' @export
has_symmetry.dist_default <- function(x, ...){
  # Crude test that works in *most* cases.
  # Should be replaced with a more robust check using moments.
  tryCatch(
    unname(skewness(x) == 0),
    error = function(e) rep_len(FALSE, vctrs::vec_size(x))
  )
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
    limits <- field(x_sup, "lim")[[1]]
    if (quantile_from_draws(x)) return(stats::var(generate(x, times = 1e5)[[1L]]))
    if (!has_dist_method(x, "density")) {
      # Integrate the quantile function, Var(X) = int_0^1 (Q(u) - E(X))^2 du
      mu <- mean(x)
      return(tryCatch(
        stats::integrate(function(u) (quantile(dx, u)[[1L]] - mu)^2, 0, 1)$value,
        error = function(e) NA_real_
      ))
    }
    tryCatch(
      stats::integrate(function(at) density(dx, at)[[1L]] * at^2, limits[1], limits[2])$value,
      error = function(e) NA_real_
    ) - mean(x)^2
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
hdr.dist_default <- function(x, size = 95, n = 4096, kind = "marginal", ...){
  if (!identical(kind, "marginal")) {
    abort('`hdr()` only supports `kind = "marginal"`, the region of each variate.')
  }
  # This implementation is inherently scalar (it works on one distribution's
  # density grid at a time); loop when this default is used by a vectorised
  # (ported) family with more than one element sharing the call. See
  # `_dev/vecvec.md` section 3.4.
  if (vctrs::vec_size(x) != 1L) {
    return(per_dist(x, hdr, size, n = n, ..., .combine = bind_c))
  }
  # Multivariate distributions have a column of regions for each variate, as for
  # `hilo()`. The quantiles and densities below are for one variate.
  if (dist_is_multivariate(x)) {
    d <- dim(x)
    margins <- dist_marginals_of(x, seq_len(d))
    out <- lapply(seq_len(d), function(j) hdr(margins[j], size, n = n))
    names(out) <- seq_len(d)
    return(vctrs::new_data_frame(out))
  }
  # Distributions on the integers have their HDR found from their point
  # masses, rather than by interpolating a density
  if (is_lattice(x)) {
    out <- hdr_lattice(x, size)
    if (!is.null(out)) return(out)
  }
  # Use exact quantiles for symmetric distributions. `has_symmetry()` is `NA` if
  # the skewness is undefined (such as for a point mass, or heavy tails).
  if (isTRUE(has_symmetry(x))) {
    lower <- quantile(x, (100 - size)/200)
    # The central interval isn't the most dense if the centre is less dense than
    # its limits (such as for a U-shaped `dist_beta(0.5, 0.5)`)
    dens <- tryCatch(
      c(density(x, lower), density(x, quantile(x, 0.5))),
      error = function(e) NA_real_
    )
    if (!isTRUE(dens[1L] > dens[2L] * (1 + 1e-8))) {
      return(
        new_hdr(
          lower = list(lower),
          upper = list(quantile(x, (100 + size)/200)),
          size = size
        )
      )
    }
  }

  # `x` is a single raw distribution, whose methods only take arguments paired
  # with it by position (size 1). Go through `distribution`, which maps the
  # vectors of probabilities and points over it (one list element).
  dx <- wrap_dist(list(x))
  dist_x <- quantile(dx, seq(0.5/n, 1 - 0.5/n, length.out = n))[[1L]]
  # Remove duplicate values of dist_x from less continuous distributions
  dist_x <- unique(dist_x)
  if (!is.numeric(dist_x) && !is.logical(dist_x)) {
    cli::cli_abort(
      "Highest density regions of {.cls {class(dist_x)[1L]}} values are not supported.",
      call = NULL
    )
  }
  # The region of a point mass is its point, and it is missing if the quantiles
  # are. There are no other points to interpolate the density between.
  if (length(dist_x) == 1L) {
    pt <- list(as.double(dist_x))
    return(new_hdr(lower = pt, upper = pt, size = size))
  }
  dist_y <- if (has_dist_method(x, "density")) {
    density(dx, dist_x)[[1L]]
  } else {
    # Use a kernel density estimate from random draws
    kde <- stats::density(generate(x, times = 1e4)[[1L]])
    stats::approx(kde$x, kde$y, xout = dist_x, rule = 2)$y
  }
  # There is no density if there are only point masses (such as for
  # `floor(dist_normal())`)
  if (all(dist_y == Inf, na.rm = TRUE)) {
    rlang::warn("Cannot compute the highest density region of a distribution with only point masses, returning `NA`.")
    return(new_hdr(lower = list(NA_real_), upper = list(NA_real_), size = size))
  }
  alpha <- quantile(dist_y, probs = 1-size/100)

  crossing_alpha <- function(alpha, x, y){
    it <- seq_len(length(y) - 1)
    dd <- y - alpha
    dd <- dd[it + 1] * dd[it]
    index <- it[dd <= 0]
    # unique() removes possible duplicates if sequential dd has same value.
    # More robust approach is required.
    out <- unique(
      vapply(
        index,
        function(.x) stats::approx(y[.x + c(0,1)], x[.x + c(0,1)], xout = alpha)$y,
        numeric(1L)
      )
    )
    # Add boundary values which may exceed the crossing point.
    c(x[1][y[1]>alpha], out, x[length(x)][y[length(y)]>alpha])
  }

  # purrr::map(alpha, crossing_alpha, dist_x, dist_y)
  hdr <- crossing_alpha(alpha, dist_x, dist_y)
  lower_hdr <- seq_along(hdr)%%2==1
  new_hdr(lower = list(hdr[lower_hdr]), upper = list(hdr[!lower_hdr]), size = size)
}

# The HDR of a distribution `x` (one raw distribution) on the integers: the
# smallest set of its points whose masses sum to at least `size`%. Its points
# (see `lattice_points()`) are sorted by their mass (from `point_mass()`), and
# the most likely are kept until they reach `size`. Points with the same mass
# as the last one kept are kept too, so that the region doesn't depend on the
# order of tied points. The region is given as the ranges of runs of
# consecutive points (of positive mass) in the set, so a set with gaps gives
# several intervals. `NULL` is returned when the points can't be enumerated.
hdr_lattice <- function(x, size, max_points = 1e6) {
  pts <- lattice_points(x, max_points = max_points)
  if (is.null(pts) || !length(pts)) return(NULL)
  mass <- point_mass(vctrs::vec_rep(x, length(pts)), pts)
  if (anyNA(mass)) return(NULL)
  keep <- mass > 0
  pts <- pts[keep]
  mass <- mass[keep]

  ord <- order(mass, decreasing = TRUE)
  k <- which(cumsum(mass[ord]) >= size / 100 * (1 - 1e-12))[1L]
  # An enumeration of a tail-truncated support can miss the total by rounding
  # error, so keep all of its points
  if (is.na(k)) k <- length(ord)
  in_hdr <- mass >= mass[ord[k]] * (1 - 1e-10)

  runs <- rle(in_hdr)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  new_hdr(
    lower = list(as.double(pts[starts[runs$values]])),
    upper = list(as.double(pts[ends[runs$values]])),
    size = size
  )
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

#' @export
dim.dist_default <- function(x){
  # Dimensions of random draws is the cheapest approach for the default dim().
  # The RNG state is restored so it does not affect the global random state.
  suppressWarnings(restore_rng(NCOL(generate(x, times = 1)[[1L]])))
}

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

# Whether a record of distributions is multivariate (judged from its first
# distribution, as `dim()` of a family describes the whole family)
dist_is_multivariate <- function(x) {
  vctrs::vec_size(x) > 0L && dim(vctrs::vec_slice(x, 1L)) > 1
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
