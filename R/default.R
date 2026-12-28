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
  # abort(
  #   sprintf("The distribution class `%s` does not support `quantile()`",
  #           class(x)[1])
  # )
  vapply(p, function(p) {
    stats::optim(0, function(pos){
      (p - cdf(x, pos, ...))^2
    })$par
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
      stats::integrate(function(at) density(dx, at)[[1L]] * at, limits[1], limits[2])$value,
      error = function(e) NA_real_
    )
  } else {
    out <- lattice_moments(x, x_sup)$mean
    if (!is.na(out)) return(out)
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
    tryCatch(
      stats::integrate(function(at) density(dx, at)[[1L]] * at^2, limits[1], limits[2])$value,
      error = function(e) NA_real_
    ) - mean(x)^2
  } else {
    out <- lattice_moments(x, x_sup)$variance
    if (!is.na(out)) return(out)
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
hdr.dist_default <- function(x, size = 95, n = 4096, kind = c("marginal", "equicoordinate"), ...){
  kind <- match.arg(kind)
  # This implementation is inherently scalar (it works on one distribution's
  # density grid at a time); loop when this default is used by a vectorised
  # (ported) family with more than one element sharing the call. See
  # `_dev/vecvec.md` section 3.4.
  if (vctrs::vec_size(x) != 1L) {
    return(per_dist(x, hdr, size, n = n, kind = kind, ..., .combine = bind_c))
  }
  # Multivariate distributions have a column of regions for each variate, as for
  # `hilo()`. The quantiles and densities below are for one variate.
  if (dist_is_multivariate(x)) {
    d <- dim(x)
    out <- if (kind == "marginal") {
      margins <- dist_marginals_of(x, seq_len(d))
      lapply(seq_len(d), function(j) hdr(margins[j], size, n = n))
    } else {
      rep(list(hdr_equicoordinate(x, size, n = n)), d)
    }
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
  dist_y <- density(dx, dist_x)[[1L]]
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
  hdr_masses(pts, mass, size)
}

# The HDR of sorted points `pts` with probabilities `mass`
hdr_masses <- function(pts, mass, size) {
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
  if (anyNA(pts)) return(NULL)
  sort(unique(pts))
}

# The mean and variance of distributions `x` on the integers with support `sup`,
# summed over their point masses. These are `NA` for distributions whose masses
# within `max_points` don't sum to `total` (their known total mass), and the
# variance is also `NA` if its sum hasn't converged by then (as for heavy tails).
#
# The points are added in blocks either side of `start`, which should be amongst
# the likely values, until a block twice as wide as all those before it adds
# nothing to the moments. This never uses tail quantiles, since these may be
# slow, or never return, for families which find them by stepping through their
# c.d.f. (such as those of `actuar`).
lattice_moments <- function(x, sup, start = stats::median(x), total = 1, max_points = 3e5) {
  n <- vctrs::vec_size(x)
  lim <- vapply(field(sup, "lim"), as.double, numeric(2L))
  # Missing limits are unknown, rather than bounds
  lwr <- ifelse(is.na(lim[1L, ]), -Inf, ceiling(lim[1L, ] - 1e-7))
  upr <- ifelse(is.na(lim[2L, ]), Inf, floor(lim[2L, ] + 1e-7))
  # Quantiles found numerically (such as of mixtures) may not be integers
  start <- pmin(pmax(round(start), lwr), upr)
  total <- vctrs::vec_recycle(total, n)

  # The sums over the points of their mass multiplied by 1, d, and d^2, where `d`
  # is the distance from `start` (rather than 0, to avoid cancellation)
  sums <- matrix(0, n, 3L)
  change <- rep_len(Inf, n)
  todo <- which(is.finite(start) & is.finite(total))
  inner <- 0
  outer <- 32
  while (length(todo) && outer <= max_points) {
    # The points of the block are `inner` to `outer - 1` from `start`
    l_from <- pmax(start[todo] - outer + 1, lwr[todo])
    l_size <- pmax(start[todo] - max(inner, 1) - l_from + 1, 0)
    r_from <- start[todo] + inner
    r_size <- pmax(pmin(start[todo] + outer - 1, upr[todo]) - r_from + 1, 0)

    block <- matrix(0, length(todo), 3L)
    # Limit how many points are held in memory at once
    chunk <- cumsum(l_size + r_size) %/% max_points
    for (i in split(seq_along(todo), chunk)) {
      id <- rep(c(i, i), c(l_size[i], r_size[i]))
      if (!length(id)) next
      k <- sequence(c(l_size[i], r_size[i]), c(l_from[i], r_from[i]))
      d <- k - start[todo[id]]
      mass <- point_mass(vctrs::vec_slice(x, todo[id]), k)
      add <- rowsum(cbind(mass, mass * d, mass * d^2), id)
      block[as.integer(rownames(add)), ] <- add
    }
    sums[todo, ] <- sums[todo, ] + block
    change[todo] <- block[, 3L] / sums[todo, 3L]

    exhausted <- l_from <= lwr[todo] & r_from + r_size > upr[todo]
    change[todo[exhausted]] <- 0
    complete <- abs(sums[todo, 1L] - total[todo]) < 1e-12 & change[todo] < 1e-12
    todo <- todo[!(exhausted | complete %in% TRUE)]
    inner <- outer
    outer <- outer * 2
  }

  ok <- (abs(sums[, 1L] - total) < 1e-8 & sums[, 1L] > 0) %in% TRUE
  mu <- ifelse(ok, sums[, 2L] / sums[, 1L], NA_real_)
  # The variance is within around 1% if the last block was less than that
  s2 <- ifelse(ok & change < 1e-2, sums[, 3L] / sums[, 1L] - mu^2, NA_real_)
  list(mean = start + mu, variance = s2)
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

invert_fail <- function(...) stop("Inverting transformations for distributions is not yet supported.")

#' Attempt to get the inverse of f(x) by name. Returns invert_fail
#' (a function that raises an error if called) if there is no known inverse.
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

    invert_fail
  )
}

#' Attempt to get the inverse of f(x, constant) by name. Returns invert_fail
#' (a function that raises an error if called) if there is no known inverse.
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

    invert_fail
  )
}

#' Attempt to get the inverse of f(constant, x) by name. Returns invert_fail
#' (a function that raises an error if called) if there is no known inverse.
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

    invert_fail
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
  inverse <- new_function(exprs(x = ), body = expr((!!inverse_fun)(x, !!!dots_list(...))))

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
