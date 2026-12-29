#' A convolved distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Creates the distribution of the sum of two or more independent random
#' variables using numerical convolution of their distributions with a Fast
#' Fourier Transform (FFT).
#'
#' The convolution used depends on the support of the distributions being
#' summed. A sum of distributions with lattice (integer) support is convolved
#' exactly on the integer lattice, giving the probability mass function of the
#' result. Any other sum is convolved on a common grid of cell probabilities,
#' from which the density is obtained and interpolated with
#' [stats::approxfun()], and the cumulative distribution and quantile functions
#' are derived by accumulation and inversion respectively.
#'
#' This is primarily intended to be used via arithmetic on distributions:
#' `dist1 + dist2` or `dist1 + dist2 + dist3 + ...`. Distributions with known
#' closed-form sums (e.g. two [dist_normal()]) will use the exact result rather
#' than this approximation. Chaining `+` automatically performs a single k-way
#' FFT convolution rather than nested binary convolutions, avoiding compounding
#' approximation errors.
#'
#' @param ... Two or more distribution vectors to sum. All will be recycled to
#'   a common length.
#'
#' @details
#'
#'   Let \eqn{Z = X_1 + X_2 + \cdots + X_k} where the \eqn{X_i} are
#'   independent random variables.
#'
#'   **Mean**:
#'   \deqn{E(Z) = \sum_{i=1}^{k} E(X_i)}
#'
#'   **Variance**:
#'   \deqn{\mathrm{Var}(Z) = \sum_{i=1}^{k} \mathrm{Var}(X_i)}
#'
#'   **Probability density function (p.d.f)**:
#'   \deqn{f_Z(z) = (f_{X_1} * f_{X_2} * \cdots * f_{X_k})(z)}
#'
#'   **Support**: \eqn{\sum_i \inf S_{X_i}} to \eqn{\sum_i \sup S_{X_i}}, which
#'   is discrete if (and only if) all of the \eqn{X_i} are discrete.
#'
#'   The k-way convolution is computed in a single FFT pass: each component is
#'   discretised onto a common grid, transformed via FFT, all transforms are
#'   multiplied element-wise, and a single inverse FFT yields the result. This
#'   avoids compounding approximation errors from nested binary convolutions.
#'
#'   Components are discretised into probabilities rather than densities, which
#'   preserves their mass regardless of how the scales of the distributions
#'   being summed compare. When all of the distributions are supported on the
#'   integers this is done exactly on the integer lattice, and the result is a
#'   discrete distribution with an exact probability mass function. Otherwise
#'   the distributions are discretised into the probabilities of the cells of a
#'   common grid (which is aligned with the integers if any of the
#'   distributions are discrete, so that their atoms are also exact).
#'
#'   If all of the distributions have point masses then so does their sum, such as
#'   for two [dist_inflated()]. These are computed exactly, and the grid is used for
#'   what remains.
#'
#'   The accuracy of the FFT approximation can be controlled by passing `n`
#'   (number of grid cells, default `2^12`) and `tail_p` (tail probability used
#'   to find finite grid bounds for distributions with infinite support, default
#'   `1e-6`) to `density()`, `cdf()`, `quantile()`, or `generate()`. A warning
#'   is given if the grid is too coarse to resolve any of the distributions
#'   being summed.
#'
#' @examples
#' # Sum of a lognormal and an exponential (no closed-form result)
#' d <- dist_convolved(dist_lognormal(0, 1), dist_exponential(1))
#' d
#'
#' density(d, 2)
#' cdf(d, 2)
#' quantile(d, 0.5)
#' generate(d, 5)
#'
#' # Three distributions from different families
#' d3 <- dist_convolved(dist_lognormal(0, 0.5), dist_gamma(2, 1), dist_exponential(2))
#' d3
#'
#' # Via arithmetic
#' d2 <- dist_lognormal(0, 1) + dist_exponential(1)
#' density(d2, 2)
#'
#' # Sums of discrete distributions are computed exactly on the integer lattice
#' d_pois <- dist_poisson(2) + dist_poisson(3)
#' density(d_pois, 5) # dpois(5, 5)
#' support(d_pois)
#'
#' # Mean and variance are computed exactly from components
#' mean(d)
#' variance(d)
#'
#' @seealso [stats::convolve()], [stats::approxfun()]
#'
#' @name dist_convolved
#' @importFrom stats fft approxfun
#' @export
dist_convolved <- function(...) {
  dists <- dots_list(...)

  if (length(dists) < 2L) {
    abort("`dist_convolved()` requires at least two distributions.")
  }
  lapply(dists, assert_distribution)

  # Recycle inputs to a common length, then build a flat `distribution` vector
  # of components for each output position, unpacking any nested
  # dist_convolved inputs.
  recycled <- do.call(vctrs::vec_recycle_common, dists)
  n <- vctrs::vec_size(recycled[[1L]])

  components_by_pos <- lapply(seq_len(n), function(i) {
    parts <- lapply(recycled, function(d) {
      di <- vec_slice(d, i)
      r <- dist_elem(di, 1L)
      if (inherits(r, "dist_convolved")) r[["dist"]][[1L]] else di
    })
    vec_c(!!!parts)
  })

  new_dist(dist = components_by_pos, class = "dist_convolved")
}

# Evaluate `.f(components, arg)` for each convolution in `x`, where
# `components` is the `distribution` vector of components of one convolution
# and `arg` is the matching element of the (size `n` or 1) broadcast argument
# `at`. The FFT and lattice algorithms work on a single convolution's grid, so
# this loops over the convolutions. The results are combined into a vector
# (`simplify`) or returned as a list of `n`.
#
# Broadcasting repeats a convolution for each value of its argument, and `.f`
# recomputes the convolution. When simplifying, `.f` is therefore called once
# for each run of the same convolution, with the vector of its arguments.
convolved_map <- function(x, at, .f, simplify = TRUE) {
  comps <- x[["dist"]]
  n <- vec_size(x)
  at <- vec_recycle(at, n)
  if (!simplify) {
    return(lapply(seq_len(n), function(i) .f(comps[[i]], vec_slice(at, i))))
  }
  new_run <- c(TRUE, !vapply(seq_len(n)[-1L], function(i) {
    identical(comps[[i]], comps[[i - 1L]])
  }, logical(1L)))[seq_len(n)]
  runs <- split(seq_len(n), cumsum(new_run))
  out <- lapply(unname(runs), function(i) .f(comps[[i[1L]]], vec_slice(at, i)))
  vec_c(!!!out, .ptype = double())
}

#' @export
format.dist_convolved <- function(x, ...) {
  vapply(x[["dist"]], function(d) paste(format(d, ...), collapse = " + "), character(1L))
}

#' @export
family.dist_convolved <- function(object, recursive = FALSE, ...) {
  if (!recursive) return(rep_len("convolved", vec_size(object)))
  if (vec_size(object) != 1L) {
    return(lapply(vec_seq_along(object), function(i) {
      family(vec_slice(object, i), recursive = TRUE)
    }))
  }
  list(family = "convolved", dist = unname(family(object[["dist"]][[1L]], recursive = TRUE)))
}

#' @export
density.dist_convolved <- function(x, at, ..., n = 2^12, tail_p = 1e-6) {
  convolved_map(x, at, function(d, a) convolve_approx(d, n = n, tail_p = tail_p)$dens_fn(a))
}

#' @export
cdf.dist_convolved <- function(x, q, ..., n = 2^12, tail_p = 1e-6, tail = "lower") {
  p <- convolved_map(x, q, function(d, a) convolve_approx(d, n = n, tail_p = tail_p)$cdf_fn(a))
  if (tail == "lower") p else 1 - p
}

#' @export
quantile.dist_convolved <- function(x, p, ..., n = 2^12, tail_p = 1e-6, tail = "lower") {
  if(tail == "upper") p <- 1 - p
  convolved_map(x, p, function(d, a) convolve_approx(d, n = n, tail_p = tail_p)$qtl_fn(a))
}

#' @export
generate.dist_convolved <- function(x, times, ..., n = 2^12, tail_p = 1e-6) {
  convolved_map(x, times, function(d, t) {
    convolve_approx(d, n = n, tail_p = tail_p)$qtl_fn(stats::runif(t))
  }, simplify = FALSE)
}

#' @export
mean.dist_convolved <- function(x, ...) {
  vapply(x[["dist"]], function(d) sum(mean(d)), numeric(1L))
}

#' @export
covariance.dist_convolved <- function(x, ...) {
  vapply(x[["dist"]], function(d) sum(unlist(covariance(d))), numeric(1L))
}

#' @export
support.dist_convolved <- function(x, ...) {
  out <- lapply(x[["dist"]], function(d) {
    info <- convolve_support(d)

    # The support of a sum spans the sum of the component limits.
    lims <- c(sum(info$lims[1L, ]), sum(info$lims[2L, ]))

    # The sum is discrete only if all of the components are discrete.
    proto <- if (all(info$lattice)) integer() else numeric()

    closed <- if (any(is.na(lims))) {
      c(FALSE, FALSE)
    } else {
      lim_dens <- tryCatch(
        suppressWarnings(unlist(density(convolved_record(d), lims))),
        error = function(e) c(0, 0)
      )
      !near(lim_dens, 0)
    }
    list(proto = proto, lims = lims, closed = closed)
  })

  new_support_region(
    lapply(out, `[[`, "proto"), lapply(out, `[[`, "lims"), lapply(out, `[[`, "closed")
  )
}

#' @export
is_dist_discrete.dist_convolved <- function(x, ...) {
  vapply(x[["dist"]], function(d) all(is_dist_discrete(d)), logical(1L))
}

#' @export
is_dist_continuous.dist_convolved <- function(x, ...) {
  # A sum is continuous if any of its terms are
  vapply(x[["dist"]], function(d) any(is_dist_continuous(d)), logical(1L))
}

#' @export
is_dist_degenerate.dist_convolved <- function(x, ...) {
  vapply(x[["dist"]], function(d) all(is_dist_degenerate(d)), logical(1L))
}

# A single-element `dist_convolved` vector of the components `dists`.
convolved_record <- function(dists) {
  new_dist(dist = list(dists), class = "dist_convolved")
}

# Describe the support of each component of a convolution:
#
# * `lattice`: is the component supported on (a subset of) the integers? The
#   prototype stored by `support()` is integer (or logical) for lattice
#   families, and is preserved through transformations of those families.
# * `lims`: the (possibly infinite) limits of the region of mass.
# * `bounds`: `lims`, with infinite tails truncated at `tail_p`. Only computed
#   when `tail_p` is given.
convolve_support <- function(dists, tail_p = NULL) {
  k <- vec_size(dists)
  sup <- tryCatch(support(dists), error = function(e) NULL)

  lims <- if (is.null(sup)) {
    vapply(quantile(dists, c(0, 1)), as.numeric, numeric(2L))
  } else {
    vapply(field(sup, "lim"), function(lim) {
      if (length(lim) == 2L) as.numeric(lim) else c(NA_real_, NA_real_)
    }, numeric(2L))
  }
  lims <- matrix(lims, nrow = 2L, ncol = k)

  lattice <- if (is.null(sup)) {
    rep(FALSE, k)
  } else {
    vapply(field(sup, "x"), function(proto) is.integer(proto) || is.logical(proto), logical(1L))
  }
  # A point mass is on the lattice if it sits on an integer.
  degenerate <- family(dists) %in% "degenerate"
  if (any(degenerate)) {
    pt <- parameters(dists[degenerate])$x
    lattice[degenerate] <- is.finite(pt) & pt == trunc(pt)
  }

  bounds <- if (is.null(tail_p)) NULL else {
    lwr <- ifelse(is.finite(lims[1L, ]), lims[1L, ], as.numeric(quantile(dists, tail_p)))
    upr <- ifelse(is.finite(lims[2L, ]), lims[2L, ], as.numeric(quantile(dists, 1 - tail_p)))
    rbind(lwr, upr)
  }

  list(lattice = lattice, lims = lims, bounds = bounds)
}

# Compute the k-way convolution approximation for the `distribution` vector of
# components of a single convolution. Components are already flat (no nested
# dist_convolved).
#
# The method used depends on the support of the components: a sum of lattice
# (integer supported) distributions is convolved exactly on the integer
# lattice, while any sum involving a continuous component is convolved on a
# common continuous grid.
convolve_approx <- function(dists, n, tail_p) {
  info <- convolve_support(dists, tail_p = tail_p)

  if (all(info$lattice)) {
    approx <- convolve_lattice(dists, info, tail_p = tail_p)
    # `NULL` if the components are not resolvable on the integer lattice,
    # in which case the continuous grid is used (with a warning).
    if (!is.null(approx)) return(approx)
  }

  convolve_grid(dists, info, n = n)
}

# Exact convolution of lattice distributions, computed on the integer lattice
# spanned by the components. Returns `NULL` if the components cannot be
# represented on that lattice.
convolve_lattice <- function(dists, info, tail_p) {
  k <- vec_size(dists)

  lo <- floor(info$bounds[1L, ])
  hi <- ceiling(info$bounds[2L, ])
  if (anyNA(lo) || anyNA(hi)) return(NULL)

  # Guard against unreasonably large lattices (the grid approximation is used
  # instead, trading exactness for a bounded amount of work).
  if (sum(hi - lo + 1) > 2^22) {
    warn(
      "The support of the convolved distributions is too large to convolve exactly, approximating the result on a grid instead."
    )
    return(NULL)
  }

  atoms <- Map(seq.int, lo, hi)
  pmf <- lapply(seq_len(k), function(i) {
    pmax(suppressWarnings(unlist(density(dists[i], atoms[[i]]))), 0)
  })

  # A component supported on a coarser or shifted lattice (for example a
  # scaled lattice distribution) will not carry its full mass on the integer
  # lattice, and so must be approximated on a continuous grid instead.
  resolved <- vapply(
    pmf, function(p) isTRUE(sum(p) >= 1 - 1e-3 - 4 * tail_p), logical(1L)
  )
  if (!all(resolved)) {
    warn(
      "The atoms of some convolved distributions do not lie on the integer lattice, approximating the result on a grid instead."
    )
    return(NULL)
  }

  # ---- k-way FFT convolution on the lattice ---------------------------------
  L <- sum(hi - lo) + 1L
  L_fft <- 2L^ceiling(log2(L))
  ffts <- lapply(pmf, function(p) fft(c(p, rep(0, L_fft - length(p)))))
  p_conv <- Re(fft(Reduce(`*`, ffts), inverse = TRUE)) / L_fft
  p_conv <- pmax(p_conv[seq_len(L)], 0)

  # The convolution is exact (up to floating point) over the retained atoms,
  # so the probabilities are deliberately not standardised: any mass lost to
  # `tail_p` truncation is beyond the largest retained atom.
  z <- sum(lo) + seq_len(L) - 1
  cdf_vals <- cumsum(p_conv)

  # True (untruncated) upper limit of the support of the sum.
  sup_hi <- sum(info$lims[2L, ])

  dens_fn <- function(at) {
    out <- rep_len(0, length(at))
    i <- match(at, z)
    out[!is.na(i)] <- p_conv[i[!is.na(i)]]
    out[is.na(at)] <- NA_real_
    out
  }
  cdf_fn <- function(q) {
    out <- c(0, cdf_vals)[findInterval(q, z) + 1L]
    pmin(pmax(out, 0), 1)
  }
  qtl_fn <- function(p) {
    # The smallest atom `z` for which P(Z <= z) >= p.
    i <- findInterval(p, cdf_vals, left.open = TRUE) + 1L
    out <- ifelse(i > L, sup_hi, z[pmin(i, L)])
    out[!is.na(p) & (p < 0 | p > 1)] <- NaN
    out
  }

  list(dens_fn = dens_fn, cdf_fn = cdf_fn, qtl_fn = qtl_fn)
}

# The point masses of the sum of `dists`: their locations `y` and probabilities `mass`,
# and the same for each of the `terms`. This is `NULL` without any (if a term has
# none), and `y` is `NA` if they can't be found or there are too many.
convolve_points <- function(dists, max_points = 1e5) {
  unknown <- list(y = NA_real_, mass = NA_real_)
  terms <- vector("list", length(dists))
  for (i in seq_along(terms)) {
    parts <- point_mass_parts(dists[i])
    parts <- parts_enumerate(parts, which(is_lattice(parts$rest)))
    if (!length(parts$x)) return(NULL)
    if (anyNA(parts$x)) return(unknown)
    terms[[i]] <- collect_points(parts$x, parts$p)
  }
  if (prod(vapply(terms, function(term) length(term$y), integer(1L))) > max_points) {
    warn("The convolved distributions have too many point masses to separate, so these are approximated on a grid.")
    return(unknown)
  }
  out <- Reduce(function(a, b) {
    collect_points(as.vector(outer(a$y, b$y, `+`)), as.vector(outer(a$mass, b$mass)))
  }, terms)
  c(out[c("y", "mass")], list(terms = terms))
}

# Approximate convolution on a common continuous grid. Components are
# discretised into cell probabilities (rather than sampled densities), which
# preserves mass and captures the jumps of any discrete component. The point masses
# of the sum are kept exact, rather than being spread over a cell.
convolve_grid <- function(dists, info, n) {
  k <- vec_size(dists)
  lattice <- info$lattice

  # ---- build evaluation grid ------------------------------------------------
  b_lo <- info$bounds[1L, ]
  b_hi <- info$bounds[2L, ]

  # Common input grid spanning the union of all component supports
  x_lo <- min(b_lo)
  x_hi <- max(b_hi)
  if (!isTRUE(x_hi > x_lo)) {
    # All of the mass is at a single point, use a nominal grid width
    eps <- max(1, abs(x_lo)) * 1e-8
    x_lo <- x_lo - eps
    x_hi <- x_hi + eps
  }
  dx <- (x_hi - x_lo) / n

  aligned <- any(lattice) && dx <= 1
  if (aligned) {
    # Align the grid so that each integer is the midpoint of a cell, allowing
    # the atoms of lattice components to be represented exactly.
    dx <- 1 / ceiling(1 / dx)
    x_lo <- (floor(x_lo / dx) - 0.5) * dx
    n <- as.integer(ceiling((x_hi - x_lo) / dx))
    x_hi <- x_lo + n * dx
  }

  # ---- resolution diagnostics -----------------------------------------------
  # The atoms of aligned lattice components are exact, all other components
  # need enough cells across their support to be resolved by the grid.
  if (any(lattice) && !aligned) {
    warn(sprintf(
      "The convolution grid (of width %s) cannot resolve the atoms of the discrete distributions, increase `n` for a more accurate result.",
      format(dx, digits = 3)
    ))
  }
  width <- b_hi - b_lo
  if (any(!(aligned & lattice) & width > 0 & width < 40 * dx)) {
    warn(sprintf(
      "The convolution grid (of width %s) is too coarse to resolve some of the distributions, increase `n` for a more accurate result.",
      format(dx, digits = 3)
    ))
  }

  # ---- discretise each component into cell probabilities --------------------
  # Cell `i` spans [x_lo + (i-1)*dx, x_lo + i*dx) and is represented by its
  # midpoint. Using probabilities rather than densities is mass preserving,
  # and picks up the atoms of discrete components via the jumps in the cdf.
  x_edges <- x_lo + seq.int(0, n) * dx
  # Any probability at the lowest edge is in the first cell.
  cell_mass <- function(p) pmax(diff(c(0, p[-1L])), 0)
  mass_vecs <- lapply(suppressWarnings(cdf(dists, x_edges)), cell_mass)

  # ---- k-way FFT convolution ------------------------------------------------
  # Linear convolution of k vectors each of length n has length k*(n-1)+1.
  L <- k * (n - 1L) + 1L

  # Pad to next power of 2 for efficient FFT
  L_fft <- 2L^ceiling(log2(L))

  # FFT each zero-padded component, then multiply all element-wise
  ffts <- lapply(mass_vecs, function(mv) {
    fft(c(mv, rep(0, L_fft - n)))
  })
  combined_fft <- Reduce(`*`, ffts)

  # Inverse FFT; normalization convention: divide by L_fft
  p_conv <- Re(fft(combined_fft, inverse = TRUE)) / L_fft

  # Discard circular-wrap artefacts; keep only the L valid output points
  # and clamp numerical artefacts (tiny negative values)
  p_conv <- pmax(p_conv[seq_len(L)], 0)

  # Standardise, recovering the mass lost to `tail_p` truncation
  total <- sum(p_conv)
  if (total > 0) p_conv <- p_conv / total

  # ---- point masses ---------------------------------------------------------
  # Those in the cells are removed, and added to the results at their location
  points <- convolve_points(dists)
  if (anyNA(points$y)) points <- NULL
  if (!is.null(points)) {
    ffts <- lapply(points$terms, function(term) {
      fft(c(cell_mass(points_stat(term, x_edges, "cdf", "lower")), rep(0, L_fft - n)))
    })
    p_conv <- p_conv - (Re(fft(Reduce(`*`, ffts), inverse = TRUE)) / L_fft)[seq_len(L)]
    p_conv <- pmax(p_conv, 0)
    left <- max(1 - sum(points$mass), 0)
    p_conv <- if (left > 1e-12) p_conv * left / sum(p_conv) else 0 * p_conv
  }
  add_points <- function(f, stat) {
    force(f)
    if (is.null(points)) f else function(a) f(a) + points_stat(points, a, stat, "lower")
  }

  # ---- output grid ----------------------------------------------------------
  # Summing k cell midpoints offsets the output grid by k*dx/2.
  x_conv <- k * x_lo + k * dx / 2 + (seq_len(L) - 1) * dx

  # ---- density approxfun ----------------------------------------------------
  dens_fn <- approxfun(x_conv, p_conv / dx, rule = 2, yleft = 0, yright = 0)
  dens_fn <- add_points(dens_fn, "mass")

  # ---- CDF from the cumulative cell probabilities ---------------------------
  # The cell probabilities accumulate at the upper edge of each output cell,
  # so linear interpolation of the cdf is the integral of the density above.
  x_cdf <- c(x_conv[1L] - dx / 2, x_conv + dx / 2)
  cdf_vals <- pmin(pmax(c(0, cumsum(p_conv)), 0), 1)

  cont_fn <- approxfun(x_cdf, cdf_vals, rule = 2, yleft = 0, yright = max(cdf_vals))
  cdf_fn <- add_points(cont_fn, "cdf")

  # ---- quantile function (inverse CDF) --------------------------------------
  if (!is.null(points)) {
    # The c.d.f. jumps at each point mass
    at_points <- cdf_fn(points$y)
    cdf_vals <- c(cdf_fn(x_cdf), at_points - points$mass, at_points)
    x_cdf <- c(x_cdf, points$y, points$y)
    o <- order(x_cdf, cdf_vals)
    x_cdf <- x_cdf[o]
    cdf_vals <- cummax(cdf_vals[o])
  }
  qtl_fn <- function(p) {
    # Interpolate from the last value below `p`, as the c.d.f. can be flat
    k <- pmin(pmax(findInterval(p, cdf_vals, left.open = TRUE), 1L), length(cdf_vals) - 1L)
    w <- (p - cdf_vals[k]) / (cdf_vals[k + 1L] - cdf_vals[k])
    x_cdf[k] + pmin(pmax(ifelse(is.nan(w), 0, w), 0), 1) * (x_cdf[k + 1L] - x_cdf[k])
  }

  list(dens_fn = dens_fn, cdf_fn = cdf_fn, qtl_fn = qtl_fn)
}
