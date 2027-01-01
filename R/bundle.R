# Bundles of distributions
#
# A bundle is the joint distribution of its components, which are independent
# of each other. Each component keeps its own dependence (components may be
# multivariate), and the variates of the bundle are those of its components in
# order. Bundles are the container for furling variates that aren't a whole
# distribution, such as from marginals() or furl().

# The bundle of the distribution vectors in `...` (recycled to a common size),
# each giving a component of every bundle
bundle <- function(...) {
  dist <- dots_list(...)
  lapply(dist, assert_distribution)
  dist <- do.call(vec_recycle_common, unname(dist))
  n <- vec_size(dist[[1L]])
  parts <- lapply(dist, function(d) {
    variates(d) <- NULL
    dist_chop(d)
  })
  comps <- lapply(seq_len(n), function(i) class_distribution(lapply(parts, `[[`, i)))
  new_dist(dist = comps, class = "bundle")
}

# The components of each bundle in one vector (see `mixture_flatten()`), with
# the bundle of each component (`idx`), its number of variates (`w`) and the
# number of variates of the bundle before it (`offset`), and the number of
# components of each bundle (`k`)
bundle_parts <- function(x) {
  comps <- field(x, "dist")
  k <- lengths(comps)
  flat <- mixture_flatten(comps)
  idx <- rep(seq_along(k), k)
  w <- n_variates(flat)
  w[is.na(w)] <- 1L
  offset <- unlist(lapply(split(w, factor(idx, seq_along(k))), function(v) cumsum(v) - v), use.names = FALSE)
  list(flat = flat, idx = idx, w = w, offset = offset, k = k)
}

# Call `.f` on the components of the bundles, once for each number of variates
# of the components. `arg(sel, g)` gives the named argument paired with the
# components `sel` (which have `g` variates). The result is a list with the
# value of each component: a vector with a value for each of its variates, or
# the list element of methods returning lists (such as `generate()`).
bundle_apply <- function(parts, .f, arg = NULL, ...) {
  out <- vector("list", length(parts$w))
  for (g in unique(parts$w)) {
    sel <- which(parts$w == g)
    comps <- parts$flat[sel]
    res <- if (is.null(arg)) {
      apply_slots(comps, .f, list2(...))
    } else {
      inject(dist_paired(.f, comps, !!!arg(sel, g), ...))
    }
    out[sel] <- if (is.list(res)) {
      res
    } else if (is.matrix(res)) {
      lapply(seq_len(nrow(res)), function(r) res[r, ])
    } else {
      as.list(res)
    }
  }
  out
}

# The variates of points (`at` or `q`, with a row for each bundle) for each
# component, as an argument of `bundle_apply()`
bundle_point_arg <- function(name, value, parts) {
  rows <- mv_arg_rows(value, length(parts$k))
  function(sel, g) {
    v <- vapply(sel, function(s) {
      as.numeric(rows[[parts$idx[s]]][parts$offset[s] + seq_len(g)])
    }, numeric(g))
    set_names(list(if (g == 1L) as.vector(v) else t(v)), name)
  }
}

# The values of the components (a list from `bundle_apply()`) of each bundle
by_bundle <- function(values, parts) {
  unname(split(values, factor(parts$idx, seq_along(parts$k))))
}

# A value for each variate as a matrix with a row for each bundle, or a list of
# vectors if the bundles have different numbers of variates
bundle_rows <- function(values, parts) {
  rows <- lapply(by_bundle(values, parts), unlist, use.names = FALSE)
  if (length(unique(lengths(rows))) > 1L) return(rows)
  matrix(unlist(rows, use.names = FALSE), nrow = length(rows), byrow = TRUE)
}

#' @export
format.bundle <- function(x, width = getOption("width"), ...) {
  times <- if (is_utf8_output()) " \u00d7 " else " x "
  vapply(seq_len(vec_size(x)), function(i) {
    comps <- field(x, "dist")[[i]]
    dists <- vapply(vec_chop(comps), format, character(1L), ...)
    long_dist <- paste(dists, collapse = times)
    if (nchar(long_dist) <= width) long_dist else sprintf("bundle[%i]", sum(n_variates(comps)))
  }, character(1L))
}

#' @export
family.bundle <- function(object, ...) {
  rep_len("bundle", vec_size(object))
}

#' @export
n_variates.bundle <- function(x, ...) {
  vapply(field(x, "dist"), function(comps) sum(n_variates(comps)), integer(1L))
}

#' @export
density.bundle <- function(x, at, ...) {
  exp(log_density(x, at, ...))
}

#' @export
log_density.bundle <- function(x, at, ...) {
  parts <- bundle_parts(x)
  d <- bundle_apply(parts, log_density, bundle_point_arg("at", at, parts), ...)
  vapply(by_bundle(d, parts), function(d) sum(unlist(d)), numeric(1L))
}

#' @export
cdf.bundle <- function(x, q, ..., tail = "lower") {
  parts <- bundle_parts(x)
  p <- bundle_apply(parts, cdf, bundle_point_arg("q", q, parts), ...)
  p <- vapply(by_bundle(p, parts), function(p) prod(unlist(p)), numeric(1L))
  # The upper tail of a multivariate distribution is the complement 1 - F(q)
  if (tail == "lower") p else 1 - p
}

#' @export
quantile.bundle <- function(x, p, kind = c("marginal", "equicoordinate"), ..., tail = "lower") {
  kind <- match.arg(kind)
  if (kind != "marginal") {
    abort('Quantiles of bundles only support `kind = "marginal"`.')
  }
  parts <- bundle_parts(x)
  p <- vec_recycle(p, length(parts$k))
  q <- bundle_apply(parts, quantile, function(sel, g) list(p = p[parts$idx[sel]]), tail = tail, ...)
  bundle_rows(q, parts)
}

#' @export
generate.bundle <- function(x, times, ...) {
  parts <- bundle_parts(x)
  times <- vec_recycle(times, length(parts$k))
  draws <- bundle_apply(parts, generate, function(sel, g) list(times = times[parts$idx[sel]]), ...)
  lapply(by_bundle(draws, parts), function(d) unname(do.call(cbind, d)))
}

#' @export
mean.bundle <- function(x, ...) {
  parts <- bundle_parts(x)
  bundle_rows(bundle_apply(parts, mean, ...), parts)
}

#' @export
median.bundle <- function(x, ...) {
  parts <- bundle_parts(x)
  bundle_rows(bundle_apply(parts, median, ...), parts)
}

#' @export
variance.bundle <- function(x, ...) {
  parts <- bundle_parts(x)
  bundle_rows(bundle_apply(parts, variance, ...), parts)
}

#' @export
covariance.bundle <- function(x, ...) {
  parts <- bundle_parts(x)
  cov <- by_bundle(bundle_apply(parts, covariance, ...), parts)
  # The covariance is block diagonal, with a block for each component
  lapply(cov, function(blocks) {
    blocks <- lapply(blocks, as.matrix)
    size <- vapply(blocks, nrow, integer(1L))
    out <- matrix(0, sum(size), sum(size))
    end <- cumsum(size)
    for (b in seq_along(blocks)) {
      rows <- (end[b] - size[b] + 1L):end[b]
      out[rows, rows] <- blocks[[b]]
    }
    out
  })
}

#' @export
support.bundle <- function(x, ...) {
  parts <- bundle_parts(x)
  sup <- support(parts$flat)
  # A column for each variate, which components can have the same limits for
  by_variate <- function(values) {
    values <- .mapply(function(v, w) matrix(if (is.null(v)) NA else v, 2L, w), list(values, parts$w), NULL)
    lapply(by_bundle(values, parts), function(v) do.call(cbind, v))
  }
  new_support_region(
    lapply(n_variates.bundle(x), function(k) matrix(numeric(), nrow = 0L, ncol = k)),
    by_variate(field(sup, "lim")),
    by_variate(field(sup, "closed"))
  )
}

#' @export
record_marginals.bundle <- function(x, j, ...) {
  parts <- bundle_parts(x)
  comp <- rep(seq_along(parts$w), parts$w)[j]
  out <- lapply(seq_along(j), function(k) {
    s <- comp[k]
    if (parts$w[s] == 1L) return(parts$flat[s])
    record_marginals(dist_elem(parts$flat, s), j[k] - parts$offset[s], ...)
  })
  out <- do.call(c, out)
  variates(out) <- NULL
  out
}

# Whether variate `j` of the single bundle `x` is a univariate component, so
# has a distribution of its own
bundle_has_value <- function(x, j) {
  parts <- bundle_parts(x)
  parts$w[rep(seq_along(parts$w), parts$w)[j]] == 1L
}

# The joint distribution of variates `j` of the single bundle `x`, as a
# distribution vector of size 1: a bundle of the components of each run of
# variates, in order. The variates of one component are furled by its own
# sv_subslice() method, which gives the whole component for all of its
# variates in order.
bundle_slice <- function(x, j) {
  parts <- bundle_parts(x)
  comp <- rep(seq_along(parts$w), parts$w)[j]
  run <- cumsum(c(TRUE, comp[-1L] != comp[-length(comp)]))
  pieces <- lapply(split(seq_along(j), run), function(k) {
    s <- comp[k[1L]]
    subvec::sv_subslice(parts$flat[s], rep(1L, length(k)), j[k] - parts$offset[s])
  })
  if (length(pieces) == 1L) return(pieces[[1L]])
  do.call(bundle, unname(pieces))
}
