#' Construct distributions
#'
#' @description
#' `r lifecycle::badge('maturing')`
#'
#' Allows extension package developers to define a new distribution class
#' compatible with the distributional package.
#'
#' @param ... Parameters of the distribution (named).
#' @param class The class of the distribution for S3 dispatch.
#' @param dimnames The names of the variables in the distribution (optional).
#'
#' @export
new_dist <- function(..., class = NULL, dimnames = NULL){
  # `...` is passed straight through (not materialised via `list(...)` first)
  # so that `rlang`'s `!!!` splicing - used by e.g. `dist_wrap()` to forward
  # its recycled parameter list - is resolved by `vec_recycle_common()`'s own
  # dots capture, rather than being evaluated here as literal `!(!(!x))`.
  args <- vctrs::vec_recycle_common(...)
  if (!length(args)) {
    # No fields given: this is a bare, zero-length prototype (used all over
    # the family files for `vec_is(dist, new_dist())`-style type-checks)
    # rather than the construction of an actual distribution. It keeps the
    # variate names, so it can be the prototype of named distributions.
    return(class_distribution(variates = as_variates(dimnames)))
  }
  # `vctrs::new_rcrd()` fields must be proper vectors, so a literal `NULL`
  # argument (a handful of families use it as an "unset" sentinel for an
  # optional parameter, e.g. `dist_student_t(ncp = NULL)`) can't be stored
  # directly; recycle it to a `NULL`-per-position list field instead.
  is_null_arg <- vapply(args, is.null, logical(1L))
  if (any(is_null_arg)) {
    n <- if (all(is_null_arg)) 1L else vctrs::vec_size(args[!is_null_arg][[1L]])
    args[is_null_arg] <- lapply(args[is_null_arg], function(z) vector("list", n))
  }
  # The names of parameters (such as `dist_normal(c(a = 1, b = 2))`) aren't
  # kept, so that results combined across families and slots are unnamed (as
  # before vecvec, where each distribution held its own parameters)
  args <- lapply(args, function(a) {
    if (is.null(vctrs::vec_names(a))) a else vctrs::vec_set_names(a, NULL)
  })
  slot <- vctrs::new_rcrd(args, class = c(class, "dist_default"))
  class_distribution(list(slot), variates = as_variates(dimnames))
}

# ------------------------------------------------------------------------
# Family record field-access shims
# ------------------------------------------------------------------------
# A distribution family is stored as one `vctrs_rcrd` "slot" holding every
# distribution of that family in the vector (rather than one S3 object per
# distribution, as before the vecvec migration).
# `x[["par"]]`/`x$par` (used throughout the `dist_*` family files) therefore
# now return a *vector* of `length(x)` parameter values rather than a scalar.
#
# List-valued fields (e.g. `dist_transformed()`'s `transform`/`inverse`
# closures, or ragged parameters) are always returned as a list with one
# entry per distribution, whatever the size of `x`, so a method never needs to
# special-case the single-distribution slot.

#' @export
#' @method [[ dist_default
`[[.dist_default` <- function(x, i, ...) {
  if (is.character(i)) {
    dist_field_get(x, i)
  } else {
    NextMethod()
  }
}
#' @export
`$.dist_default` <- function(x, name) {
  dist_field_get(x, name)
}
# `x$field`/`x[["field"]]` on a plain-list S3 object (the pre-migration
# per-element representation) silently returned NULL for a name that wasn't
# present (base list `$` semantics), which family Ops/Math methods rely on to
# probe for fields that only exist on *some* families (e.g. `dist_default`
# methods testing `e1$dist` to detect a nested-distribution operand).
# `vctrs::field()` errors instead, so guard it here to keep that behaviour.
dist_field_get <- function(x, name) {
  if (!(name %in% vctrs::fields(x))) return(NULL)
  vctrs::field(x, name)
}

# Pre-migration `x[-(1:2)]`-style field dropping (e.g. `dist_wrap()` removing
# its `dist`/`env` bookkeeping fields to get the wrapped distribution's own
# parameters) relied on the raw record being a plain named list, where `[`
# subsets *fields*. `vctrs_rcrd`'s `[` subsets *elements* instead, so this
# helper gives the fields-as-named-list view directly.
dist_fields_except <- function(x, exclude) {
  flds <- setdiff(vctrs::fields(x), exclude)
  stats::setNames(lapply(flds, function(f) dist_field_get(x, f)), flds)
}
#' @export
#' @method [[<- dist_default
`[[<-.dist_default` <- function(x, i, value) {
  vctrs::field(x, i) <- value
  x
}
#' @export
`$<-.dist_default` <- function(x, name, value) {
  vctrs::field(x, name) <- value
  x
}

# ------------------------------------------------------------------------
# Compatibility helpers used by family constructors/methods
# ------------------------------------------------------------------------

# Extract the raw (family-level) record for a single logical position of a
# `distribution` vector - the closest equivalent to the pre-migration
# `vec_data(x)[[i]]`. Used by nested-distribution constructors
# (`dist_convolved()`, `dist_mixture()`) that need to build up per-element
# component lists. Returns a `dist_na` placeholder for an NA (missing) index,
# matching the pre-migration behaviour of patching NULL elements.
dist_elem <- function(x, i) {
  xi <- x[i]
  if (length(xi@x) == 0L) {
    structure(list(), class = c("dist_na", "dist_default"))
  } else {
    xi@x[[1L]]
  }
}

# The record (of every distribution, in order) of a `distribution` vector
# freshly built by a family constructor (`new_dist()`), which has a single
# slot and no compression. Used by the family-level `Ops`/`Math` methods,
# which must return a record rather than a `distribution`.
dist_record <- function(x) {
  if (length(x@x) != 1L || vctrs::vec_size(x@x[[1L]]) != length(x)) {
    abort("Internal error: `dist_record()` needs a distribution with a single uncompressed slot.", .internal = TRUE)
  }
  x@x[[1L]]
}

# Combine a list of raw (family-level) records into a `distribution` vector -
# the inverse of `dist_elem()`. Used by `Ops.dist_default()`/
# `Math.dist_default()` (default.R) to build a `dist_transformed()`/
# `dist_convolved()` result from a record, and by the numerical fallbacks.
wrap_dist <- function(x, dimnames = NULL){
  out <- do.call(c, lapply(x, function(z) class_distribution(list(z))))
  if (!is.null(dimnames)) variates(out) <- dimnames
  out
}

# vctrs finds these by the first class only, which is the S7 class name
# (registered in .onLoad() in zzz.R)
vec_ptype_abbr_distribution <- function(x, ...){
  "dist"
}

# vecvec's own `format.vecvec::vecvec()` default calls `dim(x)`/`dimnames(x)`
# to shape its result as an array - but `dimnames.distribution()` returns
# *variate names* (a character vector), not array dimnames (a list), so
# letting that default run corrupts `format()` for any distribution with
# variate names set (`dimnames<-`/`variates<-`). Define our own instead,
# which never touches array shape - matching the pre-migration behaviour,
# where `format()` was always just per-element character formatting.
#' @export
format.distribution <- function(x, ...) {
  out <- apply_dist(x, format, ..., .ptype = character())
  vars <- variates(x)
  if (!is.list(vars)) return(out)
  # Families shown with their number of variates show the dimensions of an array
  for (w in unique(stats::na.omit(n_variates(x)))) {
    d <- paste(variate_dims(vars, w), collapse = ",")
    out <- sub(
      sprintf("^(MVN|MVT|Dirichlet|Multinomial\\(.*\\)|Degen|bundle|chain)\\[%i\\]", w),
      sprintf("\\1[%s]", d), out
    )
  }
  out
}
vec_ptype_full_distribution <- function(x, ...){
  "distribution"
}

#' @importFrom pillar pillar_shaft new_pillar_shaft get_max_extent
#' @export
pillar_shaft.distribution <- function(x, ...) {
  dist = format(x)
  dist_min = format(x, digits = 1)

  pillar::new_pillar_shaft(
    list(dist = dist,
         dist_min = dist_min),
    width = pillar::get_max_extent(dist),
    min_width = pillar::get_max_extent(dist_min),
    class = "pillar_distribution"
  )
}

#' @export
#' @importFrom pillar new_ornament
format.pillar_distribution <- function(x, width, ...) {
  if (get_max_extent(x$dist) <= width) {
    ornament <- x$dist
  } else {
    ornament <- x$dist_min
  }

  pillar::new_ornament(ornament, align = "right")
}

# ------------------------------------------------------------------------
# Variate names ("dimnames" pre-migration)
# ------------------------------------------------------------------------
# vecvec uses dim()/dimnames() for array shape, so the pre-migration meaning
# (names of a multivariate distribution's variates) moves to variates().
# `dimnames()`/`dimnames<-()` on a distribution become a deprecated shim.
#
# The names are the `variates` property of the vector (class_distribution),
# as the pre-migration `"vars"` attribute was, rather than an attribute of the
# family records: a vector of several families or with missing distributions
# can then have names, and records of a family with and without names aren't
# kept in separate slots. Read and written here with `attr()`, which is the
# storage of S7 properties, to avoid the overhead of `@` in every generic.

#' Names of a multivariate distribution's variates
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The variate names belong to the vector of distributions, so they apply to
#' every distribution in it, whatever its family. Combining distributions with
#' [c()] (or [vctrs::vec_c()]) keeps the variate names of the inputs which have
#' them, which must all be the same: combining distributions with different
#' variate names is an error.
#'
#' The number of variates of named distributions is `length(variates(x))`.
#' Multivariate distributions are only named when given names (such as from
#' the column names of `sigma` in [dist_multivariate_normal()]), so
#' `length(variates(x))` is 0 for unnamed distributions.
#'
#' Variates can also be arranged as an array, such as several measurements of
#' each of several series. Their names are then a list with the names of each
#' dimension, like [dimnames()]. The variates are in the order R stores arrays,
#' with the first dimension varying fastest. One of the dimensions can be `NULL`
#' (without names): its extent follows from the number of variates, so it can
#' differ between distributions. Statistics still have a column for each
#' variate, without names. [subvec::unfurl()] gives a column for each variate
#' along one dimension, and rows for the others. [subvec::unfurl_longer()] and
#' [subvec::unfurl_wider()] unfurl one dimension at a time (see
#' [class_variates]).
#'
#' @param x The distribution(s).
#' @param value A character vector of variate names, a list of names for each
#'   dimension of the variates, or `NULL` to remove them.
#'
#' @examples
#' x <- dist_multivariate_normal(list(c(1, 2)), list(diag(2)))
#' variates(x) <- c("a", "b")
#' mean(x)
#'
#' # Missing distributions take the variate names of the vector
#' variates(c(x, NA))
#'
#' # Two measurements of each of three series
#' y <- dist_multivariate_normal(list(1:6), list(diag(6)))
#' variates(y) <- list(series = c("A", "B", "C"), measure = c("y1", "y2"))
#' subvec::unfurl(y)
#'
#' @export
variates <- function(x) {
  attr(x, "variates", exact = TRUE)
}
#' @rdname variates
#' @export
`variates<-` <- function(x, value) {
  attr(x, "variates") <- as_variates(value)
  x
}

# Variate names as stored by the `variates` property: a character vector, a list
# of names for each of several dimensions, or NULL
as_variates <- function(x) {
  if (!is.list(x)) return(if (is.null(x)) NULL else as.character(x))
  x <- lapply(x, function(d) if (!is.null(d)) as.character(d))
  if (length(x) < 2L) return(if (length(x)) x[[1L]])
  if (sum(vapply(x, is.null, logical(1L))) > 1L) {
    cli::cli_abort("At most one dimension of the variates can be without names.", call = NULL)
  }
  x
}

# The dimensions of the `w` variates of a distribution in a vector with variate
# names `vars`: one, unless these name an array of `w` variates.
variate_dims <- function(vars, w) {
  if (!is.list(vars)) return(w)
  d <- unname(lengths(vars))
  open <- vapply(vars, is.null, logical(1L))
  k <- prod(d[!open])
  if (any(open) && k > 0L && w > 0L && w %% k == 0L) {
    d[open] <- as.integer(w %/% k)
    return(d)
  }
  if (!any(open) && k == w) d else w
}

# The variate names shared by the distributions in `xs` (a list of vectors).
# Inputs without names (such as missing or univariate distributions) take the
# names of the others; different names can't be combined.
common_variates <- function(xs) {
  vars <- lapply(xs, function(x) if (is_distribution(x)) variates(x))
  vars <- unique(vars[!vapply(vars, is.null, logical(1L))])
  if (length(vars) > 1L) {
    abort_variates_mismatch(vars)
  }
  if (length(vars)) vars[[1L]] else NULL
}

abort_variates_mismatch <- function(vars) {
  shown <- vapply(vars, function(v) {
    d <- if (is.list(v)) unname(v) else list(v)
    d <- vapply(d, function(n) if (is.null(n)) "unnamed" else paste(n, collapse = ", "), character(1L))
    paste0("(", d, ")", collapse = " x ")
  }, character(1L))
  cli::cli_abort(
    c(
      "Can't combine distributions with different variate names.",
      "i" = "The variate names are {shown}.",
      "i" = "Use {.code variates(x) <- NULL} to remove them, or give the distributions the same names."
    ),
    call = NULL
  )
}

# vecvec's `[` gives a new vector without the attributes of `x` when every
# position is missing, so restore the variate names.
#' @export
`[.distribution` <- function(x, i, ...) {
  if (!missing(i) && is_distribution(i)) abort_index()
  out <- NextMethod()
  vars <- attr(x, "variates", exact = TRUE)
  if (!is.null(vars)) attr(out, "variates") <- vars
  out
}

# vecvec's `[<-` stores a value of another type (such as a logical `NA`) as a
# slot of that type, so the value is cast to a distribution first (`NA`
# becomes a missing distribution, and numbers `dist_degenerate()`), as `c()`
# does. The variate names of `x` are kept.
#' @export
`[<-.distribution` <- function(x, i, ..., value) {
  if (!missing(i) && is_distribution(i)) abort_index()
  if (!is_distribution(value)) value <- vctrs::vec_cast(value, new_dist(), x_arg = "value")
  vars <- variates(x)
  out <- NextMethod()
  attr(out, "variates") <- vars
  out
}

#' @export
`dimnames<-.distribution` <- function(x, value){
  lifecycle::deprecate_soft("0.9.0", "`dimnames<-.distribution`()", "`variates<-`()")
  variates(x) <- value
  x
}
#' @export
dimnames.distribution <- function(x){
  lifecycle::deprecate_soft("0.9.0", "dimnames.distribution()", "variates()")
  variates(x)
}

#' @method [[ distribution
#' @export
`[[.distribution` <- function(x, i, ...) x[i, ...]

#' @method [[<- distribution
#' @export
`[[<-.distribution` <- function(x, i, ..., value) {
  if (is_distribution(i)) abort_index()
  NextMethod()
}

abort_index <- function() {
  abort("Can't index with a distribution. The index must be positions, names or logical values.", call = NULL)
}

# vecvec's base type is numeric, so base R's `is.numeric()` would report a
# `distribution` as numeric, and testthat's (2e) `expect_equal()` would compare
# distributions as plain numbers. Restore the pre-migration `FALSE`.
#' @export
is.numeric.distribution <- function(x) FALSE

# Before the vecvec migration, `distribution` was a plain list of per-element
# S3 list-objects, so base R's `all.equal.list()` recursed through it (and
# through each per-element object, itself a plain list) for free - which is
# what `expect_equal()` (testthat 2e) relies on. The vecvec-backed container
# no longer has that structure (its `typeof()` is not "list"), so
# provide an explicit method that compares the raw family records' fields (also
# plain lists once unclassed) for runs of elements sharing a family, matching
# the pre-migration comparison.
#' @export
all.equal.distribution <- function(target, current, ...) {
  if (!is_distribution(current)) {
    return(paste0("Modes: ", mode(target), ", ", mode(current)))
  }
  if (length(target) != length(current)) {
    return(sprintf("Lengths (%d, %d) differ", length(target), length(current)))
  }
  msgs <- character(0)
  vars <- all.equal(variates(target), variates(current), ...)
  if (!isTRUE(vars)) msgs <- paste("Variates:", vars)
  offset <- 0L
  # Each call compares the records of one run of elements that are stored in
  # the same family in both vectors, so only runs which differ are searched
  # for the elements that differ.
  vecvec::vecvec_mapply(list(target, current), function(a, b) {
    n <- vctrs::vec_size(a)
    if (!identical(class(a), class(b))) {
      msgs <<- c(msgs, sprintf("Element %d: family classes differ: %s, %s",
                               offset + seq_len(n),
                               paste(class(a), collapse = "/"), paste(class(b), collapse = "/")))
    } else if (!isTRUE(all.equal(unclass(a), unclass(b), ...))) {
      for (j in seq_len(n)) {
        cmp <- all.equal(unclass(vctrs::vec_slice(a, j)), unclass(vctrs::vec_slice(b, j)), ...)
        if (!isTRUE(cmp)) {
          msgs <<- c(msgs, sprintf("Element %d: %s", offset + j, paste(cmp, collapse = "; ")))
        }
      }
    }
    offset <<- offset + n
    rep(TRUE, n)
  })
  if (length(msgs) == 0L) TRUE else msgs
}

#' The probability density/mass function
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Computes the probability density function for a continuous distribution, or
#' the probability mass function for a discrete distribution.
#'
#' @param x The distribution(s).
#' @param at The point at which to compute the density/mass.
#' @param ... Additional arguments passed to methods.
#' @param log If `TRUE`, probabilities will be given as log probabilities.
#'
#' @seealso `vignette("broadcasting", package = "distributional")` for how the
#' `at` argument is combined with the distributions.
#'
#' @importFrom stats density
#' @export
density.distribution <- function(x, at, ..., log = FALSE){
  if(log) return(log_density(x, at, ...))
  at <- broadcast_arg(validate_arg_dim(x, at, arg = "at"), arg = "at")
  broadcast_dist(x, density, at = at, ..., .ptype = double())
}

log_density <- function(x, at, ...) {
  UseMethod("log_density")
}
#' @export
log_density.distribution <- function(x, at, ...){
  at <- broadcast_arg(validate_arg_dim(x, at, arg = "at"), arg = "at")
  broadcast_dist(x, log_density, at = at, ..., .ptype = double())
}

#' Distribution Quantiles
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Computes the quantiles of a distribution.
#'
#' @inheritParams density.distribution
#' @param p The probability of the quantile.
#' @param ... Additional arguments passed to methods.
#' @param tail Which tail `p` is the probability of: `"lower"` (the default),
#' \eqn{P(X \le x)}, or `"upper"`, \eqn{P(X > x)}. So `quantile(x, p, tail = "upper")` equals
#' `quantile(x, 1 - p)` without the loss of precision from computing `1 - p`.
#'
#' @seealso `vignette("broadcasting", package = "distributional")` for how the
#' `p` argument is combined with the distributions.
#'
#' @examples
#' # Upper tail quantiles
#' quantile(dist_normal(), 0.025, tail = "upper")
#' quantile(dist_normal(), 1e-20, tail = "upper")
#'
#' @importFrom stats quantile
#' @export
quantile.distribution <- function(x, p, ..., tail = c("lower", "upper"), log = FALSE){
  tail <- match.arg(tail)
  if(log) return(log_quantile(x, p, ..., tail = tail))
  p <- broadcast_arg(p, .ptype = double(), arg = "p")
  broadcast_dist(x, quantile, p = p, ..., tail = tail, .ptype = variate_ptype(x))
}
log_quantile <- function(x, p, ...) {
  UseMethod("log_quantile")
}
#' @export
log_quantile.distribution <- function(x, p, ...){
  p <- broadcast_arg(p, .ptype = double(), arg = "p")
  broadcast_dist(x, log_quantile, p = p, ..., .ptype = variate_ptype(x))
}

#' The cumulative distribution function
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' @inheritParams density.distribution
#' @param q The quantile at which the cdf is calculated.
#' @param tail Which tail the probabilities are of: `"lower"` (the default),
#' \eqn{P(X \le q)}, or `"upper"`, \eqn{P(X > q)}, which is the survival
#' function. Where possible the upper
#' tail is computed directly, so it keeps its precision where
#' `1 - cdf(x, q)` would round to zero. For multivariate distributions the
#' upper tail is the complement \eqn{1 - P(X \le q)}, not the joint survival
#' function.
#'
#' @seealso `vignette("broadcasting", package = "distributional")` for how the
#' `q` argument is combined with the distributions.
#'
#' @examples
#' # The survival function keeps its precision far into the upper tail
#' cdf(dist_normal(), 10, tail = "upper")
#' 1 - cdf(dist_normal(), 10)
#'
#' # The cumulative hazard function, -log(S(q))
#' -cdf(dist_weibull(2, 1), 3, tail = "upper", log = TRUE)
#'
#' @name cdf
#' @export
cdf <- function (x, q, ..., tail = c("lower", "upper"), log = FALSE){
  tail <- match.arg(tail)
  if(log) return(log_cdf(x, q, ..., tail = tail))
  UseMethod("cdf")
}
#' @rdname cdf
#' @export
cdf.distribution <- function(x, q, ..., tail = c("lower", "upper")){
  tail <- match.arg(tail)
  q <- broadcast_arg(validate_arg_dim(x, q, arg = "q"), arg = "q")
  broadcast_dist(x, cdf, q = q, ..., tail = tail, .ptype = double())
}
log_cdf <- function(x, q, ...) {
  UseMethod("log_cdf")
}
#' @export
log_cdf.distribution <- function(x, q, ...){
  q <- broadcast_arg(validate_arg_dim(x, q, arg = "q"), arg = "q")
  broadcast_dist(x, log_cdf, q = q, ..., .ptype = double())
}

#' Randomly sample values from a distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Generate random samples from probability distributions.
#'
#' @param x The distribution(s).
#' @param times The number of samples. A scalar is broadcast to every
#' distribution. Per-distribution sample sizes must be given as a list
#' containing a single vector (`list(c(...))`) recycled against the
#' distributions (length 1 or `length(x)`) - a bare vector of length > 1 is
#' deprecated for this, as it is ambiguous with mapping the same vector onto
#' every distribution.
#' @param ... Additional arguments used by methods.
#'
#' @seealso `vignette("broadcasting", package = "distributional")` for how the
#' `times` argument is combined with the distributions.
#'
#' @export
generate.distribution <- function(x, times, ...){
  if (is.list(times)) {
    if (length(times) != 1L) {
      abort("`times` must be a scalar, a vector, or a list containing a single vector of per-distribution values (such as `times = list(c(...))`).")
    }
    times <- times[[1L]]
  } else if (length(times) > 1L) {
    lifecycle::deprecate_warn(
      when = "0.9.0",
      what = I("Using a vector for the `times` argument of `generate()`"),
      with = I("a list (such as `times = list(<numeric[n]>)`) for sample sizes per distribution")
    )
  }
  times <- vec_cast(times, integer())
  times <- vec_recycle(times, size = length(x))

  out <- dist_paired(generate, x, times = times, ..., .ptype = list())
  set_variate_names(out, variates(x))
}

#' The (log) likelihood of a sample matching a distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @name likelihood
#' @export
likelihood <- function (x, ...){
  UseMethod("likelihood")
}

#' @rdname likelihood
#' @param sample A list of samples to compare to the distribution(s), recycled
#' against the distributions (length 1 or `length(x)`) so that each sample is
#' compared with its distribution by position. The sample of a multivariate
#' distribution is a matrix with one row for each draw and one column for each
#' variate, as given by [generate()].
#' @param log If `TRUE`, the log-likelihood will be computed.
#' @export
likelihood.distribution <- function(x, sample, ..., log = FALSE){
  if(vec_is(sample, numeric())) {
    warn("The `sample` argument of `likelihood()` should contain a list of numbers.
The same sample will be used for each distribution, i.e. `sample = list(sample)`.")
    sample <- list(sample)
  }
  if(log) return(log_likelihood(x, sample, ...))
  # Each sample is paired with a distribution by position (or recycled)
  sample <- vec_recycle(sample, length(x), x_arg = "sample")
  dist_paired(likelihood, x, sample = sample, ..., .ptype = double())
}

#' @rdname likelihood
#' @export
log_likelihood <- function(x, ...) {
  UseMethod("log_likelihood")
}
#' @export
log_likelihood.distribution <- function(x, sample, ...){
  sample <- vec_recycle(sample, length(x), x_arg = "sample")
  dist_paired(log_likelihood, x, sample = sample, ..., .ptype = double())
}

#' Extract the parameters of a distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Some distributions (such as [dist_inflated()] and [dist_transformed()])
#' are defined in terms of another distribution, which returns a distribution
#' as one of their parameters. By default, this underlying distribution is 
#' returned as-is in a column of the `parameters()` result. Setting 
#' `recursive = TRUE` will recursively compute the parameters of these inner
#' distributions, returning a flat data frame of all parameters.
#'
#' @param x The distribution(s).
#' @param recursive If `TRUE`, parameters which are themselves
#' distributions (such as the base distribution of a
#' [dist_inflated()] or [dist_transformed()]) are recursively expanded
#' into their own parameters instead of being returned as a distribution.
#' @param ... Additional arguments used by methods.
#'
#' @return A data frame of parameters, with one row per distribution and
#' one column per parameter. The result never contains data frame (or
#' distribution) columns.
#'
#' @name parameters
#' @examples
#' dist <- c(
#'   dist_normal(1:2),
#'   dist_poisson(3),
#'   dist_multinomial(size = c(4, 3),
#'   prob = list(c(0.3, 0.5, 0.2), c(0.1, 0.5, 0.4)))
#'   )
#' parameters(dist)
#'
#' # Distribution-valued parameters (such as the inflated distribution
#' # below) are returned as-is by default.
#' infl_dist <- dist_inflated(dist_negative_binomial(10, 0.6), prob = 0.5)
#' parameters(infl_dist)
#'
#' # With recursive = TRUE, the inflated distribution's parameters are
#' # expanded into a flat data frame.
#' parameters(infl_dist, recursive = TRUE)
#' @export
parameters <- function(x, ...) {
  UseMethod("parameters")
}

#' @rdname parameters
#' @export
parameters.distribution <- function(x, recursive = FALSE, ...) {
  # The columns are the parameters, not the variates, so they aren't named
  # after the variates (as `apply_dist()` would)
  x <- apply_slots(x, parameters, list(), .ptype = new_data_frame(n = 0L))
  if (recursive) {
    # Identify distributions
    dist_col <- which(vapply(x, inherits, logical(1L), what = "distribution"))
    # Recurse parameters()
    x[dist_col] <- lapply(x[dist_col], parameters, recursive = TRUE)
    # Flatten result
    x <- unpack(x, dist_col)
  }
  new_data_frame(x)
}

#' Extract the name of the distribution family
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Some distributions (such as [dist_mixture()], [dist_convolved()],
#' [dist_inflated()] and [dist_transformed()]) are defined in terms of one or
#' more other distributions. By default, `family()` only identifies the
#' outermost distribution. Setting `recursive = TRUE` will also identify the
#' families of these embedded distributions, returning a nested list
#' describing the full family tree of each distribution.
#'
#' @param object The distribution(s).
#' @param recursive If `TRUE`, the families of any distributions embedded
#' within `object` (such as the components of a [dist_mixture()], or the
#' base distribution of a [dist_inflated()] or [dist_transformed()]) are
#' also identified, and returned as a nested list instead of a flat
#' character vector.
#' @param ... Additional arguments used by methods.
#'
#' @return If `recursive = FALSE` (the default), a character vector giving
#' the family name of each distribution. If `recursive = TRUE`, a list with
#' one element per distribution: a distribution with no embedded
#' distributions is represented by a character scalar (as before), while a
#' distribution built from others is represented by a named list with a
#' `family` element and one element per embedded distribution (containing
#' its recursive `family()` result, or a list of such results if that
#' element holds more than one embedded distribution).
#'
#' @examples
#' dist <- c(
#'   dist_normal(1:2),
#'   dist_poisson(3),
#'   dist_multinomial(size = c(4, 3),
#'   prob = list(c(0.3, 0.5, 0.2), c(0.1, 0.5, 0.4)))
#'   )
#' family(dist)
#'
#' # Distributions composed of other distributions (such as the mixture
#' # below) only identify the outer family by default.
#' mix_dist <- dist_mixture(dist_normal(0, 1), dist_normal(5, 2),
#'   weights = c(0.3, 0.7))
#' family(mix_dist)
#'
#' # With recursive = TRUE, the families of the mixture's components are
#' # also identified.
#' family(mix_dist, recursive = TRUE)
#'
#' @importFrom stats family
#' @export
family.distribution <- function(object, recursive = FALSE, ...) {
  if (recursive) {
    # Family trees are ragged, so describe each distribution individually.
    return(apply_dist(object, function(v, ...) {
      lapply(seq_along(v), function(j) family(v[j], recursive = TRUE))
    }, .ptype = list()))
  }
  apply_dist(object, family, .ptype = character())
}

#' Region of support of a distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @name support
#' @export
support <- function(x, ...) {
  UseMethod("support")
}

#' @rdname support
#' @export
support.distribution <- function(x, ...) {
  apply_dist(x, support, ..., .ptype = new_support_region())
}

#' Mean of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Returns the empirical mean of the probability distribution. If the method
#' does not exist, the mean of a random sample will be returned.
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @export
mean.distribution <- function(x, ...){
  apply_dist(x, mean, ..., .ptype = variate_ptype(x))
}

#' Variance
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' A generic function for computing the variance of an object.
#'
#' @param x An object.
#' @param ... Additional arguments used by methods.
#'
#' @details
#'
#' The implementation of `variance()` for numeric variables coerces the input to
#' a vector then uses [`stats::var()`] to compute the variance. This means that,
#' unlike [`stats::var()`], if `variance()` is passed a matrix or a 2-dimensional
#' array, it will still return the variance ([`stats::var()`] returns the
#' covariance matrix in that case).
#'
#' @seealso [`variance.distribution()`], [`covariance()`]
#'
#' @export
variance <- function(x, ...){
  UseMethod("variance")
}
#' @export
variance.default <- function(x, ...){
  stop(
    "The variance() method is not supported for objects of type ",
    paste(deparse(class(x)), collapse = "")
  )
}
#' @rdname variance
#' @export
variance.numeric <- function(x, ...){
  stats::var(as.vector(x), ...)
}
#' @rdname variance
#' @export
variance.matrix <- function(x, ...){
  diag(stats::cov(x, ...))
}

#' Variance of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Returns the empirical variance of the probability distribution. If the method
#' does not exist, the variance of a random sample will be returned.
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @export
variance.distribution <- function(x, ...){
  apply_dist(x, variance, ..., .ptype = variate_ptype(x))
}

#' Covariance
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' A generic function for computing the covariance of an object.
#'
#' @param x An object.
#' @param ... Additional arguments used by methods.
#'
#' @seealso [`covariance.distribution()`], [`variance()`]
#'
#' @export
covariance <- function(x, ...){
  UseMethod("covariance")
}
#' @export
covariance.default <- function(x, ...){
  stop(
    "The covariance() method is not supported for objects of type ",
    paste(deparse(class(x)), collapse = "")
  )
}
#' @rdname variance
#' @export
covariance.numeric <- function(x, ...){
  stats::cov(x, ...)
}
#' Covariance of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Returns the empirical covariance of the probability distribution. If the
#' method does not exist, the covariance of a random sample will be returned.
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @export
covariance.distribution <- function(x, ...){
  apply_dist(x, covariance, ..., .ptype = list())
}

#' Skewness of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @export
skewness <- function(x, ...) {
  UseMethod("skewness")
}
#' @rdname skewness
#' @export
skewness.distribution <- function(x, ...){
  apply_dist(x, skewness, ..., .ptype = double())
}

#' Kurtosis of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @export
kurtosis <- function(x, ...) {
  UseMethod("kurtosis")
}
#' @rdname kurtosis
#' @export
kurtosis.distribution <- function(x, ...){
  apply_dist(x, kurtosis, ..., .ptype = double())
}

#' Median of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Returns the median (50th percentile) of a probability distribution. This is
#' equivalent to `quantile(x, p=0.5)`.
#'
#' @param x The distribution(s).
#' @param na.rm Unused, included for consistency with the generic function.
#' @param ... Additional arguments used by methods.
#'
#' @importFrom stats median
#' @export
median.distribution <- function(x, na.rm = FALSE, ...){
  apply_dist(x, median, na.rm = na.rm, ..., .ptype = variate_ptype(x))
}

#' Modes of a probability distribution
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Finds the peaks of a distribution's density, or its most likely values if it is
#' discrete.
#'
#' @param x The distribution(s).
#' @param global Should only the highest peak of each distribution be returned?
#' @param n The number of quantiles used to search for the peaks of distributions
#'   without known modes.
#' @param ... Additional arguments used by methods.
#'
#' @return
#' If `global = FALSE`, a list with the modes of each distribution in increasing
#' order. The modes of a multivariate distribution are the rows of a matrix.
#'
#' If `global = TRUE`, the mode of each distribution in the same form as
#' [`median()`][median.distribution]: a numeric vector, or a matrix with one row for
#' each multivariate distribution.
#'
#' @details
#' A mode is a value with a higher density than those around it:
#'
#' * The mode of a flat peak (such as `dist_uniform()`) is its midpoint. If
#'   neighbouring values of a discrete distribution are tied, each is a mode.
#' * Peaks can be at the limits of the support, such as 0 for `dist_exponential()`.
#' * All points with infinite density are modes, such as 0 and 1 for
#'   `dist_beta(0.5, 0.5)`.
#' * Each point mass of a mixed distribution (such as `dist_inflated()`) is a mode.
#'   The global mode is the largest point mass however small it is, as probabilities
#'   can't be compared with densities. If part of it is on the integers (such as a
#'   mixture with `dist_poisson()`), only the most likely integers are modes.
#'
#' The global mode is the lowest one if several are equally high. Modes are `NA` for
#' missing and categorical distributions.
#'
#' @section Accuracy:
#'
#' Modes are found directly from the parameters of many distributions. Otherwise
#' they are found by searching the density between `n` quantiles, which can miss
#' peaks that are narrower than the distance between quantiles. The quantiles of each
#' component are also used for `dist_mixture()`.
#' At most 128 quantiles are used for monotonic transformations of distributions that
#' are known to have one peak.
#'
#' The peaks of `dist_sample()` are from a kernel density estimate, which can have
#' false peaks. These are common for large samples, and in the tails.
#'
#' Only some multivariate distributions are supported, such as
#' `dist_multivariate_normal()`, `dist_multivariate_t()`, and `dist_dirichlet()` if
#' all of its concentrations are above 1.
#'
#' @seealso [`hdr.distribution()`], [`is_dist_unimodal()`]
#'
#' @examples
#' dist <- c(
#'   dist_normal(),
#'   dist_mixture(dist_normal(-3, 1), dist_normal(3, 0.5), weights = c(0.6, 0.4))
#' )
#' modes(dist)
#' modes(dist, global = TRUE)
#'
#' # Both 2 and 3 are equally likely
#' modes(dist_poisson(3))
#'
#' @name modes
#' @export
modes <- function(x, ...) {
  UseMethod("modes")
}

#' @rdname modes
#' @export
modes.distribution <- function(x, global = FALSE, n = 512, ...){
  if (global) return(apply_dist(x, global_mode, n = n, ..., .ptype = variate_ptype(x)))
  out <- apply_dist(x, modes, n = n, ..., .ptype = list())
  miss <- vapply(out, is.null, logical(1L))
  dims <- unique(slot_dims(x))
  k <- if (length(dims) == 1L) dims else max(ncol(variate_ptype(x)), 1L)
  out[miss] <- list(if (k > 1L) matrix(NA_real_, 1L, k, dimnames = list(NULL, variates(x))) else NA_real_)
  if (any(vapply(out, is.matrix, logical(1L)))) out else new_list_of(out, ptype = double())
}

#' Probability intervals of a probability distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' Returns a `hilo` central probability interval with probability coverage of
#' `size`. By default, the distribution's [`quantile()`] will be used to compute
#' the lower and upper bound for a centered interval
#'
#' @param x The distribution(s).
#' @param size The size of the interval (between 0 and 100).
#' @param ... Additional arguments used by methods, such as `kind`.
#'
#' @section Multivariate distributions:
#'
#' There is an interval for each variate, given as the columns of a data frame.
#' The `kind` argument is that of [`quantile()`]:
#'
#' * `kind = "marginal"` (the default) gives the interval of each variate
#'   separately. The probability that all variates are within their intervals is
#'   usually less than `size`.
#' * `kind = "equicoordinate"` gives the same interval for every variate. Its
#'   limits are the equicoordinate quantiles, so it has the largest of the
#'   variates with probability `size`.
#'
#' @seealso [`hdr.distribution()`]
#'
#' @importFrom stats median
#' @export
hilo.distribution <- function(x, size = 95, ...){
  size <- broadcast_arg(size, .ptype = double(), arg = "size")
  broadcast_dist(x, hilo, size = size, ..., .ptype = new_hilo())
}

#' Highest density regions of probability distributions
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The highest density region is the smallest region with probability coverage of
#' `size`. It contains all points where the density is at least some threshold,
#' so it can have several parts if the distribution is multimodal.
#'
#' @param x The distribution(s).
#' @param size The size of the region (between 0 and 100).
#' @param n The number of quantiles used to find the threshold of univariate
#'   distributions. More are used for sizes near 100.
#' @param times The number of random draws used to find the threshold of
#'   multivariate distributions, if it isn't known exactly.
#' @param ... Additional arguments used by methods.
#'
#' @return A `hdr` vector, where each region is described by:
#'
#' * `dist`: the distribution.
#' * `log_threshold`: the log density at the boundary of the region. It is `NA`
#'   if the distribution is missing or has no density.
#' * `level`: the `size` of the region.
#'
#' These can be extracted with `$`. A point is in the region if its log density,
#' `density(dist, at, log = TRUE)`, is at least `log_threshold`. Use
#' [`hilo()`][hilo.hdr] to get the intervals of univariate regions.
#'
#' The region can contain more than `size` if points have equal density. For
#' example, all points of `dist_uniform()` are equally dense, so its region is
#' always the whole support. The intervals from [`hilo()`][hilo.hdr] have the
#' requested coverage, by using only some of the equally dense points.
#'
#' @section Multivariate distributions:
#'
#' There is one region for all of the variates, from their joint density. The
#' threshold is exact for `dist_multivariate_normal()` and
#' `dist_multivariate_t()`. It is estimated from `times` random draws for other
#' distributions, so it changes with the random seed. The standard error of the
#' region's coverage is `sqrt(size * (100 - size) / times)`, which is 0.2
#' percentage points for a 95% region with the default `times`.
#'
#' @seealso [`hilo.hdr()`], [`hilo.distribution()`]
#'
#' @examples
#' hdr(dist_gamma(2, 1), 80)
#'
#' # Multimodal distributions can have several intervals
#' region <- hdr(dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.3, 0.7)))
#' region
#' hilo(region)
#'
#' # The joint region of a multivariate distribution
#' dist <- dist_multivariate_normal(c(x = 1, y = 2), matrix(c(4, 2, 2, 3), 2))
#' region <- hdr(dist, c(50, 95))[[1]]
#' region
#' region$log_threshold
#'
#' # Is a point in each region?
#' density(dist, cbind(3, 3), log = TRUE) >= region$log_threshold
#'
#' @export
hdr.distribution <- function(x, size = 95, n = 512, times = 1e4, ...){
  size <- broadcast_arg(size, .ptype = double(), arg = "size")
  broadcast_dist(x, hdr, size = size, n = n, times = times, ..., .ptype = new_hdr())
}

#' @export
sum.distribution <- function(x, ..., na.rm = FALSE){
  x <- c(x, ...)
  if (na.rm) x <- x[!is.na(x)]
  # Sum the distributions as size 1 `distribution` vectors (`x[[i]]` would be
  # a raw family record, whose arithmetic gives a raw record)
  Reduce(`+`, lapply(seq_along(x), function(i) x[i]))
}

# ------------------------------------------------------------------------
# Ops / Math (container level)
# ------------------------------------------------------------------------
# Arithmetic uses vecvec's own `Ops`/`Math` group methods, which call the
# family-level `Ops.dist_*`/`Math.dist_*` methods once per storage slot (or
# pair of slots), with whole records (and numeric vectors paired by position).

# `is.nan()`/`is.infinite()`/`is.finite()` are their own S3 generics, not
# members of the base R "Math" group (unlike pre-migration, where the old
# `vctrs_vctr`-based `distribution` routed them through vctrs' *own*
# `vec_math()` protocol into `vec_math.distribution()`). Left unhandled here,
# they fall through to `` `is.infinite.vecvec::vecvec` `` etc., which apply
# per storage slot - and a raw family record (a `vctrs_rcrd`) has no
# `vec_math()` support, so that errors. A distribution is never NaN/infinite
# and always finite, matching the old special-casing.
#' @export
is.nan.distribution <- function(x) rep_len(FALSE, length(x))
#' @export
is.infinite.distribution <- function(x) rep_len(FALSE, length(x))
#' @export
is.finite.distribution <- function(x) rep_len(TRUE, length(x))

# ------------------------------------------------------------------------
# vctrs integration
# ------------------------------------------------------------------------

# vecvec's c() stores other inputs as raw slots, so cast them to distributions
# first (numbers become `dist_degenerate()`, `NA` a missing distribution).
# Called as a function, because `S7::method(c, ...) <-` would also assign a
# local `c` in the namespace, masking base::c() for the rest of the package.
S7::`method<-`(c, class_distribution, value = function(..., recursive = FALSE) {
  dots <- list2(...)
  nms <- c_names(dots)
  dots <- lapply(unname(dots), function(d) {
    if (is_distribution(d)) d else vctrs::vec_cast(d, new_dist())
  })
  # vecvec's c() gives a new vector, so the variate names are set afterwards
  vars <- common_variates(dots)
  # Runs of distributions with a single record (the common result of combining
  # many separate distributions) are combined in one step, merging neighbouring
  # records of the same family (as vecvec would, but faster for many records)
  single <- vapply(dots, function(d) {
    length(d) == 1L && length(d@x) == 1L && vctrs::vec_size(d@x[[1L]]) == 1L && !anyNA(d)
  }, logical(1L))
  if (sum(single) > 1L) {
    run <- cumsum(c(TRUE, single[-1L] != single[-length(single)]))
    dots <- unlist(lapply(unname(split(seq_along(dots), run)), function(idx) {
      if (!single[[idx[[1L]]]] || length(idx) == 1L) return(dots[idx])
      recs <- lapply(unname(dots[idx]), function(d) d@x[[1L]])
      list(class_distribution(recs))
    }), recursive = FALSE)
  }
  out <- if (length(dots) == 1L) dots[[1L]] else inject(vecvec_c(!!!dots))
  attr(out, "variates") <- vars
  names(out) <- nms
  out
})

# The names of `c(...)` of the vectors in `dots`, as in base R: the names of
# the inputs, prefixed by the argument names (`c(a = x)` is named `a` for a
# single distribution, and `a1`, `a2`, ... or `a.<name>` otherwise). `NULL`
# when nothing is named.
c_names <- function(dots) {
  outer <- names2(dots)
  inner <- lapply(dots, names)
  if (all(outer == "") && all(vapply(inner, is.null, logical(1L)))) return(NULL)
  unlist(.mapply(function(d, o, i) {
    n <- length(d)
    if (is.null(i)) i <- character(n)
    if (o == "") return(i)
    if (n == 1L && i == "") return(o)
    ifelse(i == "", paste0(o, seq_len(n)), paste(o, i, sep = "."))
  }, list(dots, outer, inner), NULL)) %||% character()
}

# The common type of distributions has the variate names of the inputs which
# have them (see `common_variates()`), as `c()` does.
vec_ptype2_distribution <- function(x, y, ...) {
  new_dist(dimnames = common_variates(list(x, y)))
}
# Casting to a distribution gives it the variate names of `to`, if it has them.
vec_cast_to_distribution <- function(x, to, ...) {
  if (!is_distribution(x)) {
    if (!is.numeric(x)) vctrs::stop_incompatible_cast(x, to, x_arg = "", to_arg = "")
    x <- dist_degenerate(x)
  }
  vars <- variates(to)
  if (!is.null(vars)) attr(x, "variates") <- vars
  x
}
# vecvec's vec_restore() method gives a new vector (without the attributes of
# `to`) when combining distributions, so restore the variate names of `to`
vec_restore_distribution <- function(x, to, ...) {
  out <- utils::getS3method("vec_restore", "vecvec::vecvec", envir = asNamespace("vctrs"))(x, to, ...)
  attr(out, "variates") <- variates(to)
  out
}

# The prototype of a distribution has its variate names, which give the
# variate names of the common type (`vec_ptype2_distribution()`).
vec_ptype_distribution <- function(x, ..., x_arg = "") {
  new_dist(dimnames = variates(x))
}
vec_cast_from_distribution <- function(x, to, ...) {
  if (is.character(to)) return(format(x))
  vctrs::stop_incompatible_cast(x, to, x_arg = "", to_arg = "")
}

#' Test if the object is a distribution
#'
#' @description
#' `r lifecycle::badge('stable')`
#'
#' This function returns `TRUE` for distributions and `FALSE` for all other objects.
#'
#' @param x An object.
#'
#' @return TRUE if the object inherits from the distribution class.
#' @rdname is-distribution
#' @examples
#' dist <- dist_normal()
#' is_distribution(dist)
#' is_distribution("distributional")
#' @export
is_distribution <- function(x) {
  inherits(x, "distribution")
}


#' Check properties of distributions
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' Checks if each distribution has a property. Unlike [`is_distribution()`], these
#' give a result for each distribution in a vector.
#'
#' * `is_dist_symmetric()`: whether the distribution is symmetric around its centre.
#' * `is_dist_unimodal()`: whether the density (or probability mass) never increases
#'   after it has decreased. This includes flat and monotonic densities, such as
#'   `dist_uniform()` and `dist_exponential()`.
#' * `is_dist_discrete()`: whether all of the probability is at individual points.
#' * `is_dist_continuous()`: whether none of the probability is at individual points.
#' * `is_dist_degenerate()`: whether all of the probability is at one point.
#' * `is_dist_multivariate()`: whether the distribution has more than one variate.
#'
#' A distribution can be neither discrete nor continuous, such as
#' `dist_inflated(dist_normal(), 0.2)`, which has a point mass at 0 and a density
#' elsewhere.
#'
#' @param x The distribution(s).
#' @param ... Additional arguments used by methods.
#'
#' @return A logical vector with a value for each distribution, which is `NA` if it
#'   isn't known. This includes missing distributions, and whether multivariate
#'   distributions are symmetric or unimodal.
#'
#' @details
#' Symmetry is checked numerically from quantiles (or probability masses) if it
#' isn't known for the family of the distribution.
#'
#' `is_dist_discrete()` and `is_dist_continuous()` use the type of values in the
#' `support()` of the distribution if they aren't known for its family. A
#' transformation of a continuous distribution is checked numerically for sections
#' where it is flat, such as `floor(dist_normal())`. A `dist_sample()` of numbers
#' with decimals is `NA` for both, as it could be from either type of distribution.
#'
#' Whether a distribution is unimodal is only known for some families, and is `NA`
#' for others such as `dist_mixture()`. [`hdr()`] is faster and more accurate for
#' unimodal distributions. Packages can provide an `is_dist_unimodal()` method for
#' their distributions, which should only be `TRUE` if this is certain.
#'
#' @examples
#' is_dist_symmetric(dist_normal(mu = 5, sigma = 2))
#'
#' # These can depend on the parameters
#' dist <- dist_beta(shape1 = c(2, 2, 0.5), shape2 = c(2, 5, 0.5))
#' is_dist_symmetric(dist)
#' is_dist_unimodal(dist)
#'
#' dist <- c(dist_normal(), dist_poisson(3), dist_inflated(dist_normal(), 0.2))
#' is_dist_discrete(dist)
#' is_dist_continuous(dist)
#'
#' is_dist_degenerate(dist_normal(sigma = c(0, 1)))
#' is_dist_multivariate(dist_multivariate_normal(c(1, 2), diag(2)))
#'
#' @name is_dist
NULL

#' @rdname is_dist
#' @export
is_dist_symmetric <- function(x, ...) {
  UseMethod("is_dist_symmetric")
}

#' @export
is_dist_symmetric.distribution <- function(x, ...) {
  apply_dist(x, is_dist_symmetric, ..., .ptype = logical())
}

#' @rdname is_dist
#' @export
is_dist_unimodal <- function(x, ...) {
  UseMethod("is_dist_unimodal")
}

#' @export
is_dist_unimodal.distribution <- function(x, ...) {
  apply_dist(x, is_dist_unimodal, ..., .ptype = logical())
}

#' @rdname is_dist
#' @export
is_dist_discrete <- function(x, ...) {
  UseMethod("is_dist_discrete")
}

#' @export
is_dist_discrete.distribution <- function(x, ...) {
  apply_dist(x, is_dist_discrete, ..., .ptype = logical())
}

#' @rdname is_dist
#' @export
is_dist_continuous <- function(x, ...) {
  UseMethod("is_dist_continuous")
}

#' @export
is_dist_continuous.distribution <- function(x, ...) {
  apply_dist(x, is_dist_continuous, ..., .ptype = logical())
}

#' @rdname is_dist
#' @export
is_dist_degenerate <- function(x, ...) {
  UseMethod("is_dist_degenerate")
}

#' @export
is_dist_degenerate.distribution <- function(x, ...) {
  apply_dist(x, is_dist_degenerate, ..., .ptype = logical())
}

#' @rdname is_dist
#' @export
is_dist_multivariate <- function(x, ...) {
  UseMethod("is_dist_multivariate")
}

#' @export
is_dist_multivariate.distribution <- function(x, ...) {
  apply_dist(x, is_dist_multivariate, ..., .ptype = logical())
}

#' Check if a distribution is symmetric
#'
#' @description
#' `r lifecycle::badge('deprecated')`
#'
#' Use [`is_dist_symmetric()`] instead.
#'
#' @inheritParams is_dist_symmetric
#'
#' @return A logical vector.
#'
#' @keywords internal
#' @export
has_symmetry <- function(x, ...) {
  lifecycle::deprecate_soft("0.10.0", "has_symmetry()", "is_dist_symmetric()")
  is_dist_symmetric(x, ...)
}

# One distribution per element, which is also used by lapply() and vapply()
#' @export
as.list.distribution <- function(x, ...) lapply(seq_along(x), function(i) x[i])

#' @export
as.character.distribution <- function(x, ...) format(x, ...)

#' @export
Summary.distribution <- function(..., na.rm = FALSE) {
  abort(sprintf("`%s()` is not supported for distributions.", .Generic))
}
