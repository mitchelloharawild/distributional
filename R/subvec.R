#' Unfurl distributions into their variates
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' [subvec::unfurl_longer()] of a distribution vector gives a `class_variates` vector
#' with one position per variate: a multivariate distribution spans as many
#' positions as it has variates, and a univariate distribution takes one
#' position. The joint distributions are kept whole, so the dependence
#' between variates isn't lost. [subvec::furl()] gives back the
#' distributions.
#'
#' Missing distributions take as many positions as each of the other
#' distributions, if these all have the same number of variates, and otherwise
#' one. So [subvec::unfurl_wider()] gives them a row of missing values.
#'
#' The positions refer to the variates of the joint distribution, so
#' subsetting them keeps the joint distribution and its dependence: no
#' marginal distribution is taken unless asked for with [marginals()].
#' Statistics of the positions (such as their [mean()]) are those of the
#' variates of the joint distribution. A distribution can only be furled with
#' all of its variates, in their original order, and only the positions of
#' univariate distributions have a value ([subvec::subvalues()]) of their own.
#' Variates arranged as an array (see [variates()]) are furled in the order of
#' the array, whatever the order of the positions. A regular part of the array,
#' such as one series, furls to the joint distribution of its variates. This is
#' supported for multivariate normal, multivariate t, degenerate and sample
#' distributions, and mixtures and bundles of them.
#'
#' Bundles are the exception. A bundle is the joint distribution of
#' components which are independent of each other (each keeping its own
#' dependence), printed as their product, such as \eqn{N(0, 1) \times MVN[2]}.
#' [marginals()] gives bundles of the marginal distributions. Some of the
#' variates of a bundle can be furled (as the bundle of those components), and
#' the variates of its univariate components have values of their own.
#'
#' Statistics of a `class_variates` vector give a value for each position:
#' the statistic of its variate ([mean()][mean.distribution()], [variance()],
#' [median()][median.distribution()],
#' [skewness()], [kurtosis()], [support()], [hilo()] and [hdr()]). Statistics
#' at a point ([density()][density.distribution()] and `log_density()`, [cdf()]
#' and [quantile()][quantile.distribution()]) take a
#' vector of points aligned with the positions (recycled), so each position is
#' evaluated at its own point, or a list of such vectors, giving a data frame
#' with a column for each. These are the statistics of the variates of the
#' joint distributions, which are also those of their marginal distributions.
#' [generate()] draws from the joint distributions, so the draws of the
#' variates of a distribution keep their dependence.
#'
#' # Arithmetic
#'
#' Arithmetic, maths and summaries of variates keep the dependence between the
#' positions, and the result refers to a new joint distribution of the positions:
#'
#' * Samples ([dist_sample()]) are computed draw by draw, as
#'   the posterior package does. This includes operations between different
#'   samples, which must have the same number of draws. [cumsum()], [cumprod()],
#'   [cummax()] and [cummin()] accumulate along the positions, and [sum()],
#'   [prod()], [min()] and [max()] summarise them as one distribution.
#' * Sums, differences and rescaling of normal distributions (with [cumsum()]
#'   and [sum()]) give their exact joint distribution, and those of the same
#'   multivariate t distribution are also supported.
#' * Other operations are only supported for univariate distributions. Use
#'   samples of the distributions instead, such as
#'   `subvec::unfurl_longer(dist_sample(generate(x, 1000)))`.
#'
#' A multivariate distribution in both operands (with the same parameters) is the
#' same random variable, so `v - v[1]` is the change since the first position.
#' Distributions which are repeated in an unfurled vector are different random
#' variables, such as two series with the same forecasts.
#' Otherwise distributions are independent, including results of earlier
#' operations (other than samples). Comparisons such as `v[2] > v[1]` give the
#' probability as a [dist_bernoulli()].
#'
#' # Arrays of variates
#'
#' For variates arranged as an array, [subvec::unfurl_longer()] and
#' [subvec::unfurl_wider()] unfurl one dimension at a time, and
#' [subvec::unfurl()] unfurls all of them into rows and columns. A position then
#' refers to several variates (a slice of the array, such as one series) until
#' every dimension is unfurled. Statistics of such a position are those of the
#' joint distribution of its variates, as for a furled distribution. Its
#' [mean()][mean.distribution()] and [variance()] are a row of a matrix, points
#' (such as `at`) are a matrix with a column for each of its variates, and its
#' draws are a matrix. Other than the mean, variance and draws, these are
#' supported for the distributions which can be furled in parts.
#'
#' [subvec::unfurl_wider()] gives a data frame with a column for each variate,
#' or for each slice along one dimension of an array of variates.
#' Each column refers to the joint distributions, so it has all of their
#' information. Separate calls of [generate()] for each column are separate
#' draws of the joint distributions, so the draws of different columns are
#' independent. To draw the variates jointly, furl the columns with
#' [subvec::furl_narrower()] first, which gives back the distributions (or
#' positions with all of the columns, if other dimensions are still unfurled).
#' Combining the columns into one vector (as
#' `tidyr::pivot_longer()` does) also treats them as separate distributions.
#'
#' @param ... Passed to [subvec::class_subvec()]: the distributions `x` and
#'   the index `i` locating each variate. Use [subvec::unfurl_longer()] instead.
#'
#' @examples
#' d <- c(
#'   dist_normal(1, 2),
#'   dist_multivariate_normal(list(c(1, 2)), list(matrix(c(4, 2, 2, 3), 2)))
#' )
#' v <- subvec::unfurl_longer(d)
#' v
#' mean(v)
#' variance(v)
#' density(v, at = c(0, 1, 2))
#' quantile(v, p = list(lower = 0.1, upper = 0.9))
#' generate(v, 2)
#'
#' # The variates keep their joint distribution
#' mean(v[c(3, 2)])
#' subvec::furl(v[2:3])
#'
#' # Marginal distributions are taken explicitly
#' subvec::furl(marginals(v[3]))
#'
#' # Slices of an array of variates have joint distributions
#' y <- dist_multivariate_normal(list(1:6), list(diag(6) + 0.5))
#' variates(y) <- list(series = c("A", "B", "C"), measure = c("y1", "y2"))
#' s <- subvec::unfurl_longer(y, margin = "series")
#' s
#' mean(s)
#' density(s, cbind(1, 2))
#'
#' # Dependent samples are computed draw by draw
#' x <- subvec::unfurl_longer(dist_sample(list(matrix(rnorm(300), 100, 3))))
#' sum(exp(x))
#' x[2] > x[1]
#'
#' @importFrom subvec unfurl_longer sv_widths sv_dim sv_dimnames sv_subslice sv_subindex sv_subformat sv_wrap
#' @export
class_variates <- S7::new_class(
  "variates",
  parent = subvec::class_subvec,
  package = "distributional"
)

S7::method(unfurl_longer, class_distribution) <- function(x, ..., margin = NULL) {
  # Missing distributions store the number of variates of the others, if they
  # agree, or else of the named dimensions
  w <- n_variates(x)
  miss <- which(is.na(w))
  vars <- variates(x)
  k <- unique(w[!is.na(w)])
  if (is.list(vars) && length(k) != 1L) {
    k <- prod(lengths(vars)[!vapply(vars, is.null, logical(1L))])
  } else if (!length(k)) {
    k <- length(vars)
  }
  if (length(miss) && length(k) == 1L && k > 1L) {
    x[miss] <- new_dist(placeholder = matrix(NA_real_, length(miss), k), class = "dist_na")
  }
  class_variates(x = set_copies(x, count_copies(x)))
}

# The number of times each multivariate distribution has appeared so far in `x`.
# Samples are always paired by draw, so they aren't counted.
count_copies <- function(x) {
  copy <- rep(1L, length(x))
  slot <- rep(seq_along(x@x), vctrs::list_sizes(x@x))
  at <- which(variate_widths(x) > 1L & !is.na(x) & !(family(x) %in% "sample"))
  if (length(at) < 2L) return(copy)
  id <- unlist(lapply(x@x, vctrs::vec_group_id))
  i <- as.integer(S7::S7_data(x))[at]
  copy[at] <- as.integer(stats::ave(at, slot[i], id[i], FUN = seq_along))
  copy
}

# Store the copy numbers `copy` above 1 in the records of `x`, so that repeated
# distributions are different random variables (see `match_joints()`)
set_copies <- function(x, copy) {
  at <- which(copy > 1L)
  if (!length(at)) return(x)
  slots <- lapply(at, function(i) {
    rec <- dist_elem(x, i)
    vctrs::new_rcrd(
      c(dist_fields_except(rec, ".copy"), list(.copy = copy[i])),
      class = setdiff(class(rec), c("vctrs_rcrd", "vctrs_vctr"))
    )
  })
  x[at] <- class_distribution(slots, variates = variates(x))
  x
}

# The copy number of each distribution in `x`
get_copies <- function(x) {
  copy <- unlist(lapply(x@x, function(s) s[[".copy"]] %||% rep(1L, vctrs::vec_size(s))))
  copy <- copy[as.integer(S7::S7_data(x))]
  copy[is.na(copy)] <- 1L
  copy
}

# Remove the copy numbers of the distributions in `x`
drop_copies <- function(x) {
  if (!any(vapply(x@x, function(s) ".copy" %in% vctrs::fields(s), logical(1L)))) return(x)
  slots <- lapply(x@x, function(s) {
    vctrs::new_rcrd(dist_fields_except(s, ".copy"), class = setdiff(class(s), c("vctrs_rcrd", "vctrs_vctr")))
  })
  class_distribution(slots, as.integer(S7::S7_data(x)), variates = variates(x))
}

# The number of variates of each distribution in `x` (missing distributions
# have one position, unless given more by unfurl_longer())
variate_widths <- function(x) {
  w <- n_variates(x)
  w[is.na(w)] <- 1L
  w
}

S7::method(sv_widths, class_distribution) <- function(x, ...) {
  variate_widths(x)
}

S7::method(sv_dim, class_distribution) <- function(x, ...) {
  lapply(variate_widths(x), variate_dims, vars = variates(x))
}

# The variate names, for the distributions with as many variates
S7::method(sv_dimnames, class_distribution) <- function(x, ...) {
  vars <- variates(x)
  lapply(variate_widths(x), function(w) {
    if (is.list(vars)) {
      if (length(variate_dims(vars, w)) > 1L) vars
    } else if (w == length(vars)) {
      list(vars)
    }
  })
}

# The marginal distribution of variate `j` of distribution `i` of `x`, for
# each position `(i, j)` (none missing), as a distribution vector of
# univariate distributions. Univariate distributions are their own marginal
# distribution.
variate_marginals <- function(x, i, j, ...) {
  if (!length(i)) return(x[0L])
  w <- variate_widths(x)
  multi <- w[i] > 1L & !is.na(x)[i]
  out <- x[i]
  out[is.na(out)] <- NA
  for (k in unique(i[multi])) {
    pos <- which(i == k)
    out[pos] <- record_marginals(dist_elem(x, k), j[pos], ...)
  }
  variates(out) <- NULL
  out
}

#' Marginal distributions
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' `marginals()` replaces each multivariate distribution with a bundle of
#' its marginal distributions: their joint distribution if they were
#' independent, printed as their product (such as \eqn{N(1, 1) \times N(2, 4)}). This
#' removes the dependence between the variates, and keeps the number of
#' distributions and their variates. Univariate distributions are unchanged.
#'
#' The variates of a bundle of univariate distributions have distributions of
#' their own, so the marginal distributions are the values of their unfurled
#' variates: `subvec::subvalues(subvec::unfurl_longer(marginals(x)))`. Unfurled
#' variates can also be used, and keep their positions.
#'
#' Marginal distributions are supported for the multivariate normal (giving
#' [dist_normal()]), multivariate t ([dist_student_t()]), multinomial
#' ([dist_binomial()]), Dirichlet ([dist_beta()]), degenerate, sample
#' ([dist_sample()]), mixture (the mixture of the marginal distributions of its
#' components) and bundle families. It is also supported for [dist_chain()] with
#' known `marginal` distributions.
#'
#' @param x A distribution vector, or a `class_variates` vector (from
#'   [subvec::unfurl_longer()] of a distribution vector).
#' @param ... Unused.
#'
#' @return An object like `x`, with the marginal distributions.
#'
#' @examples
#' d <- c(
#'   dist_normal(1, 2),
#'   dist_multivariate_normal(list(c(1, 2)), list(matrix(c(4, 2, 2, 3), 2)))
#' )
#' m <- marginals(d)
#' m
#'
#' # The marginal distribution of each variate
#' subvec::subvalues(subvec::unfurl_longer(m))
#'
#' # The variates of bundles can be furled on their own
#' v <- marginals(subvec::unfurl_longer(d))
#' subvec::furl(v[3])
#'
#' @export
marginals <- function(x, ...) {
  UseMethod("marginals")
}

#' @export
marginals.distribution <- function(x, ...) {
  check_dots_empty()
  k <- n_variates(x)
  for (i in which(k > 1L & !is.na(x))) {
    m <- record_marginals(dist_elem(x, i), seq_len(k[i]))
    x[i] <- do.call(bundle, lapply(seq_len(k[i]), function(j) m[j]))
  }
  x
}

#' @method marginals distributional::variates
#' @export
`marginals.distributional::variates` <- function(x, ...) {
  check_dots_empty()
  # This keeps the number of variates, so the positions are unchanged
  x@x <- set_copies(marginals(x@x), get_copies(x@x))
  x
}

# Variates of multivariate normals are shown with their mean and variance, such
# as `MVN[2](0, 1)` for the second variate. Steps of chains with
# known marginal distributions are shown as these, with an arrow as they are dependent.
S7::method(sv_subformat, class_distribution) <- function(x, i, j, ...) {
  out <- S7::method(sv_subformat, S7::class_any)(x, i, j, ...)
  for (k in unique(i[family(x)[i] %in% c("mvnorm", "chain")])) {
    at <- which(i == k)
    rec <- dist_elem(x, k)
    if (!inherits(rec, c("dist_mvnorm", "dist_chain_marginal"))) next
    marginal <- format(record_marginals(rec, j[at]), ...)
    out[at] <- if (inherits(rec, "dist_chain")) {
      paste0(if (is_utf8_output()) "\u2192" else ">", marginal)
    } else {
      paste0("MVN", sub("^MVN\\[[^]]*\\]", "", out[at]), sub("^N", "", marginal))
    }
  }
  out
}

# Distributions can be furled with all of their variates, in order. Bundles
# can also be furled with some of their variates, as the bundle of those
# components. Other multivariate distributions would need their marginal
# distribution, which marginals() gives explicitly.
#
# Variates arranged as an array are always furled in the order of the array, and
# a regular part of it is the joint distribution of those variates.
S7::method(sv_subslice, class_distribution) <- function(x, i, j, ...) {
  x <- drop_copies(x)
  g <- subvec::sv_subslice_groups(i, j)
  if (!length(g$i)) return(x[0L])
  w <- variate_widths(x)
  vars <- variates(x)
  miss <- is.na(x)
  dims <- lapply(w[g$i], variate_dims, vars = vars)
  shaped <- lengths(dims) > 1L
  g$j <- .mapply(function(j, s) if (s) sort(j) else as.integer(j), list(g$j, shaped), NULL)
  partial <- !unlist(.mapply(function(i, j) identical(j, seq_len(w[i])), g, NULL))
  # The variates kept along each dimension, if they are a regular part
  kept <- .mapply(function(j, d) {
    at <- arrayInd(j, d)
    at <- lapply(seq_along(d), function(m) sort(unique(at[, m])))
    if (prod(lengths(at)) == length(j)) at
  }, list(g$j, dims), NULL)

  out <- .mapply(function(i, j, partial, shaped, kept) {
    if (miss[i] && w[i] > 1L) return(x[NA_integer_])
    if (!partial) return(x[i])
    rec <- dist_elem(x, i)
    if (inherits(rec, "bundle")) return(bundle_slice(rec, j))
    if (shaped && !is.null(kept)) {
      return(if (length(j) == 1L) record_marginals(rec, j, ...) else joint_marginal(rec, j, ...))
    }
    abort(c(
      sprintf(
        "Can't furl variate%s %s of `%s`: only %s can be furled.",
        if (length(j) == 1L) "" else "s", paste(j, collapse = ", "), format(x[i]),
        if (shaped) "a regular part of the array of its variates" else "all of its variates, in order,"
      ),
      i = "Use `marginals()` for the marginal distributions of the variates."
    ))
  }, list(g$i, g$j, partial, shaped, kept), NULL)
  if (!any(partial)) return(do.call(c, out))

  # The variate names of `x` aren't those of part of its variates
  out <- do.call(c, lapply(out, `variates<-`, NULL))
  if (any(partial & !shaped) || any(vapply(kept[shaped], is.null, logical(1L)))) return(out)
  # Dimensions where the distributions differ in their variates aren't named
  sliced <- lapply(seq_along(vars), function(m) {
    nms <- unique(lapply(kept[shaped], function(at) vars[[m]][at[[m]]]))
    if (length(nms) == 1L) nms[[1L]]
  })
  names(sliced) <- names(vars)
  if (sum(vapply(sliced, is.null, logical(1L))) <= 1L) variates(out) <- sliced
  out
}

# A position's value is its distribution when it is univariate, or a
# univariate component of a bundle. A variate of another multivariate
# distribution has no distribution of its own (its marginal distribution is
# given explicitly by marginals()).
S7::method(sv_subindex, class_distribution) <- function(x, i, j, ...) {
  if (!length(i)) return(x[0L])
  w <- variate_widths(x)
  multi <- which(w[i] > 1L & !is.na(x)[i])
  own <- vapply(multi, function(k) {
    rec <- dist_elem(x, i[k])
    inherits(rec, "bundle") && bundle_has_value(rec, j[k])
  }, logical(1L))
  if (!all(own)) {
    bad <- multi[!own][1L]
    abort(c(
      sprintf("Can't take variate %s of `%s` on its own.", j[bad], format(x[i[bad]])),
      i = "Use `marginals()` for the marginal distributions of the variates."
    ), class = "distributional_error_joint_variate")
  }
  variate_marginals(x, i, j)
}

# A variate without a value of its own is itself, still in its joint
# distribution (so tibbles with matrices of variates can be printed), and so is
# a slice of an array of variates
#' @method [[ distributional::variates
#' @export
`[[.distributional::variates` <- function(x, i, ...) {
  if (!is.null(subvec::sv_margin(x))) return(x[i])
  tryCatch(NextMethod(), distributional_error_joint_variate = function(e) x[i])
}

# Numbers (as degenerate distributions) and univariate distributions combine
# with the variates; multivariate distributions don't (they are furled).
S7::method(sv_wrap, class_distribution) <- function(x, value, ...) {
  if (is.numeric(value)) return(dist_degenerate(value))
  if (inherits(value, "distribution") && all(variate_widths(value) == 1L)) {
    return(value)
  }
  NULL
}

# A matrix of a statistic with a row per distribution and a column per
# variate, from the result of a `distribution` method (a vector for
# univariate distributions, a matrix for multivariate ones, or a list of
# these for distributions with different numbers of variates). `k` is the
# number of variates of the widest distribution.
variate_matrix <- function(res, k) {
  if (is.list(res)) {
    # Distributions with different numbers of variates, padded with `NA`
    res <- lapply(res, as.vector)
    return(do.call(rbind, lapply(res, function(r) `length<-`(r, k))))
  }
  if (is.matrix(res)) return(unname(res))
  # Missing distributions have one value for all of their variates
  matrix(as.vector(res), nrow = length(res), ncol = k)
}

#' @method mean distributional::variates
#' @export
`mean.distributional::variates` <- subvec::sv_apply_fn(
  function(x, ...) variate_matrix(mean(x, ...), max(variate_widths(x))),
  .part = subvec::sv_part_matrix
)

#' @method variance distributional::variates
#' @export
`variance.distributional::variates` <- subvec::sv_apply_fn(
  function(x, ...) variate_matrix(variance(x, ...), max(variate_widths(x))),
  .part = subvec::sv_part_matrix
)

# The marginal distribution of the variate at each position of `x`, or the joint
# distribution of its variates for slices of an array, as a distribution vector.
# These are simulated for chains with unknown marginal distributions.
position_marginals <- function(x) {
  out <- if (is.null(subvec::sv_margin(x))) {
    subvec::sv_apply(x, identity, .part = function(x, i, j) variate_marginals(x, i, j, simulate = TRUE))
  } else {
    subvec::sv_furl_each(x, simulate = TRUE)
  }
  # Without any (non-missing) positions, there may be no distributions
  if (!inherits(out, "distribution")) out <- vec_init(new_dist(), length(x))
  out
}

# A statistic of each position, from the marginal distribution of its variate
# (the positions keep their joint distribution: the marginal distributions are
# only used to compute the statistic).
variates_stat <- function(.f) {
  force(.f)
  function(x, ...) .f(position_marginals(x), ...)
}

# A statistic `.f` of each position at a point (`at`, `q` or `p`): a vector
# of points aligned with the positions (recycled) gives a value for each
# position, and a list of such vectors gives a data frame with a column for
# each. Slices of an array of variates take points as furled distributions do.
variates_stat_at <- function(x, .f, at, ..., arg) {
  m <- position_marginals(x)
  if (!is.null(subvec::sv_margin(x))) return(.f(m, at, ...))
  if (is.list(at) && !is.data.frame(at)) {
    at <- lapply(at, vec_recycle, size = length(x), x_arg = arg)
    return(.f(m, at, ...))
  }
  at <- vec_recycle(at, length(x), x_arg = arg)
  .f(m, list(at), ...)[[1L]]
}

#' @method density distributional::variates
#' @export
`density.distributional::variates` <- function(x, at, ...) {
  variates_stat_at(x, density, at, ..., arg = "at")
}

#' @method log_density distributional::variates
#' @export
`log_density.distributional::variates` <- function(x, at, ...) {
  variates_stat_at(x, log_density, at, ..., arg = "at")
}

#' @method cdf distributional::variates
#' @export
`cdf.distributional::variates` <- function(x, q, ...) {
  variates_stat_at(x, cdf, q, ..., arg = "q")
}

#' @method quantile distributional::variates
#' @export
`quantile.distributional::variates` <- function(x, p, ...) {
  variates_stat_at(x, quantile, p, ..., arg = "p")
}

#' @method median distributional::variates
#' @export
`median.distributional::variates` <- variates_stat(median)

#' @method skewness distributional::variates
#' @export
`skewness.distributional::variates` <- variates_stat(skewness)

#' @method kurtosis distributional::variates
#' @export
`kurtosis.distributional::variates` <- variates_stat(kurtosis)

#' @method support distributional::variates
#' @export
`support.distributional::variates` <- function(x, ...) {
  out <- subvec::sv_apply(x, identity, .part = function(x, i, j) {
    out <- vec_init(new_support_region(), length(i))
    multi <- variate_widths(x)[i] > 1L & !is.na(x)[i]
    variates(x) <- NULL
    out[!multi] <- support(x[i[!multi]])
    for (k in unique(i[multi])) {
      pos <- which(i == k)
      out[pos] <- variate_supports(dist_elem(x, k), j[pos], ...)
    }
    out
  })
  # Slices of an array have the support of each of their variates
  if (is.list(out) && !inherits(out, "support_region")) {
    out <- vec_c(!!!lapply(out, function(s) if (is.null(s)) vec_init(new_support_region(), 1L) else support_join(s)))
  }
  # Without any (non-missing) positions, there are no supports
  if (!inherits(out, "support_region")) out <- vec_init(new_support_region(), length(x))
  out
}

#' @method hilo distributional::variates
#' @export
`hilo.distributional::variates` <- variates_stat(hilo)

#' @method hdr distributional::variates
#' @export
`hdr.distributional::variates` <- variates_stat(hdr)

# Draws of each position, drawn jointly from the distribution of its variate
# (so the draws of the variates of a distribution keep their dependence). Slices
# of an array of variates have a matrix of draws, with a column for each variate.
#' @method generate distributional::variates
#' @export
`generate.distributional::variates` <- function(x, times, ...) {
  out <- subvec::sv_apply(
    x,
    function(d) {
      .mapply(function(g, k) {
        # Missing distributions draw nothing, or a missing value for each draw
        if (is.matrix(g)) return(g)
        g <- g %||% rep(NA_real_, times)
        matrix(g, nrow = length(g), ncol = k)
      }, list(generate(d, times, ...), variate_widths(d)), NULL)
    },
    .part = subvec::sv_part_cols
  )
  if (is.null(subvec::sv_margin(x)) || !is.list(out)) return(out)
  lapply(out, function(g) if (!is.null(g)) do.call(cbind, g))
}
