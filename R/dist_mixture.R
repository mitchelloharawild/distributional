#' Create a mixture of distributions
#'
#' @description
#' `r lifecycle::badge('maturing')`
#'
#' A mixture distribution combines multiple component distributions with
#' specified weights. Two types of mixture are supported:
#'
#' - **Probability mixture** (`type = "probability"`, the default): the CDF is
#'   a weighted average of the component CDFs. Also known as *linear pooling*.
#'
#' - **Quantile mixture** (`type = "quantile"`): the quantile function is a
#'   weighted average of the component quantile functions. Also known as
#'   *Vincentization*.
#'
#' @param ... Distributions to be used in the mixture. Either:
#'
#'   - Distribution vectors, where each argument is a component of every mixture.
#'     The first mixture combines the first distribution of each argument, and so
#'     on. Use `!!!` to give the components as a list.
#'   - One list of distribution vectors, where each element has all of the
#'     components of one mixture. The mixtures can have different numbers of
#'     components. Use `NA` for a missing mixture.
#' @param weights Non-negative weights that sum to 1 for each mixture, with a
#'   weight for each component. Each weight \eqn{w_i} represents the probability
#'   that a random draw comes from the \eqn{i}-th component distribution. Either:
#'
#'   - `NULL` (the default) for equal weights.
#'   - A numeric vector, which is used by every mixture.
#'   - A list of numeric vectors, or a matrix with a row for each mixture, for
#'     different weights in each mixture.
#' @param type `"probability"` (default) for a probability mixture or
#'   `"quantile"` for a quantile mixture (Vincentization). Quantile mixtures
#'   only support univariate component distributions.
#'
#' @details
#'
#'   In the following, let \eqn{X} be a mixture random variable composed
#'   of \eqn{K} component distributions \eqn{F_1, F_2, \ldots, F_K} with
#'   corresponding weights \eqn{w_1, w_2, \ldots, w_K} where
#'   \eqn{\sum_{i=1}^K w_i = 1} and \eqn{w_i \geq 0} for all \eqn{i}.
#'
#'   ## Probability mixture (`type = "probability"`)
#'
#'   **Support**: The union of the supports of all component distributions
#'
#'   **Mean**:
#'
#'   For univariate mixtures:
#'   \deqn{
#'     E(X) = \sum_{i=1}^K w_i \mu_i
#'   }{
#'     E(X) = sum_{i=1}^K w_i * mu_i
#'   }
#'
#'   where \eqn{\mu_i} is the mean of the \eqn{i}-th component distribution.
#'
#'   For multivariate mixtures:
#'   \deqn{
#'     E(\mathbf{X}) = \sum_{i=1}^K w_i \boldsymbol{\mu}_i
#'   }{
#'     E(X) = sum_{i=1}^K w_i * mu_i
#'   }
#'
#'   where \eqn{\boldsymbol{\mu}_i} is the mean vector of the \eqn{i}-th
#'   component distribution.
#'
#'   **Variance**:
#'
#'   For univariate mixtures:
#'   \deqn{
#'     \text{Var}(X) = \sum_{i=1}^K w_i (\mu_i^2 + \sigma_i^2) - \left(\sum_{i=1}^K w_i \mu_i\right)^2
#'   }{
#'     Var(X) = sum_{i=1}^K w_i * (mu_i^2 + sigma_i^2) - (sum_{i=1}^K w_i * mu_i)^2
#'   }
#'
#'   where \eqn{\sigma_i^2} is the variance of the \eqn{i}-th component
#'   distribution.
#'
#'   **Covariance**:
#'
#'   For multivariate mixtures:
#'   \deqn{
#'     \text{Cov}(\mathbf{X}) = \sum_{i=1}^K w_i \left[ (\boldsymbol{\mu}_i - \bar{\boldsymbol{\mu}})(\boldsymbol{\mu}_i - \bar{\boldsymbol{\mu}})^T + \boldsymbol{\Sigma}_i \right]
#'   }{
#'     Cov(X) = sum_{i=1}^K w_i * [ (mu_i - mu_bar)(mu_i - mu_bar)^T + Sigma_i ]
#'   }
#'
#'   where \eqn{\bar{\boldsymbol{\mu}} = \sum_{i=1}^K w_i \boldsymbol{\mu}_i}
#'   is the overall mean vector and \eqn{\boldsymbol{\Sigma}_i} is the
#'   covariance matrix of the \eqn{i}-th component distribution.
#'
#'   **Probability density/mass function (p.d.f/p.m.f)**:
#'
#'   \deqn{
#'     f(x) = \sum_{i=1}^K w_i f_i(x)
#'   }{
#'     f(x) = sum_{i=1}^K w_i * f_i(x)
#'   }
#'
#'   where \eqn{f_i(x)} is the density or mass function of the \eqn{i}-th
#'   component distribution.
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   For univariate mixtures:
#'   \deqn{
#'     F(x) = \sum_{i=1}^K w_i F_i(x)
#'   }{
#'     F(x) = sum_{i=1}^K w_i * F_i(x)
#'   }
#'
#'   where \eqn{F_i(x)} is the c.d.f. of the \eqn{i}-th component
#'   distribution.
#'
#'   For multivariate mixtures, the c.d.f. is approximated numerically.
#'
#'   **Quantile function**:
#'
#'   For univariate probability mixtures, the quantile function has no closed
#'   form and is computed numerically by inverting the c.d.f. using root-finding
#'   ([stats::uniroot()]).
#'
#'   For multivariate mixtures, quantiles are not yet implemented.
#'
#'   ## Quantile mixture (`type = "quantile"`)
#'
#'   Also known as a *Vincent average* or *Vincentization*, only univariate
#'   component distributions are supported.
#'
#'   **Quantile function** (closed form):
#'   \deqn{
#'     Q(p) = \sum_{i=1}^K w_i Q_i(p)
#'   }{
#'     Q(p) = sum_{i=1}^K w_i * Q_i(p)
#'   }
#'
#'   where \eqn{Q_i(p)} is the quantile function of the \eqn{i}-th component
#'   distribution.
#'
#'   **Cumulative distribution function**: computed numerically by inverting
#'   \eqn{Q(p)} via [stats::uniroot()].
#'
#'   **Probability density function**: derived analytically from the quantile
#'   function. For \eqn{p = F(x)}:
#'   \deqn{
#'     f(x) = \frac{1}{Q'(p)} = \frac{1}{\sum_{i=1}^K w_i / f_i(Q_i(p))}
#'   }{
#'     f(x) = 1 / sum_{i=1}^K w_i / f_i(Q_i(p))
#'   }
#'
#'   **Mean**: \eqn{E(X) = \sum_{i=1}^K w_i \mu_i} (identical to the
#'   probability mixture mean).
#'
#'   **Variance**: computed numerically as
#'   \eqn{\int_0^1 Q(p)^2 \, dp - \left(E(X)\right)^2}.
#'
#' @seealso [stats::uniroot()], [vctrs::vec_unique_count()]
#'
#' @examples
#' # Probability mixture of two normal distributions (default)
#' dist <- dist_mixture(dist_normal(0, 1), dist_normal(5, 2), weights = c(0.3, 0.7))
#' dist
#'
#' mean(dist)
#' variance(dist)
#'
#' density(dist, 2)
#' cdf(dist, 2)
#' quantile(dist, 0.5)
#'
#' generate(dist, 10)
#'
#' # Quantile mixture (Vincentization) of two normal distributions
#' vdist <- dist_mixture(
#'   dist_normal(0, 1), dist_normal(5, 2),
#'   weights = c(0.3, 0.7), type = "quantile"
#' )
#' vdist
#'
#' mean(vdist)
#' variance(vdist)
#'
#' density(vdist, 2)
#' cdf(vdist, 2)
#' quantile(vdist, 0.5)
#'
#' # Different weights for each mixture
#' dist_mixture(
#'   dist_normal(0, 1), dist_normal(1:2, 2),
#'   weights = list(c(0.3, 0.7), c(0.9, 0.1))
#' )
#'
#' # One mixture of all the distributions in a vector
#' x <- c(dist_normal(0, 1), dist_normal(5, 2), dist_gamma(2, 1))
#' dist_mixture(list(x), weights = c(0.5, 0.2, 0.3))
#'
#' # Change the components of mixtures, and combine them again
#' p <- parameters(dist)
#' p$dist
#' dist_mixture(lapply(p$dist, function(x) x + 1), weights = p$w)
#'
#' @name dist_mixture
#' @export
dist_mixture <- function(..., weights = NULL, type = c("probability", "quantile")) {
  type <- match.arg(type)
  dist <- dots_list(...)

  # A list has the components of each mixture. Otherwise, each argument is a
  # component of every mixture.
  if (length(dist) == 1L && is_bare_list(dist[[1L]])) {
    return(mixture_from_list(dist[[1L]], weights, type))
  }

  check_mixture_dots(dist)
  dist <- unname(dist)
  hint <- if (length(dist) == 1L && vec_size(dist[[1L]]) > 1L) {
    "To mix the elements of a vector {.code x}, use {.code dist_mixture(list(x))}."
  }
  weights <- mixture_weights(weights, length(dist), hint)

  # Recycle the components to a common length, then build the `distribution`
  # vector of components for each output position.
  check_weights_size(length(weights), vec_size_common(!!!dist), rlang::current_env())
  n <- vec_size_common(!!!dist, weights)
  dist <- vec_recycle_common(!!!dist, .size = n)
  new_mixture(
    mixture_components(dist, n), vec_recycle(weights, n), type,
    dimnames = mixture_variates(dist)
  )
}

# Mixtures from a list with a vector of components for each mixture, which is the
# format of `parameters(<dist_mixture>)$dist`
mixture_from_list <- function(x, weights, type, call = rlang::caller_env()) {
  x <- unname(x)
  null <- vapply(x, is.null, logical(1L))
  if (any(null)) {
    cli::cli_abort(
      c(
        "The components of a mixture must not be {.code NULL}.",
        param_bullets(sprintf("Element %i is `NULL`.", which(null))),
        "i" = "Use {.code NA} for a missing distribution.",
        "i" = "{.fn parameters} gives {.code NULL} for missing distributions, and for distributions which aren't mixtures."
      ),
      call = call
    )
  }
  # A length 1 `NA` is a missing distribution, as in lists of other parameters
  missing <- vapply(x, function(d) is.atomic(d) && length(d) == 1L && is.na(d), logical(1L))
  # This is much faster than `assert_distribution()` for thousands of mixtures
  ok <- missing | vapply(x, is_distribution, logical(1L))
  if (!all(ok)) {
    cli::cli_abort(
      c(
        "A list of components must have a distribution vector for each mixture.",
        param_bullets(sprintf("Element %i is %s.", which(!ok), vapply(x[!ok], obj_type, character(1L)))),
        "i" = if (any(vapply(x[!ok], is.list, logical(1L)))) {
          "Combine the components of each mixture with {.fn c}, not {.fn list}."
        }
      ),
      call = call
    )
  }

  # The weights of missing mixtures aren't used, so any number are allowed
  k <- lengths(x)
  if (any(k == 0L)) {
    cli::cli_abort(
      c(
        "A mixture must have at least one component.",
        param_bullets(sprintf("Element %i is empty.", which(k == 0L)))
      ),
      call = call
    )
  }
  k[missing] <- NA_integer_
  hint <- if (length(x) > 1L && all(k == 1L, na.rm = TRUE)) c(
    "Each element of a list has the components of one mixture.",
    "To use each element of a list {.code x} as a component, use {.code dist_mixture(!!!x)}."
  )
  weights <- mixture_weights(weights, k, hint, call = call)
  n <- vec_size_common(x, weights)
  x <- vec_recycle(x, n)
  weights <- vec_recycle(weights, n)
  missing <- vec_recycle(missing, n)
  if (all(missing) && n > 0L) return(vec_rep(dist_missing(1L), n))

  out <- new_mixture(
    lapply(x[!missing], mixture_compact), weights[!missing], type,
    dimnames = mixture_variates(x[!missing]), call = call
  )
  if (!any(missing)) return(out)
  i <- rep(NA_integer_, n)
  i[!missing] <- seq_len(sum(!missing))
  vec_slice(out, i)
}

new_mixture <- function(comps, weights, type, dimnames, call = rlang::caller_env()) {
  if (type == "quantile") {
    if (length(comps) > 0L && any(mixture_dims(comps) > 1L)) {
      cli::cli_abort("Quantile mixtures only support univariate distributions.", call = call)
    }
    return(new_dist(dist = comps, w = weights, class = "dist_q_mixture"))
  }
  new_dist(dist = comps, w = weights, class = "dist_mixture", dimnames = dimnames)
}

# The components stored in one slot have the same number of variates
mixture_dims <- function(comps) {
  slots <- mixture_flatten(comps)@x
  vapply(slots, function(d) as.integer(dim(vec_slice(d, 1L))), integer(1L))
}

# A mixture has the variate names of its components, if they are all the same
mixture_variates <- function(dist) {
  dn <- unique(lapply(dist, variates))
  if (length(dn) == 1L) dn[[1L]]
}

is_bare_list <- function(x) is.list(x) && !is.data.frame(x) && !is_distribution(x)

obj_type <- function(x) if (is.list(x) && !is.data.frame(x)) "a list" else paste0("<", vec_ptype_full(x), ">")

check_mixture_dots <- function(dist, call = rlang::caller_env()) {
  if (length(dist) == 0L) {
    cli::cli_abort("A mixture must have at least one component.", call = call)
  }
  ok <- vapply(dist, is_distribution, logical(1L))
  if (all(ok)) return(invisible(dist))
  # Named arguments are often misspelled, such as `weight = c(0.5, 0.5)`
  nm <- names(dist) %||% rep("", length(dist))
  arg <- ifelse(nm == "", sprintf("Component %i", seq_along(dist)), sprintf("`%s`", nm))
  type <- vapply(dist[!ok], function(d) if (is.null(d)) "`NULL`" else obj_type(d), character(1L))
  cli::cli_abort(
    c(
      "The components of a mixture must be distributions.",
      param_bullets(sprintf("%s is %s.", arg[!ok], type)),
      "i" = if (any(vapply(dist, is_bare_list, logical(1L)))) {
        "A list with the components of each mixture must be the only argument in {.arg ...}."
      }
    ),
    call = call
  )
}

# A list with the weights of each mixture, from a vector (used by every mixture),
# a matrix with a row for each mixture, or a list. `k` is the number of
# components, which is `NA` for a missing mixture.
mixture_weights <- function(weights, k, hint = NULL, call = rlang::caller_env()) {
  if (is.null(weights)) {
    return(lapply(k, function(k) if (is.na(k)) NA_real_ else rep(1 / k, k)))
  }
  if (is.data.frame(weights)) {
    cli::cli_abort(
      "{.arg weights} can't be a data frame. Use a matrix with a row for each mixture, or a list.",
      call = call
    )
  }
  each <- is.list(weights) || is.matrix(weights)
  if (is.matrix(weights)) weights <- vec_chop(unname(weights))
  if (!is.list(weights)) weights <- list(weights)
  weights <- unname(weights)
  n <- length(weights)
  check_weights_size(n, length(k), call)

  size <- if (length(k) == 1L) n else length(k)
  k <- rep_len(k, size)
  n_w <- rep_len(lengths(weights), size)
  bad <- which(!is.na(k) & n_w != k)
  if (length(bad)) {
    s <- function(n) ifelse(n == 1L, "", "s")
    found <- sprintf("%i weight%s for %i component%s", n_w[bad], s(n_w[bad]), k[bad], s(k[bad]))
    found <- if (size == 1L) {
      sprintf("There %s %s.", ifelse(n_w[bad] == 1L, "is", "are"), found)
    } else {
      sprintf("Mixture %i has %s.", bad, found)
    }
    # The hints are for one vector of weights, which was meant for other components
    if (each) hint <- NULL
    cli::cli_abort(
      c(
        "{.arg weights} must have a weight for each component of the mixture.",
        param_bullets(found),
        if (length(hint)) rlang::set_names(hint, rep_len("i", length(hint)))
      ),
      call = call
    )
  }

  used <- if (n == 1L) !all(is.na(k)) else !is.na(k)
  weights[used] <- lapply(weights[used], function(w) {
    w <- vec_cast(as.vector(w), double(), x_arg = "weights", call = call)
    # A mixture with only missing weights is allowed, and has missing statistics
    if (!all(is.na(w))) check_mixture_weights(w, call = call)
    w
  })
  weights
}

# `n` sets of weights are for `size` mixtures, where either can be recycled
check_weights_size <- function(n, size, call) {
  if (n == 1L || size == 1L || n == size) return(invisible())
  cli::cli_abort(
    c(
      "{.arg weights} must have weights for each mixture.",
      "x" = "There are weights for {n} mixture{?s}, but components for {size} mixture{?s}."
    ),
    call = call
  )
}

check_mixture_weights <- function(weights, call = rlang::caller_env()) {
  if (anyNA(weights)) {
    cli::cli_abort("The weights of a mixture must either all be missing, or have no missing values.", call = call)
  }
  if (!abs(sum(weights) - 1) < sqrt(.Machine$double.eps)) {
    cli::cli_abort(
      c("Weights of a mixture model must sum to 1.", "x" = "The sum is {signif(sum(weights), 4)}."),
      call = call
    )
  }
  if (any(weights < 0)) {
    cli::cli_abort("All weights in a mixture model must be non-negative.", call = call)
  }
  invisible(weights)
}

# A list with the components of each mixture, from a list with a vector for each
# component. The components are stored without variate names, as these may differ
# between components.
mixture_components <- function(dist, n) {
  # If the components are all from one family they can be split by mixture in one
  # step, which is much faster than splitting them into single distributions.
  # This is only for parameters which are vectors, as others (such as arrays or
  # distributions) can have different shapes or types.
  simple <- vapply(dist, function(d) {
    length(d@x) == 1L && !anyNA(as.integer(vecvec:::vv_index(d))) &&
      all(vapply(vec_proxy(d@x[[1L]]), function(p) is.atomic(p) && is.null(dim(p)), logical(1L)))
  }, logical(1L))
  if (all(simple) && length(unique(lapply(dist, function(d) vec_ptype(d@x[[1L]])))) == 1L) {
    slot <- vec_c(!!!lapply(dist, function(d) {
      vec_slice(d@x[[1L]], as.integer(vecvec:::vv_index(d)))
    }))
    rows <- lapply(seq_len(n), function(i) seq.int(i, by = n, length.out = length(dist)))
    return(lapply(vec_chop(slot, rows), function(x) class_distribution(list(x))))
  }
  parts <- lapply(dist, dist_chop)
  lapply(seq_len(n), function(i) class_distribution(lapply(parts, `[[`, i)))
}

# Drop variate names, and any parameters that aren't used by `x`. A slice of a
# vector (such as from a grouped data frame) may hold the parameters of all of it.
mixture_compact <- function(x) {
  i <- as.integer(vecvec:::vv_index(x))
  if (length(x@x) == 1L && !anyNA(i)) {
    return(class_distribution(list(vec_slice(x@x[[1L]], i))))
  }
  class_distribution(dist_chop(x))
}

# ---- Helpers -----------------------------------------------------------------

# A mixture record holds a list of `distribution` vectors (the K components of
# each mixture) and a list of weights, both ragged. All of the components are
# flattened into a single `distribution` vector, so that each family's methods
# are called once with every component of every mixture. `idx` maps each
# component back to its mixture. The fields are read with `field()`, as `[[`
# unwraps a size 1 list field.
mixture_parts <- function(x) {
  comps <- field(x, "dist")
  w <- field(x, "w")
  list(
    flat = mixture_flatten(comps),
    w = unlist(w, use.names = FALSE),
    idx = rep(seq_along(w), lengths(w)),
    n = length(w),
    comps = comps,
    w_list = w
  )
}

# Split `x` into a list of single distributions without variate names, which each
# have only their own parameters. `vec_chop()` would give each of them the
# parameters of all of `x`, which are then copied when they are combined.
dist_chop <- function(x) {
  rows <- unlist(lapply(x@x, vec_chop), recursive = FALSE)
  lapply(as.integer(vecvec:::vv_index(x)), function(i) {
    if (is.na(i)) class_distribution(list(), NA_integer_) else class_distribution(rows[i])
  })
}

# Combine the components of every mixture into one vector. Broadcasting repeats
# a mixture's components as the same object, so each run of repeated components
# is only included once. `class_distribution()` combines all of the components
# at once, where `vec_c()` finds the common type of each pair of mixtures.
mixture_flatten <- function(comps) {
  n <- length(comps)
  if (n < 2L) return(comps[[1L]])
  new_run <- c(TRUE, !vapply(2:n, function(i) identical(comps[[i]], comps[[i - 1L]]), logical(1L)))
  sizes <- lengths(comps)
  starts <- cumsum(c(0L, sizes[new_run]))[cumsum(new_run)]
  class_distribution(comps[new_run], rep(starts, sizes) + sequence(sizes))
}

# Repeat the broadcast argument (size `n` or 1) for each of the components
mixture_arg <- function(arg, idx) {
  vec_slice(arg, if (vec_size(arg) == 1L) rep_len(1L, length(idx)) else idx)
}

# Weighted sum of the components' values (a vector or a matrix with a row for
# each component) in each mixture
mixture_sum <- function(v, parts) {
  out <- rowsum(parts$w * v, parts$idx, reorder = FALSE)
  if (is.matrix(v)) {
    dimnames(out) <- NULL
    out
  } else {
    as.vector(out)
  }
}

# Call the generic `.f` on the flattened components without a broadcast argument
mixture_apply <- function(parts, .f, ...) {
  apply_slots(parts$flat, .f, list2(...))
}

mixture_dim <- function(x) {
  dim(dist_elem(field(x, "dist")[[1L]], 1L))
}

mixture_family <- function(object, fam, recursive = FALSE, ...) {
  if (!recursive) return(rep_len(fam, vec_size(object)))
  comps <- field(object, "dist")
  if (vec_size(object) != 1L) {
    return(lapply(vec_seq_along(object), function(i) {
      family(vec_slice(object, i), recursive = TRUE)
    }))
  }
  list(family = fam, dist = unname(family(comps[[1L]], recursive = TRUE)))
}

mixture_format <- function(x, fam, width, ...) {
  comps <- field(x, "dist")
  w <- field(x, "w")
  vapply(seq_along(w), function(i) {
    # Each component is formatted alone, so that they are not padded to a common width
    dists <- vapply(vec_chop(comps[[i]]), format, character(1L), ...)
    long_dist <- paste0(fam, "(", paste0(w[[i]], "*", dists, collapse = ", "), ")")
    short_dist <- paste0(fam, "(n=", length(dists), ")")
    if (nchar(long_dist) <= width) long_dist else short_dist
  }, character(1L))
}

# ---- Probability mixture -----------------------------------------------------

#' @export
format.dist_mixture <- function(x, width = getOption("width"), ...) {
  mixture_format(x, "mixture", width, ...)
}

#' @export
family.dist_mixture <- function(object, recursive = FALSE, ...) {
  mixture_family(object, "mixture", recursive)
}

#' @export
density.dist_mixture <- function(x, at, ...) {
  parts <- mixture_parts(x)
  mixture_sum(dist_paired(density, parts$flat, at = mixture_arg(at, parts$idx), ...), parts)
}

#' @export
quantile.dist_mixture <- function(x, p, ..., tail = "lower") {
  if (mixture_dim(x) > 1) {
    stop("quantile is not implemented for multivariate mixtures.")
  }
  parts <- mixture_parts(x)
  p <- vec_recycle(p, parts$n)

  # The quantile is between the smallest and largest quantiles of the components
  dist_q <- dist_paired(quantile, parts$flat, p = mixture_arg(p, parts$idx), ..., tail = tail)
  dist_q <- split(dist_q, factor(parts$idx, seq_len(parts$n)))
  lo <- vapply(dist_q, min, numeric(1L), USE.NAMES = FALSE)
  hi <- vapply(dist_q, max, numeric(1L), USE.NAMES = FALSE)

  out <- if (tail == "lower") ifelse(p == 0, lo, hi) else ifelse(p == 0, hi, lo)
  todo <- which(p > 0 & p < 1 & lo < hi)
  if (!length(todo)) return(out)

  # Search the cdf() of all mixtures together for the smallest value which
  # reaches `p`, so a cdf() of exactly `p` is also above the quantile.
  excess <- function(pos, i) {
    row <- match(parts$idx, todo[i])
    use <- which(!is.na(row))
    # Slicing distributions is slow, and usually all are needed
    flat <- if (length(use) == length(row)) parts$flat else vec_slice(parts$flat, use)
    prob <- dist_paired(cdf, flat, q = pos[row[use]], ..., tail = tail)
    d <- as.vector(rowsum(parts$w[use] * prob, row[use])) - p[todo[i]]
    if (tail != "lower") d <- -d
    d[d %in% 0] <- 1e-300
    d
  }
  i <- seq_along(todo)
  lo <- lo[todo]
  hi <- hi[todo]
  f_lo <- excess(lo, i)
  f_hi <- excess(hi, i)
  # The cdf() can be past `p` at the limits, such as for discrete components
  x <- ifelse(f_lo > 0, lo, hi)
  search <- which(f_lo < 0 & f_hi > 0)
  root <- find_roots(
    function(pos, i) excess(pos, search[i]),
    lo[search], hi[search], f_lo[search], f_hi[search]
  )
  # The cdf() of discrete distributions jumps slightly before each integer
  whole <- round(root$x) + 0
  gap <- abs(root$x - whole)
  tail_p <- pmin(p, 1 - p)[todo[search]]
  jump <- which(gap < 1e-14 | (gap < 1e-6 & abs(root$f) > 1e-8 * tail_p + 1e-15))
  root$x[jump] <- whole[jump]
  x[search] <- root$x
  out[todo] <- x
  out
}

#' @export
cdf.dist_mixture <- function(x, q, ..., tail = "lower") {
  if (mixture_dim(x) == 1L) {
    parts <- mixture_parts(x)
    mixture_sum(dist_paired(cdf, parts$flat, q = mixture_arg(q, parts$idx), ..., tail = tail), parts)
  } else {
    NextMethod()
  }
}

#' @export
point_mass.dist_mixture <- function(x, at, ...) {
  parts <- mixture_parts(x)
  mixture_sum(dist_paired(point_mass, parts$flat, at = mixture_arg(at, parts$idx), ...), parts)
}

#' @export
generate.dist_mixture <- function(x, times, ...) {
  parts <- mixture_parts(x)
  n <- parts$n
  d <- mixture_dim(x)
  times <- vec_recycle(times, n)

  # Choose a component for each draw. Offsetting the cumulative weights and
  # the uniform draws by the mixture number finds all of the components at once.
  cw <- unlist(lapply(parts$w_list, function(w) {
    cw <- cumsum(w)
    cw[length(cw)] <- 1
    cw
  }), use.names = FALSE) + (parts$idx - 1)
  e <- rep(seq_len(n), times)
  comp <- .bincode(stats::runif(sum(times)) + (e - 1), c(0, cw), TRUE, TRUE)

  # Generate from each component the number of times that it was chosen
  m <- tabulate(comp, nbins = length(cw))
  keep <- which(m > 0L)
  draws <- dist_paired(generate, vec_slice(parts$flat, keep), times = m[keep], ...)
  draws <- if (d == 1L) unlist(draws, use.names = FALSE) else do.call(rbind, draws)

  r <- if (d == 1L) numeric(length(comp)) else matrix(NA_real_, length(comp), d)
  ord <- order(comp)
  if (d == 1L) r[ord] <- draws else r[ord, ] <- draws
  vec_chop(r, sizes = times)
}

#' @export
mean.dist_mixture <- function(x, ...) {
  parts <- mixture_parts(x)
  mixture_sum(mixture_apply(parts, mean, ...), parts)
}

#' @export
covariance.dist_mixture <- function(x, ...) {
  parts <- mixture_parts(x)
  m <- mixture_apply(parts, mean, ...)
  if (mixture_dim(x) == 1L) {
    v <- mixture_apply(parts, variance, ...)
    m1 <- mixture_sum(m, parts)
    m2 <- mixture_sum(m^2 + v, parts)
    m2 - m1^2
  } else {
    v <- mixture_apply(parts, covariance, ...)
    mbar <- mixture_sum(m, parts)
    lapply(seq_len(parts$n), function(i) {
      k <- which(parts$idx == i)
      dev <- m[k, , drop = FALSE] - rep(mbar[i, ], each = length(k))
      w <- parts$w[k]
      # Weighted spread of the component means plus weighted covariances
      Reduce(`+`, Map(`*`, w, v[k]), crossprod(dev * sqrt(w)))
    })
  }
}

#' @export
support.dist_mixture <- function(x, ...) {
  parts <- mixture_parts(x)
  sup <- support(parts$flat)
  proto <- split(field(sup, "x"), parts$idx)
  lim <- split(field(sup, "lim"), parts$idx)
  closed <- split(field(sup, "closed"), parts$idx)

  # The support is the union of the supports of the components
  union_lim <- lapply(seq_len(parts$n), function(i) {
    l <- lim[[i]]
    if (is.matrix(l[[1L]])) {
      lo <- do.call(pmin, lapply(l, function(z) z[1L, ]))
      hi <- do.call(pmax, lapply(l, function(z) z[2L, ]))
      return(rbind(lo, hi, deparse.level = 0))
    }
    c(min(vapply(l, `[`, numeric(1L), 1L)), max(vapply(l, `[`, numeric(1L), 2L)))
  })
  union_closed <- lapply(seq_len(parts$n), function(i) {
    l <- lim[[i]]
    cl <- closed[[i]]
    at_bound <- function(j, bound) {
      vapply(seq_along(l), function(k) {
        z <- if (is.matrix(l[[k]])) l[[k]][j, ] else l[[k]][j]
        isTRUE(cl[[k]][j]) && all(z == bound, na.rm = TRUE)
      }, logical(1L))
    }
    ul <- union_lim[[i]]
    if (is.matrix(ul)) {
      return(c(any(at_bound(1L, ul[1L, ])), any(at_bound(2L, ul[2L, ]))))
    }
    c(any(at_bound(1L, ul[1L])), any(at_bound(2L, ul[2L])))
  })
  union_proto <- lapply(proto, function(p) {
    if (all(vapply(p, function(z) is.integer(z) || is.logical(z), logical(1L)))) {
      p[[1L]]
    } else {
      p[[which(!vapply(p, function(z) is.integer(z) || is.logical(z), logical(1L)))[1L]]]
    }
  })
  new_support_region(unname(union_proto), union_lim, union_closed)
}

#' @export
dim.dist_mixture <- function(x) {
  mixture_dim(x)
}

# ---- Quantile mixture --------------------------------------------------------

#' @export
format.dist_q_mixture <- function(x, width = getOption("width"), ...) {
  mixture_format(x, "mixture<q>", width, ...)
}

#' @export
family.dist_q_mixture <- function(object, recursive = FALSE, ...) {
  mixture_family(object, "q_mixture", recursive)
}

# The quantile function of the mixture of the components of each mixture,
# where `p` is paired with the mixtures (size `n` or 1)
q_mixture_quantile <- function(parts, p, ..., tail = "lower") {
  mixture_sum(
    dist_paired(quantile, parts$flat, p = mixture_arg(p, parts$idx), ..., tail = tail),
    parts
  )
}

#' @export
quantile.dist_q_mixture <- function(x, p, ..., tail = "lower") {
  q_mixture_quantile(mixture_parts(x), p, ..., tail = tail)
}

#' @export
cdf.dist_q_mixture <- function(x, q, ..., tail = "lower") {
  parts <- mixture_parts(x)
  n <- parts$n
  q <- vec_recycle(q, n)
  out <- rep_len(NA_real_, n)

  # Mixtures whose components are all on the integers have a step quantile
  # function, which can't be inverted with `uniroot()`
  lattice <- vapply(split(is_lattice(parts$flat), parts$idx), all, logical(1L))
  disc <- which(lattice)
  if (length(disc)) {
    out[disc] <- cdf_q_mixture_discrete(parts, q, disc, ..., tail = tail)
  }
  cont <- which(!lattice)
  if (!length(cont)) return(out)

  # Compute support bounds directly from the quantile function to avoid
  # calling support(x), which would trigger density() -> cdf() recursion.
  lims_lo <- q_mixture_quantile(parts, 0, ...)
  lims_hi <- q_mixture_quantile(parts, 1, ...)

  out[cont] <- vapply(cont, function(i) {
    qi <- q[i]
    if (is.na(qi)) return(NA_real_)

    # q is at or below the lower bound of the mixture support
    if (qi <= lims_lo[i]) return(if (tail == "lower") 0 else 1)
    # q is at or above the upper bound of the mixture support
    if (qi >= lims_hi[i]) return(if (tail == "lower") 1 else 0)

    # Find p in (0, 1) such that Q(p) = q by inverting the quantile function.
    # For the upper tail this inverts the upper tail quantile function, which
    # keeps precision for small upper tail probabilities.
    comps <- parts$comps[[i]]
    w <- parts$w_list[[i]]
    fn <- function(p) {
      sum(w * dist_paired(quantile, comps, p = p, ..., tail = tail)) - qi
    }

    # Use the smallest representable eps so the search interval covers
    # far tails (e.g., normal distributions). For q beyond Q(eps) or Q(1-eps),
    # return the boundary probability rather than erroring in uniroot.
    # The upper tail quantile function is decreasing, so its sign is flipped.
    eps <- .Machine$double.eps
    s <- if (tail == "lower") 1 else -1
    lo_val <- s * fn(eps)
    hi_val <- s * fn(1 - eps)

    if (lo_val >= 0) return(eps)
    if (hi_val <= 0) return(1 - eps)

    stats::uniroot(fn, interval = c(eps, 1 - eps), tol = 1e-8)$root
  }, numeric(1L))
  out
}

# The c.d.f. F(a) = sup{p : Q(p) <= a} of the quantile mixtures `which`, whose
# components are all discrete. Q is then a step function, so a p_lo with
# Q(p_lo) <= a just below the supremum is found by bisection on p. Q jumps
# above `a` where the first of the components' quantiles does, so F(a) is
# min(F_k(Q_k(p_lo))), which is exact. Steps shorter than about 2^-60 in p are
# missed. The upper tail is 1 - F(a).
cdf_q_mixture_discrete <- function(parts, q, which, ..., tail = "lower") {
  n <- parts$n
  todo <- which[!is.na(q[which])]
  lo <- rep(0, n)
  hi <- rep(1, n)
  tol <- function(a) 1e-12 * pmax(1, abs(a))
  for (iter in seq_len(60L)) {
    if (!length(todo)) break
    mid <- (lo + hi) / 2
    qm <- q_mixture_quantile(parts, mid, ...)
    below <- todo[qm[todo] <= q[todo] + tol(q[todo])]
    above <- setdiff(todo, below)
    lo[below] <- mid[below]
    hi[above] <- mid[above]
  }

  out <- rep_len(NA_real_, n)
  todo <- which[!is.na(q[which])]
  out[todo] <- 0
  found <- todo[lo[todo] > 0]
  if (length(found)) {
    use <- parts$idx %in% found
    flat <- vec_slice(parts$flat, use)
    idx <- parts$idx[use]
    x_k <- dist_paired(quantile, flat, p = lo[idx], ...)
    F_k <- dist_paired(cdf, flat, q = x_k, ...)
    F_min <- vapply(split(F_k, idx), min, numeric(1L))
    out[as.integer(names(F_min))] <- F_min
  }
  out <- out[which]
  if (tail == "lower") out else 1 - out
}

# The quantile function Q(p) = sum(w * Q_k(p)) is a weighted average of the
# components' nondecreasing quantile functions, so it is flat at `at` exactly
# where every Q_k is flat, at x_k = Q_k(p*) for any p* with Q(p*) = at. Q_k is
# flat at x_k for p in (F_k(x_k^-), F_k(x_k)], where F_k(x_k^-) = F_k(x_k) -
# P(X_k = x_k), so the mass at `at` is the length of the intersection of these
# intervals. This is 0 when any component is continuous at x_k. A p* is found
# by bisection on Q, and atoms with mass below about 2^-60 are missed.
#' @export
point_mass.dist_q_mixture <- function(x, at, ...) {
  parts <- mixture_parts(x)
  n <- parts$n
  at <- vec_recycle(at, n)
  out <- ifelse(is.na(at), NA_real_, 0)
  todo <- which(!is.na(at))
  if (!length(todo)) return(out)

  # Bisect for a p with Q(p) = at, for all mixtures at once
  lo <- rep(0, n)
  hi <- rep(1, n)
  p_star <- rep(NA_real_, n)
  tol <- function(a) 1e-12 * pmax(1, abs(a))
  for (iter in seq_len(60L)) {
    if (!length(todo)) break
    mid <- (lo + hi) / 2
    q <- q_mixture_quantile(parts, mid, ...)
    eq <- todo[!is.na(q[todo]) & abs(q[todo] - at[todo]) <= tol(at[todo])]
    p_star[eq] <- mid[eq]
    todo <- setdiff(todo, eq)
    below <- todo[!is.na(q[todo]) & q[todo] < at[todo]]
    above <- todo[!is.na(q[todo]) & q[todo] > at[todo]]
    lo[below] <- mid[below]
    hi[above] <- mid[above]
    todo <- intersect(todo, c(below, above))
  }

  found <- which(!is.na(p_star))
  if (!length(found)) return(out)
  use <- parts$idx %in% found
  flat <- vec_slice(parts$flat, use)
  idx <- parts$idx[use]
  x_k <- dist_paired(quantile, flat, p = p_star[idx], ...)
  F_k <- dist_paired(cdf, flat, q = x_k, ...)
  m_k <- dist_paired(point_mass, flat, at = x_k, ...)
  lwr <- vapply(split(F_k - m_k, idx), max, numeric(1L))
  upr <- vapply(split(F_k, idx), min, numeric(1L))
  grp <- as.integer(names(upr))
  out[grp] <- pmax(upr - lwr, 0)
  out
}

#' @export
support.dist_q_mixture <- function(x, ...) {
  parts <- mixture_parts(x)
  lims <- cbind(q_mixture_quantile(parts, 0, ...), q_mixture_quantile(parts, 1, ...))
  new_support_region(
    rep(list(numeric(0)), parts$n),
    lapply(seq_len(parts$n), function(i) lims[i, ]),
    lapply(seq_len(parts$n), function(i) is.finite(lims[i, ]))
  )
}

#' @export
density.dist_q_mixture <- function(x, at, ...) {
  parts <- mixture_parts(x)
  at <- vec_recycle(at, parts$n)

  # p = F(at) via CDF inversion
  p <- cdf(x, at, ...)

  # Outside (or at boundary of) the support the density is 0
  out <- ifelse(is.na(p), NA_real_, 0)
  valid <- which(!is.na(p) & p > 0 & p < 1)
  if (!length(valid)) return(out)

  # Q'(p) = sum(w_i * Q_i'(p)) = sum(w_i / f_i(Q_i(p)))
  # => f(at) = 1 / Q'(p)
  use <- parts$idx %in% valid
  flat <- vec_slice(parts$flat, use)
  qi_vals <- dist_paired(quantile, flat, p = p[parts$idx[use]], ...)
  fi_vals <- dist_paired(density, flat, at = qi_vals, ...)
  w <- parts$w[use]
  idx <- parts$idx[use]
  zero <- unique(idx[fi_vals == 0])
  out[valid] <- as.vector(1 / rowsum(w / fi_vals, idx, reorder = FALSE))
  out[zero] <- 0
  out
}

#' @export
generate.dist_q_mixture <- function(x, times, ...) {
  # Inverse transform sampling, with each distribution repeated `times` times
  x_rep <- vec_slice(x, rep(vec_seq_along(x), times))
  vec_chop(quantile(x_rep, stats::runif(sum(times)), ...), sizes = times)
}

#' @export
mean.dist_q_mixture <- function(x, ...) {
  # E[X] = integral_0^1 Q(p) dp = sum(w_i * mu_i)
  parts <- mixture_parts(x)
  mixture_sum(mixture_apply(parts, mean, ...), parts)
}

#' @export
covariance.dist_q_mixture <- function(x, ...) {
  # Var(X) = E[X^2] - (E[X])^2
  # E[X^2] = integral_0^1 Q(p)^2 dp  (numerical)
  parts <- mixture_parts(x)
  mu <- mean(x, ...)
  vapply(seq_len(parts$n), function(i) {
    comps <- parts$comps[[i]]
    w <- parts$w_list[[i]]
    q_fn <- function(p) {
      colSums(w * do.call(rbind, quantile(comps, p, ...)))
    }
    e2 <- stats::integrate(
      function(p) q_fn(p)^2,
      lower = 0, upper = 1,
      rel.tol = 1e-5
    )$value
    e2 - mu[i]^2
  }, numeric(1L))
}

#' @export
dim.dist_q_mixture <- function(x) {
  1L
}
