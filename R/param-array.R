# Standardise the input of a distribution parameter to its array form, with
# the distributions along the first dimension (#170).
#
# `rank` is the rank of one distribution's parameter: 0 for a scalar, 1 for a
# vector (such as `mu`), 2 for a matrix (such as `sigma`), and so on. The
# parameter can be given as:
#
# * An array (or vector) of rank `rank`, which is one distribution. It's
#   returned with a first dimension of size 1. A rank 0 parameter is a vector,
#   of one scalar for each distribution.
# * An array of rank `rank + 1`, which holds one distribution in each slice
#   along its first dimension (such as an n x k matrix of `mu`).
# * A list with one element per distribution, which are combined into an
#   array with the list index as the first dimension (a list of k x k matrices
#   gives an n x k x k array).
#
# The names of the variates are kept as the dimnames of dimensions 2 and
# above, and the names of the distributions (dimension 1) are dropped.
#
# In a list:
#
# * `NULL` is an error, as it has no type.
# * A length 0 element is a distribution of size 0 in each dimension (such as
#   a vector of 0 variates).
# * A length 1 element with no dimensions has size 1 in each dimension. If it
#   is `NA` and the other elements are larger, it is a missing distribution
#   instead.
#
# Elements of different shapes (and missing distributions) can't be combined
# into one array. They are an error with `ragged = "error"`, except that
# missing distributions are filled with `NA`. With `ragged = "list"`, the list
# is returned with each element cast to the common type and each missing
# distribution as `NULL`, so that the caller can build one array for each
# shape (see `dist_by_shape()`).
#
# The parameters of rank 0 can be of any vector type, while those of higher
# rank must be atomic (logical, integer, double, complex or character) to be
# held in an array. They're cast to `ptype`, or their common type.
#
# Recycling against the other parameters is left to the caller, with
# `vctrs::vec_recycle_common()` (which recycles arrays along their first
# dimension).
as_param_array <- function(x, rank, ptype = NULL, ragged = c("error", "list"),
                           arg = rlang::caller_arg(x),
                           call = rlang::caller_env()) {
  force(arg)
  ragged <- rlang::arg_match(ragged)
  rank <- as.integer(rank)
  one <- param_shape_name(rank)

  if (is.null(x)) {
    cli::cli_abort("{.arg {arg}} must not be {.code NULL}.", call = call)
  }

  if (is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} can't be a data frame. Use a matrix or array, or a list with one value for each distribution.",
      call = call
    )
  }

  if (vctrs::vec_is_list(x)) {
    x <- unname(as.list(x))
    n <- length(x)
    is_null <- vapply(x, is.null, logical(1L))
    if (any(is_null)) {
      cli::cli_abort(
        c(
          "The elements of {.arg {arg}} must not be {.code NULL}.",
          param_bullets(sprintf("Element %i is `NULL`.", which(is_null))),
          "i" = "Use {.code NA} for a missing distribution."
        ),
        call = call
      )
    }

    # Scalars, combined with `vec_c()` to keep their type
    if (rank == 0L) {
      sizes <- vapply(x, vctrs::vec_size, integer(1L))
      if (any(sizes != 1L)) {
        cli::cli_abort(
          c(
            "The elements of {.arg {arg}} must have size 1.",
            param_bullets(sprintf("Element %i has size %i.", which(sizes != 1L), sizes[sizes != 1L]))
          ),
          call = call
        )
      }
      names(x) <- sprintf("%s[[%i]]", arg, seq_len(n))
      out <- vctrs::vec_c(!!!x, .ptype = ptype, .name_spec = rlang::zap())
      return(out %||% logical())
    }

    ok <- vapply(x, param_is_atomic, logical(1L))
    if (!all(ok)) {
      cli::cli_abort(
        c(
          "The elements of {.arg {arg}} must be logical, integer, double, complex or character values.",
          param_bullets(sprintf("Element %i is %s.", which(!ok), vapply(x[!ok], vctrs::vec_ptype_full, character(1L))))
        ),
        call = call
      )
    }

    # The shape of each element. A length 0 or 1 element with no dimensions
    # has that size in every dimension, and a length 1 `NA` element may be a
    # missing distribution (its shape is decided by the others).
    flexible <- vapply(x, function(e) is.null(dim(e)) && length(e) == 1L && is.na(e), logical(1L))
    shapes <- lapply(x, function(e) {
      d <- dim(e)
      if (is.null(d) && length(e) <= 1L) return(rep(length(e), rank))
      d %||% length(e)
    })
    ranks <- lengths(shapes)
    if (any(ranks != rank)) {
      bad <- which(ranks != rank)
      cli::cli_abort(
        c(
          "The elements of {.arg {arg}} must each be a {one}.",
          param_bullets(sprintf("Element %i has %i dimension%s.", bad, ranks[bad], ifelse(ranks[bad] == 1L, "", "s")))
        ),
        call = call
      )
    }
    keys <- vapply(shapes, paste, character(1L), collapse = " x ")
    fixed <- unique(keys[!flexible])
    if (length(fixed) == 0L) fixed <- keys[1L] %|% paste(rep(0L, rank), collapse = " x ")
    is_ragged <- length(fixed) > 1L
    # `NA` is a missing distribution where the other elements are larger
    missing <- flexible & keys != fixed[[1L]]
    if (is_ragged) missing <- flexible

    if (is_ragged && ragged == "error") {
      first <- !duplicated(keys) & !missing
      cli::cli_abort(
        c(
          "The elements of {.arg {arg}} must have the same shape.",
          param_bullets(sprintf("Element %i is %s.", which(first), keys[first]))
        ),
        call = call
      )
    }

    # The common type, cast with an argument name for each element
    vals <- lapply(x, function(e) {
      dim(e) <- NULL
      as.vector(e)
    })
    names(vals) <- sprintf("%s[[%i]]", arg, seq_len(n))
    common <- ptype %||% vctrs::vec_ptype_common(!!!lapply(vals[!missing], `[`, 0L)) %||% logical()
    vals[!missing] <- lapply(names(vals)[!missing], function(nm) {
      vctrs::vec_cast(vals[[nm]], common, x_arg = nm, call = call)
    })

    if (is_ragged || (any(missing) && ragged == "list")) {
      out <- lapply(seq_len(n), function(i) {
        if (missing[i]) return(NULL)
        e <- vals[[i]]
        if (length(shapes[[i]]) > 1L) dim(e) <- shapes[[i]]
        if (!is.null(dim(x[[i]]))) dimnames(e) <- dimnames(x[[i]]) else names(e) <- names(x[[i]])
        e
      })
      return(out)
    }

    # The names of the variates, which must agree between elements
    dn <- vector("list", rank)
    for (i in which(!missing)) {
      e_dn <- if (is.null(dim(x[[i]]))) list(names(x[[i]])) else dimnames(x[[i]])
      for (j in seq_along(e_dn)) {
        if (is.null(e_dn[[j]])) next
        if (is.null(dn[[j]])) {
          dn[[j]] <- e_dn[[j]]
        } else if (!identical(dn[[j]], unname(e_dn[[j]]))) {
          cli::cli_abort(
            c(
              "The elements of {.arg {arg}} must have the same names.",
              "x" = "{.arg {arg}[[{i}]]} has names {.val {e_dn[[j]]}}, where an earlier element has {.val {dn[[j]]}}."
            ),
            call = call
          )
        }
      }
    }

    shape <- as.integer(strsplit(fixed[[1L]], " x ", fixed = TRUE)[[1L]])
    vals[missing] <- list(vctrs::vec_init(common, prod(shape)))
    out <- array(vctrs::list_unchop(unname(vals), ptype = common), c(shape, n))
    out <- aperm(out, c(rank + 1L, seq_len(rank)))
    if (!all(vapply(dn, is.null, logical(1L)))) dimnames(out) <- c(list(NULL), dn)
    return(out)
  }

  # Vectors and arrays
  d <- dim(x)
  x_rank <- if (is.null(d)) 1L else length(d)

  if (rank == 0L) {
    if (!vctrs::vec_is(x) || x_rank != 1L) {
      cli::cli_abort(
        "{.arg {arg}} must be a vector, or a list with one value for each distribution.",
        call = call
      )
    }
    if (!is.null(ptype)) x <- vctrs::vec_cast(x, ptype, x_arg = arg, call = call)
    return(vctrs::vec_set_names(x, NULL))
  }

  if (!param_is_atomic(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a logical, integer, double, complex or character {one}, or a list with one for each distribution.",
      call = call
    )
  }
  if (is.null(d) && length(x) <= 1L) {
    # A length 0 or 1 vector has that size in every dimension
    dn <- NULL
    d <- c(1L, rep(length(x), rank))
  } else if (x_rank == rank) {
    dn <- if (is.null(d)) list(names(x)) else dimnames(x)
    d <- c(1L, d %||% length(x))
  } else if (x_rank == rank + 1L) {
    dn <- dimnames(x)[-1L]
  } else {
    many <- param_shape_name(rank + 1L)
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a {one} (one distribution), a {many} (one distribution for each row), or a list.",
        "x" = "It has {x_rank} dimension{?s}."
      ),
      call = call
    )
  }
  values <- x
  dim(values) <- NULL
  values <- as.vector(values)
  if (!is.null(ptype)) values <- vctrs::vec_cast(values, ptype, x_arg = arg, call = call)
  out <- array(values, d)
  if (length(dn) && !all(vapply(dn, is.null, logical(1L)))) dimnames(out) <- c(list(NULL), dn)
  out
}

# Whether `x` can be held in an array parameter
param_is_atomic <- function(x) {
  is.atomic(x) && !is.object(x) && !is.null(x) && !is.raw(x)
}

# At most 5 "x" bullets for an error message
param_bullets <- function(x) {
  if (length(x) > 5L) x <- c(x[1:4], sprintf("... and %i more.", length(x) - 4L))
  stats::setNames(x, rep_len("x", length(x)))
}

param_shape_name <- function(rank) {
  switch(as.character(rank),
    "0" = "scalar",
    "1" = "vector",
    "2" = "matrix",
    sprintf("%i-dimensional array", rank)
  )
}

# Build distributions with `.f` (a constructor) from parameters, some of which
# are lists of elements of different shapes or with missing distributions
# (`NULL`), as given by `as_param_array(ragged = "list")`. The distributions
# with the same shapes are built together, so each shape is stored as arrays in
# its own record, and the missing distributions are missing.
dist_by_shape <- function(.f, ...) {
  args <- vctrs::vec_recycle_common(...)
  n <- vctrs::vec_size(args[[1L]])
  lists <- args[vapply(args, vctrs::vec_is_list, logical(1L))]
  missing <- Reduce(`|`, lapply(lists, function(a) vapply(a, is.null, logical(1L))), logical(n))
  key <- do.call(paste, lapply(lists, function(a) {
    vapply(a, function(e) paste(dim(e) %||% length(e), collapse = " x "), character(1L))
  }))
  key <- factor(key[!missing], levels = unique(key[!missing]))
  groups <- split(which(!missing), key)
  parts <- lapply(groups, function(i) inject(.f(!!!lapply(args, vctrs::vec_slice, i))))
  vars <- unique(lapply(parts, variates))
  if (length(vars) > 1L) {
    cli::cli_abort(
      "Distributions with different numbers of variates can't have variate names.",
      call = rlang::caller_env()
    )
  }
  out <- if (length(parts)) inject(c(!!!unname(parts))) else new_dist()
  idx <- rep(NA_integer_, n)
  idx[unlist(groups, use.names = FALSE)] <- seq_along(unlist(groups, use.names = FALSE))
  out[idx]
}

# The names of the variates of array parameters, whose dimensions after the
# first are each the variates (such as `mu` and `sigma` of
# `dist_multivariate_normal()`). The numbers and names of the variates must
# agree between the parameters.
param_variates <- function(..., .call = rlang::caller_env()) {
  args <- list(...)
  dims <- lapply(args, function(a) dim(a)[-1L])
  if (vctrs::vec_size(args[[1L]]) && length(unique(unlist(dims))) > 1L) {
    cli::cli_abort(
      c(
        "The parameters must have the same number of variates.",
        param_bullets(sprintf("`%s` has shape %s.", names(args), vapply(dims, paste, character(1L), collapse = " x ")))
      ),
      call = .call
    )
  }
  dn <- unlist(lapply(args, function(a) dimnames(a)[-1L]), recursive = FALSE)
  dn <- unique(dn[!vapply(dn, is.null, logical(1L))])
  if (length(dn) > 1L) {
    cli::cli_abort(
      c(
        "The parameters must have the same variate names.",
        param_bullets(vapply(dn, function(v) paste0("(", paste(v, collapse = ", "), ")"), character(1L)))
      ),
      call = .call
    )
  }
  if (length(dn)) dn[[1L]]
}

# The parameter of the `i`-th distribution from an array parameter: a vector
# from a matrix, or an array with the dimensions after the first
param_slice <- function(x, i) {
  d <- dim(x)
  out <- x[i + d[1L] * (seq_len(prod(d[-1L])) - 1L)]
  if (length(d) > 2L) dim(out) <- d[-1L]
  out
}

# Recycle an n x 1 parameter (such as `mu = 0`) to `k` variates. A variate name
# can't be shared by several variates, so named columns aren't recycled.
recycle_variates <- function(x, k) {
  if (ncol(x) != 1L || !is.null(colnames(x))) return(x)
  x[, rep(1L, k), drop = FALSE]
}

# The diagonal of each matrix in an n x k x k array, as an n x k matrix
param_diag <- function(x) {
  d <- dim(x)
  i <- rep(seq_len(d[1L]), d[2L])
  j <- rep(seq_len(d[2L]), each = d[1L])
  matrix(x[cbind(i, j, j)], d[1L], d[2L])
}
