# Arithmetic, maths and summaries of unfurled variates
#
# Each position refers to a variate of a joint distribution, so the result of an
# operation keeps the dependence between positions. Positions are grouped into
# components which share a joint distribution (of any operand), and each
# component of the result is one new joint distribution with a variate for each
# of its positions:
#
# * samples are computed draw by draw (as posterior's rvars are),
# * linear operations on normal distributions give their exact distribution,
# * operations on independent univariate distributions are those of `distribution`
#   vectors.

# The positions of `x`: the distributions referred to (`x`), and the
# distribution (`i`) and variate (`j`) of each position (`NA` if missing)
variates_loc <- function(x) {
  if (!is.null(subvec::sv_margin(x))) {
    abort("Can't compute on slices of arrays of variates. Unfurl every dimension first.", call = NULL)
  }
  dist <- new_dist()
  i <- subvec::sv_apply(x, identity, .part = function(x, i, j) {
    dist <<- x
    i
  })
  j <- subvec::sv_apply(x, identity, .part = function(x, i, j) j)
  i <- as.integer(i)
  i[is.na(dist)[i]] <- NA_integer_
  list(x = dist, i = i, j = as.integer(j), w = variate_widths(dist))
}

# An operand as the positions of variates, or a number for each position
variates_operand <- function(x, op) {
  if (inherits(x, "distributional::variates")) return(variates_loc(x))
  if (is_distribution(x)) {
    if (any(variate_widths(x) > 1L)) {
      abort(sprintf("Can't use `%s` with variates and multivariate distributions. Use `subvec::unfurl_longer()` first.", op), call = NULL)
    }
    return(variates_loc(class_variates(x = x)))
  }
  if (!is.numeric(x) && !is.logical(x)) {
    abort(sprintf("Can't use `%s` with variates and <%s>.", op, class(x)[1L]), call = NULL)
  }
  as.vector(x)
}

# Identify the distributions of the second operand which are also in the first.
# The same multivariate distribution in both operands is the same random
# variable, while univariate distributions are independent (as for arithmetic
# of `distribution` vectors). Repeated distributions are matched in order.
match_joints <- function(a, b) {
  id <- length(a$x) + seq_along(b$x)
  free <- which(a$w > 1L)
  recs <- lapply(free, dist_elem, x = a$x)
  for (k in which(b$w > 1L)) {
    rec <- dist_elem(b$x, k)
    m <- which(vapply(recs, identical, logical(1L), rec))[1L]
    if (is.na(m)) next
    id[k] <- free[m]
    free <- free[-m]
    recs <- recs[-m]
  }
  id
}

# Group positions which share a distribution, from the matrix `ids` of the
# distributions of each position (a column for each operand)
joint_components <- function(ids) {
  group <- match(ids[, 1L], unique(ids[, 1L]))
  if (ncol(ids) == 1L) return(group)
  repeat {
    new <- group
    for (k in seq_len(ncol(ids))) {
      new <- stats::ave(new, ids[, k], FUN = min)
    }
    if (identical(new, group)) return(group)
    group <- new
  }
}

# The mean and covariance matrix of a single (multivariate) normal
# distribution, or `NULL` for other families
gaussian_moments <- function(x) {
  UseMethod("gaussian_moments")
}
#' @export
gaussian_moments.default <- function(x) NULL
#' @export
gaussian_moments.dist_normal <- function(x) {
  list(mu = x[["mu"]], sigma = matrix(x[["sigma"]]^2))
}
#' @export
gaussian_moments.dist_mvnorm <- function(x) {
  list(mu = param_slice(x[["mu"]], 1L), sigma = param_slice(x[["sigma"]], 1L))
}

# The joint distribution of `weights %*% x + shift`, for the independent
# distributions `recs` (single records) stacked in `x`, or `NULL` if unsupported
linear_joint <- function(recs, weights, shift) {
  if (length(recs) == 1L && inherits(recs[[1L]], "dist_mvt")) {
    x <- recs[[1L]]
    mu <- as.vector(weights %*% param_slice(x[["mu"]], 1L)) + shift
    sigma <- weights %*% param_slice(x[["sigma"]], 1L) %*% t(weights)
    if (length(mu) == 1L) return(dist_student_t(x[["df"]], mu, sqrt(sigma[1L])))
    return(dist_multivariate_t(x[["df"]], list(mu), list(sigma)))
  }
  moments <- lapply(recs, gaussian_moments)
  if (any(vapply(moments, is.null, logical(1L)))) return(NULL)
  mu <- as.vector(weights %*% unlist(lapply(moments, `[[`, "mu"))) + shift
  sigma <- matrix(0, length(mu), length(mu))
  end <- cumsum(lengths(lapply(moments, `[[`, "mu")))
  for (k in seq_along(moments)) {
    w <- weights[, seq(to = end[k], length.out = length(moments[[k]]$mu)), drop = FALSE]
    sigma <- sigma + w %*% moments[[k]]$sigma %*% t(w)
  }
  if (length(mu) == 1L) return(dist_normal(mu, sqrt(sigma[1L])))
  dist_multivariate_normal(list(mu), list((sigma + t(sigma)) / 2))
}

abort_variates_op <- function(op, dist) {
  abort(c(
    sprintf("Can't compute `%s` for the variates of %s.", op, paste0("`", unique(format(dist)), "`", collapse = " and ")),
    i = "Use samples of the distributions instead, with `dist_sample(generate(x, times))` before unfurling."
  ), call = NULL)
}

# The draws of a sample as a matrix with a column for each variate
sample_matrix <- function(x) {
  as.matrix(param_slice(x[["x"]], 1L))
}

# Compute the joint distribution of an operation on the positions `pos` of the
# operands `args`:
#
# * `draws_fn(draws, pos)` gives the draws of the result from a list of the
#   draws of each operand (a matrix with a column for each position).
# * `linear` has the coefficient of each operand (`coef`, a list) and the
#   constant (`shift`) for each position, or is `NULL` if `op` isn't linear.
# * `combine` is a matrix of weights applied to the result (for cumulative and
#   total sums).
joint_compute <- function(op, args, ids, pos, draws_fn, linear, combine = NULL) {
  u <- unique(as.vector(ids[pos, ]))
  recs <- lapply(u, function(id) {
    k <- which(ids[pos, , drop = FALSE] == id, arr.ind = TRUE)[1L, ]
    dist_elem(args[[k[[2L]]]]$x, args[[k[[2L]]]]$i[pos[k[[1L]]]])
  })

  if (all(vapply(recs, inherits, logical(1L), "dist_sample"))) {
    draws <- lapply(recs, sample_matrix)
    m <- unique(vapply(draws, nrow, integer(1L)))
    if (length(m) > 1L) {
      abort(sprintf(
        "Can't compute `%s` for samples with different numbers of draws (%s).",
        op, paste(sort(m), collapse = ", ")
      ), call = NULL)
    }
    draws <- lapply(seq_along(args), function(k) {
      vapply(pos, function(p) draws[[match(ids[p, k], u)]][, args[[k]]$j[p]], draws[[1L]][, 1L])
    })
    draws <- lapply(draws, matrix, nrow = m)
    out <- draws_fn(draws, pos)
    if (is.null(dim(out)) || ncol(out) == 1L) return(dist_sample(list(as.vector(out))))
    return(dist_sample(list(out)))
  }

  out <- if (!is.null(linear)) {
    w <- vapply(recs, function(r) n_variates(r), integer(1L))
    offset <- cumsum(w) - w
    weights <- matrix(0, length(pos), sum(w))
    for (k in seq_along(args)) {
      at <- cbind(seq_along(pos), offset[match(ids[pos, k], u)] + args[[k]]$j[pos])
      weights[at] <- weights[at] + linear$coef[[k]][pos]
    }
    shift <- linear$shift[pos]
    if (!is.null(combine)) {
      weights <- combine %*% weights
      shift <- as.vector(combine %*% shift)
    }
    linear_joint(recs, weights, shift)
  }
  out %||% abort_variates_op(op, do.call(c, lapply(recs, function(r) {
    d <- wrap_dist(list(r))
    variates(d) <- NULL
    d
  })))
}

# Compute an operation at each position of the operands `args` (one or two
# lists from `variates_loc()`, of the same size). `native_fn` is the operation on
# the `distribution` vectors of independent univariate positions, and `missing`
# has the positions which are missing for other reasons.
variates_compute <- function(op, args, native_fn, draws_fn, linear = NULL, missing = FALSE) {
  n <- length(args[[1L]]$i)
  ids <- vapply(args, `[[`, integer(n), "i")
  ids <- matrix(ids, n)
  if (length(args) == 2L) ids[, 2L] <- match_joints(args[[1L]], args[[2L]])[ids[, 2L]]
  ok <- which(!missing & stats::complete.cases(ids))
  index <- rep(NA_integer_, n)
  if (!length(ok)) return(class_variates(x = args[[1L]]$x[0L], i = index))

  group <- joint_components(ids[ok, , drop = FALSE])
  multi <- Reduce(`|`, lapply(args, function(a) a$w[a$i[ok]] > 1L))
  native <- !(group %in% group[multi | duplicated(group)])
  out <- list()
  if (any(native)) {
    pos <- ok[native]
    dists <- lapply(args, function(a) {
      variates(a$x) <- NULL
      a$x[a$i[pos]]
    })
    out <- list(native_fn(dists, pos))
    index[pos] <- seq_along(pos)
  }
  size <- sum(native)
  for (pos in unname(split(ok[!native], group[!native]))) {
    out <- c(out, list(joint_compute(op, args, ids, pos, draws_fn, linear)))
    index[pos] <- size + seq_along(pos)
    size <- size + length(pos)
  }
  dist <- do.call(c, out)

  # The names of the variates still apply if each result has all of them
  a <- args[[1L]]
  vars <- variates(a$x)
  if (!is.null(vars) && !any(native) && length(ok) == n &&
      identical(a$j, unlist(lapply(a$w, seq_len)))) {
    variates(dist) <- vars
  }
  class_variates(x = dist, i = index)
}

# Restore the dimensions and names of the operands to the result
variates_layout <- function(out, ...) {
  for (x in list(...)) {
    if (length(x) != length(out)) next
    if (!is.null(dim(x))) {
      dim(out) <- dim(x)
      dimnames(out) <- dimnames(x)
      return(out)
    }
    if (!is.null(names(x)) && !is_distribution(x)) {
      names(out) <- names(x)
      return(out)
    }
  }
  out
}

variates_arith <- function(op, e1, e2) {
  f <- match.fun(op)
  args <- list(variates_operand(e1, op), variates_operand(e2, op))
  is_num <- vapply(args, is.atomic, logical(1L))
  sizes <- vapply(args, function(a) if (is.atomic(a)) length(a) else length(a$i), integer(1L))
  n <- vctrs::vec_size_common(!!!lapply(sizes, integer), .call = NULL)
  args <- lapply(args, function(a) {
    if (is.atomic(a)) return(rep_len(a, n))
    a$i <- rep_len(a$i, n)
    a$j <- rep_len(a$j, n)
    a
  })
  one <- rep(1, n)

  out <- if (any(is_num)) {
    value <- args[[which(is_num)]]
    first <- is_num[2L]
    linear <- switch(op,
      `+` = list(coef = list(one), shift = value),
      `-` = if (first) list(coef = list(one), shift = -value) else list(coef = list(-one), shift = value),
      `*` = list(coef = list(value), shift = 0 * one),
      `/` = if (first) list(coef = list(1 / value), shift = 0 * one)
    )
    variates_compute(
      op, args[!is_num],
      native_fn = function(d, pos) if (first) f(d[[1L]], value[pos]) else f(value[pos], d[[1L]]),
      draws_fn = function(d, pos) {
        v <- rep(value[pos], each = nrow(d[[1L]]))
        if (first) f(d[[1L]], v) else f(v, d[[1L]])
      },
      linear = linear, missing = is.na(value)
    )
  } else {
    variates_compute(
      op, args,
      native_fn = function(d, pos) f(d[[1L]], d[[2L]]),
      draws_fn = function(d, pos) f(d[[1L]], d[[2L]]),
      linear = switch(op,
        `+` = list(coef = list(one, one), shift = 0 * one),
        `-` = list(coef = list(one, -one), shift = 0 * one)
      )
    )
  }
  variates_layout(out, e1, e2)
}

#' @method Ops distributional::variates
#' @export
`Ops.distributional::variates` <- function(e1, e2) {
  if (.Generic %in% c("==", "!=")) return(NextMethod())
  if (missing(e2)) {
    if (.Generic == "+") return(e1)
    if (.Generic == "-") return(variates_arith("*", e1, -1))
  }
  variates_ops(.Generic, e1, e2)
}

# An operator with variates as at least one of the operands
variates_ops <- function(op, e1, e2) {
  f <- match.fun(op)
  if (op %in% c("==", "!=")) return(f(e2, e1))
  if (op %in% arith_ops) return(variates_arith(op, e1, e2))
  if (!op %in% c("<", "<=", ">", ">=")) {
    abort(sprintf("Can't use `%s` with variates.", op), call = NULL)
  }

  # The probability of each comparison, as Bernoulli distributions. Dependent
  # variates are compared by the sign of their difference.
  if (is.numeric(e2)) return(f(position_marginals(e1), as.vector(e2)))
  if (is.numeric(e1)) return(f(as.vector(e1), position_marginals(e2)))
  f(position_marginals(variates_arith("-", e1, e2)), 0)
}

# Registered in `.onLoad()`, as chooseOpsMethod() is only in R >= 4.3.0. The
# method for variates is used for operations with `distribution` vectors.
`chooseOpsMethod.distributional::variates` <- function(x, y, mx, my, cl, reverse) {
  TRUE
}

# Apply a function of all positions jointly (such as `cumsum()`), where the
# positions are the variates of one joint distribution. `combine` is a matrix of
# weights if the function is linear.
variates_joint <- function(op, a, draws_fn, combine) {
  n <- length(a$i)
  joint_compute(
    op, list(a), matrix(a$i, n), seq_len(n), draws_fn,
    linear = if (!is.null(combine)) list(coef = list(rep(1, n)), shift = numeric(n)),
    combine = combine
  )
}

#' @method Math distributional::variates
#' @export
`Math.distributional::variates` <- function(x, ...) {
  f <- match.fun(.Generic)
  op <- paste0(.Generic, "()")
  a <- variates_loc(x)
  n <- length(a$i)
  if (!.Generic %in% c("cumsum", "cumprod", "cummax", "cummin")) {
    out <- variates_compute(
      op, list(a),
      native_fn = function(d, pos) f(d[[1L]], ...),
      draws_fn = function(d, pos) f(d[[1L]], ...)
    )
    return(variates_layout(out, x))
  }

  # Accumulate along the positions, which are missing after any missing position
  keep <- seq_len(min(which(is.na(a$i)), n + 1L) - 1L)
  if (!length(keep)) return(x[rep(NA_integer_, n)])
  a$i <- a$i[keep]
  a$j <- a$j[keep]
  k <- length(keep)
  out <- variates_joint(
    op, a,
    draws_fn = function(d, pos) matrix(t(apply(d[[1L]], 1L, f)), ncol = k),
    combine = if (.Generic == "cumsum") lower.tri(diag(k), diag = TRUE) * 1
  )
  class_variates(x = out, i = c(keep, rep(NA_integer_, n - k)))
}

#' @method Summary distributional::variates
#' @export
`Summary.distributional::variates` <- function(..., na.rm = FALSE) {
  op <- paste0(.Generic, "()")
  if (!.Generic %in% c("sum", "prod", "min", "max")) {
    abort(sprintf("`%s` is not supported for variates.", op), call = NULL)
  }
  if (...length() > 1L) {
    abort(sprintf("`%s` of variates must have one argument.", op), call = NULL)
  }
  f <- match.fun(.Generic)
  a <- variates_loc(..1)
  if (na.rm) {
    ok <- !is.na(a$i)
    a$i <- a$i[ok]
    a$j <- a$j[ok]
  }
  if (anyNA(a$i)) return(dist_missing(1L))
  if (!length(a$i)) return(dist_degenerate(f(numeric())))
  if (.Generic == "sum" && all(a$w == 1L) && !anyDuplicated(a$i) &&
      !all(family(a$x) == "sample")) {
    return(sum(a$x))
  }
  variates_joint(
    op, a,
    draws_fn = function(d, pos) matrix(apply(d[[1L]], 1L, f)),
    combine = if (.Generic == "sum") matrix(1, 1L, length(a$i))
  )
}
