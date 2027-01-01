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
# of `distribution` vectors). Repeated distributions are matched by their copy
# number from unfurling, and otherwise in order.
match_joints <- function(a, b) {
  id <- length(a$x) + seq_along(b$x)
  key <- function(loc, k) {
    hash <- vapply(k, function(i) {
      x <- dist_elem(loc$x, i)
      # Functions are identified by reference, as they can contain any data
      if (inherits(x, "dist_chain")) {
        x <- list(x[[".copy"]], x[["init"]], x[["steps"]], lapply(c(x[["dist"]], x[["update"]]), rlang::obj_address))
      }
      rlang::hash(x)
    }, character(1L))
    paste(hash, stats::ave(seq_along(hash), hash, FUN = seq_along))
  }
  multi_a <- which(a$w > 1L)
  multi_b <- which(b$w > 1L)
  at <- match(key(b, multi_b), key(a, multi_a))
  id[multi_b[!is.na(at)]] <- multi_a[at[!is.na(at)]]
  id
}

# Group positions which share a distribution, from the matrix `ids` of the
# distributions of each position (a column for each operand). Groups are labelled
# with the smallest label of any position they are linked to.
joint_components <- function(ids) {
  group <- seq_len(nrow(ids))
  label <- integer(max(ids, 0L))
  repeat {
    # The smallest label is assigned last, so it is the one kept
    o <- order(rep(group, ncol(ids)), decreasing = TRUE)
    label[ids[o]] <- rep(group, ncol(ids))[o]
    new <- do.call(pmin, lapply(seq_len(ncol(ids)), function(k) label[ids[, k]]))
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

#' @export
gaussian_moments.dist_degenerate <- function(x) {
  if (!is.numeric(x[["x"]])) return(NULL)
  list(mu = as.double(x[["x"]]), sigma = matrix(0))
}
#' @export
gaussian_moments.bundle <- function(x) {
  moments <- lapply(dist_chop(field(x, "dist")[[1L]]), function(d) gaussian_moments(dist_elem(d, 1L)))
  if (any(vapply(moments, is.null, logical(1L)))) return(NULL)
  mu <- unlist(lapply(moments, `[[`, "mu"))
  sigma <- matrix(0, length(mu), length(mu))
  end <- 0L
  for (m in moments) {
    at <- end + seq_along(m$mu)
    sigma[at, at] <- m$sigma
    end <- end + length(m$mu)
  }
  list(mu = mu, sigma = sigma)
}

# The joint distribution of the sum of `coef[[k]] * x[at[[k]]]` over `k`, plus
# `shift`, for the independent distributions `recs` (single records) stacked in
# `x`: a multivariate t distribution, the moments of a normal distribution, or
# `NULL` if unsupported. `combine` is a linear function of the columns of a
# matrix, which is applied to the result.
linear_joint <- function(recs, at, coef, shift, combine = NULL) {
  mvt <- length(recs) == 1L && inherits(recs[[1L]], "dist_mvt")
  moments <- if (mvt) {
    x <- recs[[1L]]
    list(list(mu = param_slice(x[["mu"]], 1L), sigma = param_slice(x[["sigma"]], 1L)))
  } else {
    lapply(recs, gaussian_moments)
  }
  if (any(vapply(moments, is.null, logical(1L)))) return(NULL)

  x_mu <- unlist(lapply(moments, `[[`, "mu"))
  x_sigma <- matrix(0, length(x_mu), length(x_mu))
  end <- 0L
  for (m in moments) {
    i <- end + seq_along(m$mu)
    x_sigma[i, i] <- m$sigma
    end <- end + length(m$mu)
  }
  mu <- shift
  sigma <- 0
  for (k in seq_along(at)) {
    mu <- mu + coef[[k]] * x_mu[at[[k]]]
    for (l in seq_along(at)) {
      sigma <- sigma + tcrossprod(coef[[k]], coef[[l]]) * x_sigma[at[[k]], at[[l]], drop = FALSE]
    }
  }
  if (!is.null(combine)) {
    mu <- as.vector(combine(as.matrix(mu)))
    sigma <- combine(t(combine(sigma)))
  }
  if (!mvt) return(list(mu = mu, sigma = sigma))
  if (length(mu) == 1L) return(dist_student_t(x[["df"]], mu, sqrt(sigma[1L])))
  dist_multivariate_t(x[["df"]], list(mu), list(sigma))
}

# Distributions from the results of `joint_compute()`. Normal distributions and
# samples are each built together, which is much faster than combining them.
joint_dists <- function(x) {
  type <- vapply(x, function(r) {
    if (is_distribution(r)) return("dist")
    paste(if (is.null(r$sigma)) "sample" else "normal", if (length(r$mu) == 1L) "1" else "k")
  }, character(1L))
  parts <- lapply(split(x, factor(type, unique(type))), function(r) {
    if (is_distribution(r[[1L]])) return(do.call(c, r))
    if (is.null(r[[1L]]$sigma)) return(dist_sample(lapply(r, `[[`, "draws")))
    mu <- lapply(r, `[[`, "mu")
    sigma <- lapply(r, `[[`, "sigma")
    if (length(mu[[1L]]) == 1L) return(dist_normal(unlist(mu), sqrt(unlist(sigma))))
    dist_multivariate_normal(mu, sigma)
  })
  at <- order(unlist(split(seq_along(x), factor(type, unique(type)))))
  # `c()` would check the parameters for missing values, which is slow for draws
  # and large covariance matrices
  class_distribution(unname(parts))[at]
}

abort_variates_op <- function(op, dist) {
  abort(c(
    sprintf("Can't compute `%s` for the variates of %s.", op, paste0("`", unique(format(dist)), "`", collapse = " and ")),
    i = "Use samples of the distributions instead, with `dist_sample(x, times)` before unfurling."
  ), call = NULL)
}

# The draws of a sample as a matrix with a column for each variate
sample_matrix <- function(x) {
  as.matrix(param_slice(x[["x"]], 1L))
}

# Compute the joint distribution of an operation on the positions `pos` of the
# operands `args`, for `joint_dists()`:
#
# * `draws_fn(draws, pos)` gives the draws of the result from a list of the
#   draws of each operand (a matrix with a column for each position).
# * `linear` has the coefficient of each operand (`coef`, a list) and the
#   constant (`shift`) for each position, or is `NULL` if `op` isn't linear.
# * `combine` is applied to the columns of the result (for cumulative and total
#   sums).
joint_compute <- function(pos, op, args, ids, draws_fn, linear, combine = NULL) {
  u <- unique(as.vector(ids[pos, ]))
  recs <- lapply(match(u, ids[pos, ]) - 1L, function(at) {
    a <- args[[at %/% length(pos) + 1L]]
    dist_elem(a$x, a$i[pos[at %% length(pos) + 1L]])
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
    out <- as.matrix(draws_fn(draws, pos))
    return(list(draws = if (ncol(out) == 1L) as.vector(out) else out, mu = seq_len(ncol(out))))
  }

  out <- if (!is.null(linear)) {
    w <- vapply(recs, function(r) n_variates(r), integer(1L))
    offset <- cumsum(w) - w
    at <- lapply(seq_along(args), function(k) offset[match(ids[pos, k], u)] + args[[k]]$j[pos])
    linear_joint(recs, at, lapply(linear$coef, `[`, pos), linear$shift[pos], combine)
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
  ids <- matrix(ids, n, length(args))
  if (length(args) == 2L) ids[, 2L] <- match_joints(args[[1L]], args[[2L]])[ids[, 2L]]
  ok <- which(!missing & stats::complete.cases(ids))
  index <- rep(NA_integer_, n)
  if (!length(ok)) return(class_variates(x = args[[1L]]$x[0L], i = index))

  group <- joint_components(ids[ok, , drop = FALSE])
  multi <- Reduce(`|`, lapply(args, function(a) a$w[a$i[ok]] > 1L))
  native <- !(group %in% group[multi | duplicated(group)])
  out <- NULL
  if (any(native)) {
    pos <- ok[native]
    dists <- lapply(args, function(a) {
      variates(a$x) <- NULL
      a$x[a$i[pos]]
    })
    out <- native_fn(dists, pos)
    index[pos] <- seq_along(pos)
  }
  size <- sum(native)
  joint <- unname(split(ok[!native], group[!native]))
  index[unlist(joint)] <- size + seq_along(unlist(joint))
  if (length(joint)) {
    joints <- joint_dists(lapply(joint, joint_compute, op = op, args = args, ids = ids, draws_fn = draws_fn, linear = linear))
    out <- if (is.null(out)) joints else class_distribution(list(out, joints))
  }

  # The names of the variates still apply if each result has all of them
  a <- args[[1L]]
  vars <- variates(a$x)
  if (!is.null(vars) && !any(native) && length(ok) == n &&
      identical(a$i, rep(seq_along(a$w), a$w)) &&
      identical(a$j, unlist(lapply(a$w, seq_len))) &&
      identical(lengths(joint), as.integer(a$w))) {
    variates(out) <- vars
  }
  class_variates(x = out, i = index)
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
# positions are the variates of one joint distribution. `combine` applies the
# function to each column of a matrix, if it is linear.
variates_joint <- function(op, a, draws_fn, combine) {
  n <- length(a$i)
  joint_dists(list(joint_compute(
    seq_len(n), op, list(a), matrix(a$i, n), draws_fn,
    linear = if (!is.null(combine)) list(coef = list(rep(1, n)), shift = numeric(n)),
    combine = combine
  )))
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
    combine = if (.Generic == "cumsum") function(x) matrix(apply(x, 2L, cumsum), nrow(x))
  )
  variates_layout(class_variates(x = out, i = c(keep, rep(NA_integer_, n - k))), x)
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
  dist <- a$x[a$i]
  if (.Generic == "sum" && all(a$w[a$i] == 1L) && !anyDuplicated(a$i) &&
      !all(family(dist) == "sample")) {
    return(sum(dist))
  }
  variates_joint(
    op, a,
    draws_fn = function(d, pos) matrix(apply(d[[1L]], 1L, f)),
    combine = if (.Generic == "sum") function(x) t(colSums(x))
  )
}
