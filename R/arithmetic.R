# Arithmetic between the records of two families (or a record and a number) uses
# S7 methods for the base operators, dispatched on both operands. The operands
# are paired by position (either may have size 1), and methods return a
# `distribution` vector. The left operand's class is matched first, so avoid
# `S7::class_any` or `class_dist_default` as the second class of a family's
# method, as it would be used for missing distributions.
#
# Both operands are always independent, even if they are identical. R can't tell
# if two uses of a distribution are meant to be the same random variable.

arith_ops <- c("+", "-", "*", "/", "^", "%%", "%/%")

# Prepare the operands of arithmetic: values which aren't numbers are degenerate
# distributions, and distributions paired with a missing value become missing.
# `NULL` is returned when the operands don't need to be changed.
arith_operands <- function(e1, e2) {
  args <- list(e1, e2)
  is_dist <- vapply(args, is_distribution, logical(1L))
  if (all(is_dist)) return(NULL)
  value <- args[[which(!is_dist)]]
  missing <- is.na(value)
  if (is.numeric(value) && !any(missing)) return(NULL)
  if (any(missing)) {
    if (all(missing)) value <- rep_len(1, length(value)) else value[missing] <- value[!missing][1L]
    n <- vctrs::vec_size_common(!!!args, .call = NULL)
    x <- vctrs::vec_recycle(args[[which(is_dist)]], n)
    x[rep_len(missing, n)] <- NA
    args[[which(is_dist)]] <- x
  }
  args[[which(!is_dist)]] <- if (is.numeric(value)) value else dist_degenerate(value)
  args
}

abort_arith <- function(op, e1, e2) {
  abort(c(
    sprintf(
      "The %s operation is not supported for <%s> and <%s>",
      op, class(e1)[1L], class(e2)[1L]
    ),
    i = "Distributions are independent of each other, including when the same one is used twice.",
    i = sprintf("To use one random variable several times, use `dist_transformed()` (such as `dist_transformed(x, function(x) x %s exp(x))`).", op)
  ), call = NULL)
}

assert_univariate <- function(x) {
  if (dist_is_multivariate(x)) {
    abort("Transformations of multivariate distributions are not yet supported.", call = NULL)
  }
}

# Transform the distributions `x` by `op` with a constant, composing it with any
# existing transformation. One function is made for each unique transformation.
transform_constant <- function(op, x, constant, dist_first) {
  assert_univariate(x)
  args <- vctrs::vec_recycle_common(x = x, constant = unname(constant))
  x <- args$x
  constant <- args$constant
  binary_inverse <- if (dist_first) get_binary_inverse_1 else get_binary_inverse_2
  apply_op <- function(arg, i) {
    new_function(exprs(x = ), if (dist_first) {
      expr((!!sym(op))(!!arg, !!constant[[i]]))
    } else {
      expr((!!sym(op))(!!constant[[i]], !!arg))
    })
  }

  if (!inherits(x, "dist_transformed")) {
    return(dist_transformed(
      wrap_dist(list(x)),
      fns_by_group(function(i) apply_op(quote(x), i), constant),
      fns_by_group(function(i) binary_inverse(op, constant[[i]]), constant)
    ))
  }

  tf <- x[["transform"]]
  inv <- x[["inverse"]]
  key_tf <- fn_group_id(tf)
  key_inv <- fn_group_id(inv)
  dist_transformed(
    x[["dist"]],
    fns_by_group(function(i) apply_op(expr((!!tf[[i]])(x)), i), key_tf, key_inv, constant),
    fns_by_group(function(i) {
      compose_inverse(inv[[i]], binary_inverse(op, constant[[i]]))
    }, key_tf, key_inv, constant)
  )
}

# Apply `op` to the draws of samples, paired by position. Each dimension
# (distributions, draws and variates) is recycled from size 1, and numbers have
# one draw and variate.
sample_arith <- function(op, e1, e2) {
  draws <- lapply(list(e1, e2), function(e) if (inherits(e, "dist_sample")) e[["x"]] else as.array(unname(e)))
  rank <- max(lengths(lapply(draws, dim)))
  dims <- vapply(draws, function(x) c(dim(x), rep(1L, rank - length(dim(x)))), integer(rank))
  differs <- dims[, 1L] != dims[, 2L] & dims[, 1L] != 1L & dims[, 2L] != 1L
  # Samples with different numbers of draws can't be from a joint distribution,
  # so the smaller ones are resampled
  resample <- differs[2L] && all(dims[2L, ] > 0L)
  bad <- setdiff(which(differs), if (resample) 2L)
  if (length(bad)) {
    abort(sprintf(
      "Can't combine samples with %i and %i %s. The sizes must be the same, or 1.",
      dims[bad[1L], 1L], dims[bad[1L], 2L], c("distributions", "draws", "variates")[bad[1L]]
    ), call = NULL)
  }
  size <- ifelse(dims[, 1L] == 1L, dims[, 2L], dims[, 1L])
  if (resample) {
    size[2L] <- max(dims[2L, ])
    warn(c(
      sprintf("Pairing samples with different numbers of draws (%i and %i).", dims[2L, 1L], dims[2L, 2L]),
      i = "The smaller sample is randomly resampled, which assumes that the samples are independent."
    ), call = NULL)
  }
  draws <- lapply(1:2, function(j) {
    x <- array(draws[[j]], dims[, j])
    i <- lapply(seq_len(rank), function(k) {
      if (dims[k, j] == 1L) rep_len(1L, size[k]) else seq_len(dims[k, j])
    })
    x <- do.call(`[`, c(list(x), i, drop = FALSE))
    if (resample && dims[2L, j] < size[2L]) resample_draws(x, size[2L]) else x
  })
  x <- match.fun(op)(draws[[1L]], draws[[2L]])
  wrap_dist(list(vctrs::new_rcrd(list(x = x), class = c("dist_sample", "dist_default"))))
}

# Repeat the draws in the array `x` (distributions x draws x variates) up to `n`
# draws in a random order, separately for each distribution. Every draw is used as
# equally as possible, with a random selection for any incomplete repeat.
resample_draws <- function(x, n) {
  d <- dim(x)
  size <- d[2L]
  i <- vapply(seq_len(d[1L]), function(j) {
    i <- c(rep(seq_len(size), n %/% size), sample.int(size, n %% size))
    i[sample.int(n)]
  }, integer(n))
  # The position of each draw in the first variate, where the others follow
  pos <- as.vector(row(t(i)) + d[1L] * (t(i) - 1L))
  k <- prod(d[-(1:2)])
  array(x[rep(pos, k) + rep((seq_len(k) - 1L) * d[1L] * size, each = length(pos))], c(d[1L], n, d[-(1:2)]))
}

# The value of degenerate distributions as a number
degenerate_number <- function(op, x, e1, e2) {
  value <- x[["x"]]
  if (!is.numeric(value) && !is.logical(value)) abort_arith(op, e1, e2)
  value + 0L
}

# ------------------------------------------------------------------------
# Default methods
# ------------------------------------------------------------------------

S7::method(`+`, list(class_dist_default, class_dist_default)) <- function(e1, e2) {
  assert_univariate(e1)
  assert_univariate(e2)
  dist_convolved(wrap_dist(list(e1)), wrap_dist(list(e2)))
}
S7::method(`-`, list(class_dist_default, class_dist_default)) <- function(e1, e2) {
  wrap_dist(list(e1)) + -wrap_dist(list(e2))
}
S7::method(`-`, list(class_dist_default, S7::class_numeric)) <- function(e1, e2) e1 + -e2
S7::method(`+`, list(S7::class_numeric, class_dist_default)) <- function(e1, e2) e2 + e1
S7::method(`*`, list(S7::class_numeric, class_dist_default)) <- function(e1, e2) e2 * e1

# Register the methods which are the same for every operator
for (op in arith_ops) local({
  op <- op
  register <- function(class1, class2, fn) {
    S7::`method<-`(get(op, baseenv()), list(class1, class2), value = fn)
  }

  if (!op %in% c("+", "-")) {
    register(class_dist_default, class_dist_default, function(e1, e2) abort_arith(op, e1, e2))
  }
  if (op != "-") {
    register(class_dist_default, S7::class_numeric, function(e1, e2) transform_constant(op, e1, e2, TRUE))
  }
  if (!op %in% c("+", "*")) {
    register(S7::class_numeric, class_dist_default, function(e1, e2) transform_constant(op, e2, e1, FALSE))
  }

  sample_method <- function(e1, e2) sample_arith(op, e1, e2)
  register(class_dist_sample, class_dist_sample, sample_method)
  register(class_dist_sample, S7::class_numeric, sample_method)
  register(S7::class_numeric, class_dist_sample, sample_method)

  # Degenerate distributions are constants
  register(class_dist_degenerate, class_dist_degenerate, function(e1, e2) {
    x1 <- degenerate_number(op, e1, e1, e2)
    dist_degenerate(match.fun(op)(x1, degenerate_number(op, e2, e1, e2)))
  })
  register(class_dist_degenerate, S7::class_numeric, function(e1, e2) {
    dist_degenerate(match.fun(op)(degenerate_number(op, e1, e1, e2), e2))
  })
  register(S7::class_numeric, class_dist_degenerate, function(e1, e2) {
    dist_degenerate(match.fun(op)(e1, degenerate_number(op, e2, e1, e2)))
  })
  register(class_dist_default, class_dist_degenerate, function(e1, e2) {
    match.fun(op)(wrap_dist(list(e1)), degenerate_number(op, e2, e1, e2))
  })
  register(class_dist_degenerate, class_dist_default, function(e1, e2) {
    match.fun(op)(degenerate_number(op, e1, e1, e2), wrap_dist(list(e2)))
  })

  # Missing distributions give missing results
  na_method <- function(e1, e2) dist_missing(vctrs::vec_size_common(e1, e2))
  register(class_dist_na, class_dist_na, na_method)
  register(class_dist_na, class_dist_default, na_method)
  register(class_dist_default, class_dist_na, na_method)
  register(class_dist_na, class_dist_degenerate, na_method)
  register(class_dist_degenerate, class_dist_na, na_method)
  register(class_dist_na, S7::class_numeric, na_method)
  register(S7::class_numeric, class_dist_na, na_method)
})
rm(op)
