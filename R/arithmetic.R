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

# Apply `op` to the draws of samples, paired by position
sample_arith <- function(op, e1, e2) {
  draws <- lapply(list(e1, e2), function(e) {
    if (!inherits(e, "dist_sample")) return(vctrs::vec_chop(unname(e)))
    lapply(seq_len(nrow(e[["x"]])), param_slice, x = e[["x"]])
  })
  draws <- vctrs::vec_recycle_common(!!!draws)
  draws <- pair_draws(draws[[1L]], draws[[2L]])
  wrap_dist(list(sample_from_list(.mapply(match.fun(op), draws, NULL))))
}

# Give the paired samples in the lists `x` and `y` the same number of draws. The
# samples of each list are the same size, as records hold them in one array. A
# single draw is a constant. Otherwise, samples with different numbers of draws
# can't be from a joint distribution, so the smaller ones are resampled.
pair_draws <- function(x, y) {
  if (!length(x)) return(list(x, y))
  nx <- vctrs::vec_size(x[[1L]])
  ny <- vctrs::vec_size(y[[1L]])
  if (nx == ny || nx <= 1L || ny <= 1L) return(list(x, y))

  warn(c(
    sprintf("Pairing samples with different numbers of draws (%i and %i).", nx, ny),
    i = "The smaller sample is randomly resampled, which assumes that the samples are independent."
  ), call = NULL)
  if (nx < ny) {
    x <- lapply(x, resample_draws, n = ny)
  } else {
    y <- lapply(y, resample_draws, n = nx)
  }
  list(x, y)
}

# Repeat the draws of `x` up to size `n` in a random order. Every draw is used as
# equally as possible, with a random selection for any incomplete repeat.
resample_draws <- function(x, n) {
  size <- vctrs::vec_size(x)
  i <- c(rep(seq_len(size), n %/% size), sample.int(size, n %% size))
  vctrs::vec_slice(x, i[sample.int(n)])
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
