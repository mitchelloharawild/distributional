# Transformations with different constants, such as `log(dist + 1:3)`
#
# Arithmetic with a vector of numbers gives each distribution its own function,
# with the numbers as constants. Functions with the same code other than their
# constants are evaluated together, by replacing the constants with vectors. This
# needs every function that the code calls to work on each value separately.

# A function for each of several distributions. `expr` is in terms of `x` and the
# constants `k[[1]]`, `k[[2]]`, ..., which are vectors with a value for each
# function. Points are paired with the functions, so `x` must be the same size.
paired_fn <- function(expr, k) {
  force(expr)
  force(k)
  structure(
    function(x) eval(expr, list(x = x, k = k), baseenv()),
    expr = expr, k = k, class = "paired_fn"
  )
}

# The functions for the distributions `i`, which is an ordinary function (for any
# number of points) if there is only one. Other transformations are the same
# function for every distribution.
fn_slice <- function(f, i) {
  if (!inherits(f, "paired_fn")) return(f)
  k <- lapply(attr(f, "k"), `[`, i)
  out <- paired_fn(attr(f, "expr"), k)
  if (length(k[[1L]]) == 1L) unclass(out) else out
}

# Group ids of the distinct pairs of distributions and their functions `...`
distinct_id <- function(dist, ...) {
  id <- vec_group_id(dist)
  k <- unlist(lapply(list(...), attr, "k"), recursive = FALSE)
  if (!length(k)) return(id)
  names(k) <- paste0("k", seq_along(k))
  vec_group_id(vctrs::new_data_frame(c(list(dist = as.vector(id)), k)))
}

# The members of the Math and Ops groups work on each value separately, other than
# the cumulative functions. All of these are primitive functions.
elementwise_fns <- c(
  "+", "-", "*", "/", "^", "%%", "%/%", "==", "!=", "<", "<=", ">", ">=", "!", "&", "|",
  "abs", "sign", "sqrt", "ceiling", "floor", "trunc", "round", "signif",
  "exp", "log", "expm1", "log1p", "log2", "log10",
  "cos", "sin", "tan", "cospi", "sinpi", "tanpi", "acos", "asin", "atan",
  "cosh", "sinh", "tanh", "acosh", "asinh", "atanh",
  "lgamma", "gamma", "digamma", "trigamma"
)

# Describe the function `f` by the `expr` and `k` of `paired_fn()`, or `NULL` if it
# has code that isn't known to work on each value separately.
fn_parts <- function(f) {
  k <- list()
  constant <- function(value) {
    if (!is.numeric(value) || length(value) != 1L || is.object(value)) return(NULL)
    k[[length(k) + 1L]] <<- as.vector(unname(value))
    call("[[", quote(k), length(k))
  }
  # `args` has the arguments of the function that `e` is in the body of
  walk <- function(e, env, args) {
    if (is.numeric(e)) return(constant(e))
    if (is.symbol(e)) {
      name <- as.character(e)
      if (!nzchar(name)) return(NULL)
      return(if (name %in% names(args)) args[[name]] else constant(get0(name, env)))
    }
    if (!is.call(e) || length(e) < 2L) return(NULL)
    fn <- e[[1L]]
    op <- NULL
    if (is.symbol(fn)) {
      op <- as.character(fn)
      fn <- get0(op, env, mode = "function")
    }
    if (!is.function(fn)) return(NULL)

    if (is.primitive(fn)) {
      if (is.null(op) || !identical(fn, baseenv()[[op]])) op <- prim_name(fn)
      if (op %in% c("(", "{") && length(e) == 2L) return(walk(e[[2L]], env, args))
      if (!op %in% elementwise_fns) return(NULL)
      values <- lapply(as.list(e)[-1L], walk, env, args)
      if (any(vapply(values, is.null, logical(1L)))) return(NULL)
      return(as.call(c(as.symbol(op), values)))
    }

    # Replace a call to another function with its code
    if ("..." %in% names(formals(fn))) return(NULL)
    e <- tryCatch(match.call(fn, e), error = function(e) NULL)
    if (is.null(e)) return(NULL)
    values <- lapply(as.list(e)[-1L], walk, env, args)
    defaults <- formals(fn)[!names(formals(fn)) %in% names(values)]
    values[names(defaults)] <- lapply(defaults, walk, environment(fn), values)
    if (any(vapply(values, is.null, logical(1L)))) return(NULL)
    walk(body(fn), environment(fn), values)
  }
  if (is.primitive(f)) {
    expr <- walk(call(prim_name(f), quote(x)), baseenv(), list(x = quote(x)))
  } else if (length(formals(f)) == 1L) {
    expr <- walk(body(f), environment(f), stats::setNames(list(quote(x)), names(formals(f))))
  } else {
    expr <- NULL
  }
  if (is.null(expr) || !"x" %in% all.vars(expr)) return(NULL)
  list(expr = expr, k = k)
}

# Group the functions `fns` (which can be `NULL`) by those that can be evaluated
# together, returning their `fn_parts()` and a `key` for each group.
fn_templates <- function(fns) {
  parts <- lapply(fns, function(f) if (!is.null(f)) fn_parts(f))
  key <- vapply(seq_along(fns), function(i) {
    if (is.null(fns[[i]])) return("NULL")
    if (is.null(parts[[i]])) return(as.character(i))
    paste(c(vapply(parts[[i]]$k, typeof, character(1L)), deparse(parts[[i]]$expr)), collapse = "\n")
  }, character(1L))
  list(parts = parts, key = key)
}

# Combine the `fn_parts()` of functions with the same key
fn_combine <- function(parts) {
  if (is.null(parts[[1L]])) return(NULL)
  k <- lapply(seq_along(parts[[1L]]$k), function(j) unlist(lapply(parts, function(p) p$k[[j]])))
  paired_fn(parts[[1L]]$expr, k)
}
