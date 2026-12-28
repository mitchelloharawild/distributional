#' Create a distribution from p/d/q/r style functions
#'
#' @description
#' `r lifecycle::badge('maturing')`
#'
#' If a distribution is not yet supported, you can vectorise p/d/q/r functions
#' using this function. `dist_wrap()` stores the distributions parameters, and
#' provides wrappers which call the appropriate p/d/q/r functions.
#'
#' Using this function to wrap a distribution should only be done if the
#' distribution is not yet available in this package. If you need a distribution
#' which isn't in the package yet, consider making a request at
#' https://github.com/mitchelloharawild/distributional/issues.
#'
#' @param dist The name of the distribution used in the functions (name that is
#' prefixed by p/d/q/r)
#' @param ... Arguments used to parameterise the distribution. Unnamed arguments
#' are passed to the p/d/q/r functions by position.
#' @param package The package from which the distribution is provided. If NULL,
#' the calling environment's search path is used to find the distribution
#' functions. Alternatively, an arbitrary environment can also be provided here.
#' @param discrete Is the wrapped distribution discrete, with all of its mass on
#' integers? The default (`NULL`) detects this from the random generation (`r`)
#' and cumulative probability (`p`) functions: a distribution is discrete if `r`
#' returns integers, or if it returns whole numbers and `p` is constant between
#' them. Use `TRUE` or `FALSE` if this isn't correct, such as if there is no `r`
#' function. Discrete distributions with mass between the integers (such as on
#' 0.5, 1, 1.5, ...) aren't supported.
# #' @param p,d,q,r The functions used to compute the p/d/q/r
# #' (pdf/cdf/quantile/generate)
#'
#' @details
#'
#' The `dist_wrap()` function provides a generic interface to create distribution
#' objects from any set of p/d/q/r style functions. The statistical properties
#' depend on the specific distribution being wrapped.
#'
#' The limits of a wrapped distribution's `support()` are found from its `q` and
#' `d` functions, and whether it is discrete from its `r` and `p` functions unless
#' `discrete` is given. Methods such as `mean()`, `variance()` and `hdr()` treat
#' the `d` function of a discrete distribution as a mass function, and that of a
#' continuous distribution as a density. They are wrong if the type is wrong: the
#' mean of a discrete distribution taken to be continuous is often 0.
#'
#' Arguments of the p/d/q/r functions which are called `dist`, `package` or
#' `discrete` can't be given by name, so pass them by position instead.
#'
#' @examples
#' dist <- dist_wrap("norm", mean = 1:3, sd = c(3, 9, 2))
#'
#' density(dist, 1) # dnorm()
#' cdf(dist, 4) # pnorm()
#' quantile(dist, 0.975) # qnorm()
#' generate(dist, 10) # rnorm()
#'
#' # Distributions on the integers are detected, or can be declared with
#' # `discrete = TRUE`.
#' dist <- dist_wrap("binom", size = 10, prob = 0.3, discrete = TRUE)
#' support(dist)
#' mean(dist)
#'
#' library(actuar)
#' dist <- dist_wrap("invparalogis", package = "actuar", shape = 2, rate = 2)
#' density(dist, 1) # actuar::dinvparalogis()
#' cdf(dist, 4) # actuar::pinvparalogis()
#' quantile(dist, 0.975) # actuar::qinvparalogis()
#' generate(dist, 10) # actuar::rinvparalogis()
#'
#' @export
dist_wrap <- function(dist, ..., package = NULL, discrete = NULL){
  vec_assert(dist, character(), 1L)
  if(is.null(package)) {
    env <- rlang::caller_env()
  } else if (is.character(package)) {
    env <- rlang::ns_env(package)
  } else {
    env <- as.environment(package)
  }
  par <- list2(dist = dist, env = list(env), ...)
  if (!is.null(discrete)) {
    discrete <- vec_cast(discrete, logical())
    if (anyNA(discrete)) abort("`discrete` must be `TRUE`, `FALSE` or `NULL`, not `NA`.")
    par <- c(par, list(discrete = discrete))
  }
  par <- vec_recycle_common(!!!par)
  # Record fields must be named, so name unnamed (positional) arguments by order
  unnamed <- which(names(par) == "")
  names(par)[unnamed] <- paste0(".arg", seq_along(unnamed))
  out <- new_dist(!!!par, class = "dist_wrap")
  if (!is.null(discrete)) return(out)
  # Detected once here, rather than whenever the support is needed
  new_dist(!!!par, discrete = wrap_is_discrete(out), class = "dist_wrap")
}

# Fields which describe the wrapped distribution itself, rather than parameters
# of the p/d/q/r functions
dist_wrap_fields <- c("dist", "env", "discrete")

# The wrapped distribution's parameters, as arguments for the p/d/q/r functions
dist_wrap_args <- function(x){
  par <- dist_fields_except(x, dist_wrap_fields)
  names(par)[grepl("^\\.arg[0-9]+$", names(par))] <- ""
  par
}

# Elements wrapping the same functions (same distribution name and environment)
# share one call, so `get()` runs once per group. Returns the positions of each
# group, and the function (prefixed by `prefix`) to call on them.
dist_wrap_groups <- function(x, prefix){
  nm <- x[["dist"]]
  env <- x[["env"]]
  key <- paste(nm, vapply(env, rlang::obj_address, character(1L)))
  lapply(split(seq_along(key), factor(key, unique(key))), function(idx){
    list(
      idx = idx,
      fn = get(paste0(prefix, nm[[idx[[1L]]]]), envir = env[[idx[[1L]]]], mode = "function")
    )
  })
}

# Call the wrapped function `prefix` + dist once per group, with the remaining
# fields (and `arg`, when it has one value per distribution) subset to the group.
# `call` is given the function, the group's first argument and its parameters.
dist_wrap_apply <- function(x, prefix, arg, call){
  n <- vec_size(x)
  par <- dist_wrap_args(x)
  per_dist <- vec_size(arg) != 1L
  out <- vector("list", n)
  for (g in dist_wrap_groups(x, prefix)) {
    idx <- g$idx
    res <- call(
      g$fn,
      if (per_dist) vec_slice(arg, idx) else arg,
      lapply(par, vec_slice, i = idx)
    )
    out[idx] <- vec_chop(vec_recycle(res, length(idx)))
  }
  vec_c(!!!out)
}

#' @export
format.dist_wrap <- function(x, ...){
  par <- dist_fields_except(x, dist_wrap_fields)
  args <- if (length(par)) do.call(paste, c(unname(par), sep = ", ")) else character(vec_size(x))
  sprintf("%s(%s)", x[["dist"]], args)
}

# The data type of a wrapped distribution depends on the function it wraps.
#' @export
point_mass.dist_wrap <- point_mass_elementwise

#' @export
density.dist_wrap <- function(x, at, ...){
  dist_wrap_apply(x, "d", at, function(fn, at, par) do.call(fn, c(list(at), par)))
}

#' @export
log_density.dist_wrap <- function(x, at, ...){
  dist_wrap_apply(x, "d", at, function(fn, at, par) {
    # Use density(log = TRUE) if supported
    if(is.null(formals(fn)$log)){
      log(do.call(fn, c(list(at), par)))
    } else {
      do.call(fn, c(list(at), par, log = TRUE))
    }
  })
}

#' @export
cdf.dist_wrap <- function(x, q, ..., tail = "lower"){
  dist_wrap_apply(x, "p", q, function(fn, q, par) {
    if(tail == "lower") return(do.call(fn, c(list(q), par)))
    if("lower.tail" %in% names(formals(fn))) {
      do.call(fn, c(list(q), par, lower.tail = FALSE))
    } else {
      1 - do.call(fn, c(list(q), par))
    }
  })
}

#' @export
quantile.dist_wrap <- function(x, p, ..., tail = "lower"){
  dist_wrap_apply(x, "q", p, function(fn, p, par) {
    if(tail == "lower") return(do.call(fn, c(list(p), par)))
    if("lower.tail" %in% names(formals(fn))) {
      do.call(fn, c(list(p), par, lower.tail = FALSE))
    } else {
      do.call(fn, c(list(1 - p), par))
    }
  })
}

#' @export
generate.dist_wrap <- function(x, times, ...){
  par <- dist_wrap_args(x)
  out <- vector("list", vec_size(x))
  for (g in dist_wrap_groups(x, "r")) {
    idx <- g$idx
    t <- times[idx]
    gpar <- lapply(par, function(p) vec_rep_each(vec_slice(p, idx), t))
    out[idx] <- vec_chop(do.call(g$fn, c(list(sum(t)), gpar)), sizes = t)
  }
  out
}

#' @export
parameters.dist_wrap <- function(x, ...) {
  # All parameters except the distribution's environment and type
  dist_fields_except(x, c("env", "discrete"))
}

# The support is found as for any other distribution, except for whether it is
# on the integers
#' @export
support.dist_wrap <- function(x, ...) {
  if (vec_size(x) != 1L) {
    return(per_dist(x, support, ..., .combine = bind_c))
  }
  out <- NextMethod()
  proto <- field(out, "x")[[1L]]
  if (is.numeric(proto) || is.logical(proto)) {
    storage.mode(proto) <- if (x[["discrete"]]) "integer" else "double"
    field(out, "x") <- list(proto)
  }
  if (is.integer(proto) && !is.matrix(proto)) {
    lim <- wrap_lattice_limits(x, field(out, "lim")[[1L]])
    field(out, "lim") <- list(lim)
    # A finite limit is a point of the distribution
    field(out, "closed") <- list(is.finite(lim))
  }
  out
}

# Whether each of the wrapped distributions `x` (a distribution vector) is on the
# integers. This is if their draws are integers, or if they are whole numbers and
# the c.d.f. is constant between them. The latter is not so for a continuous
# distribution with a point mass (such as a zero inflated one), whose draws might
# all be 0. It is `FALSE` if the functions needed don't exist.
wrap_is_discrete <- function(x) {
  tryCatch(suppressWarnings({
    draws <- restore_rng(generate(x, 20), seed = 1)
    out <- vapply(draws, function(d) is.integer(d) || is.logical(d), logical(1L))
    # All large doubles are whole numbers
    whole <- vapply(draws, function(d) {
      is.double(d) && !is.matrix(d) && isTRUE(all(abs(d) < 1e9 & d == round(d)))
    }, logical(1L))
    check <- which(whole)
    if (!length(check)) return(out)
    dist <- rep(check, lengths(draws[check]))
    at <- unlist(draws[check])
    flat <- near(
      dist_paired(cdf, x[dist], q = at), dist_paired(cdf, x[dist], q = at + 0.5)
    )
    out[check] <- vapply(split(flat %in% TRUE, dist), all, logical(1L))
    out
  }), error = function(e) rep(FALSE, length(x)))
}

# The smallest and largest integers of a wrapped discrete distribution, from its
# quantiles `lim` at 0 and 1. These can be one step outside of the support, such
# as `ceiling(p * 6)` giving 0 for a die, so move a limit without any mass to
# the next integer if that has some.
wrap_lattice_limits <- function(x, lim) {
  # Allow for rounding error in the quantiles, as in `lattice_integer()`
  tol <- 1e-7 * pmax(1, abs(lim))
  finite <- is.finite(lim)
  lim[finite] <- c(ceiling(lim[1L] - tol[1L]), floor(lim[2L] + tol[2L]))[finite]
  inner <- lim + c(1, -1)
  mass <- tryCatch(
    suppressWarnings(density(wrap_dist(list(x)), c(lim, inner))[[1L]]),
    error = function(e) rep(NA_real_, 4L)
  )
  outside <- which(finite & mass[1:2] == 0 & mass[3:4] > 0)
  lim[outside] <- inner[outside]
  lim
}
