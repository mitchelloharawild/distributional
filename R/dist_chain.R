#' A chain of dependent distributions
#'
#' @description
#' `r lifecycle::badge('experimental')`
#'
#' The joint distribution of a sequence of steps, where the distribution of each
#' step depends on the values of the steps before it. A chain is described by its
#' initial state, the distribution of the next step given the state (`dist`), and
#' how the state changes once that step has a value (`update`). This includes
#' random walks, Markov chains, and the forecasts of models such as ARIMA and ETS.
#'
#' A chain is a single multivariate distribution with a variate for each step.
#' Use [subvec::unfurl_longer()] for a vector with one position for each step
#' (see [class_variates]).
#'
#' @param dist A function of the state and the number of the step, such as
#'   `function(state, i)`, which gives the (univariate) distribution of the step.
#' @param init The initial state of each chain. For states of a single number, a
#'   vector with a number for each chain. For states with several parts, a named
#'   list (one chain), or a data frame with a row for each chain. A list without
#'   names has the state of each chain, such as `list(c(1, 2))` for one chain
#'   with a state of two numbers.
#' @param update A function of the state, the value of the step and the number of
#'   the step, such as `function(state, y, i)`, which gives the next state. By
#'   default the next state is the value of the step.
#' @param steps The number of steps in each chain. A chain of one step is the
#'   distribution given by `dist`.
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_chain")`
#'
#'   **Writing `dist` and `update`**: Many paths are computed together, so these
#'   functions must be vectorised over paths. Each number in the state is a vector
#'   with a value for each path, and each part of the state with several numbers
#'   (such as seasonal states) is a matrix with a row for each path. Use
#'   `state$s[, 1]` for the first number of `s`, and `cbind(state$s[, -1], new)`
#'   to replace it with a new last number. A single number can be kept as a matrix
#'   by giving it as `matrix(x, 1)`.
#'
#'   Parameters can be part of the state, which allows them to differ between
#'   chains. Change only the other parts of the state in `update` to keep them.
#'
#'   The arguments are always given by position, so they can have any names (such as
#'   `t` for the step number of a time series). The step number is a single number
#'   from 1 to `steps`, which is the same for all paths.
#'
#'   In the following, let \eqn{Y_1, \ldots, Y_h} be the steps of the chain, and
#'   \eqn{f(y \mid x)} be the density of `dist` given the state \eqn{x}.
#'
#'   **Probability density function**: The product of the densities of each step
#'   given the earlier steps, which is exact,
#'
#'   \deqn{
#'     f(y_1, \ldots, y_h) = \prod_{t=1}^h f(y_t \mid x_{t-1})
#'   }{
#'     f(y_1, ..., y_h) = prod_{t=1}^h f(y_t | x_{t-1})
#'   }
#'
#'   where \eqn{x_t} is the state after step \eqn{t}.
#'
#'   **Linear normal chains**: If each step is normal with a mean that is linear
#'   in the earlier steps and a variance that doesn't depend on them, the chain is
#'   a multivariate normal distribution. `dist_chain()` then gives the equivalent
#'   [dist_multivariate_normal()], which has exact statistics. This is found by
#'   comparing paths of the chain up to four standard deviations from its mean, so
#'   any changes in behaviour beyond these are ignored.
#'
#'   **Other chains**: Statistics other than the density are estimated from
#'   simulated paths, so they change slightly each time they are computed. The
#'   number of paths is given by the `times` argument of the statistic (5000 by
#'   default). Use [dist_sample()] to simulate the paths once, for statistics and
#'   arithmetic that all use the same paths.
#'
#'   **Support**: The support of the first step for every step, extended to
#'   infinity from any limits other than zero.
#'
#' @seealso [dist_sample()], [dist_multivariate_normal()],
#'   `vignette("chains", package = "distributional")` for ARIMA and ETS models.
#'
#' @examples
#' # A random walk from 10
#' dist <- dist_chain(function(y, i) dist_normal(y, 1), init = 10, steps = 4)
#' dist
#' covariance(dist)
#'
#' # The distribution of each step, which are dependent
#' steps <- subvec::unfurl_longer(dist)
#' hilo(steps, 80)
#' generate(steps, 3)
#' steps[4] - steps[3]
#'
#' # A random walk with steps that become more variable
#' variance(dist_chain(function(y, i) dist_normal(y, i), init = 10, steps = 4))
#'
#' # Simple exponential smoothing for two series, with their own parameters
#' dist_chain(
#'   dist = function(state, i) dist_normal(state$l, state$sigma),
#'   init = data.frame(l = c(10, 50), alpha = c(0.2, 0.6), sigma = c(1, 3)),
#'   update = function(state, y, i) {
#'     state$l <- state$l + state$alpha * (y - state$l)
#'     state
#'   },
#'   steps = 6
#' )
#'
#' # Counts which depend on the previous count
#' dist <- dist_chain(function(y, i) dist_poisson(2 + 0.5 * y), init = 3, steps = 4)
#' dist
#' mean(dist)
#' density(dist, cbind(3, 4, 2, 3))
#'
#' # Simulate its paths once
#' paths <- subvec::unfurl_longer(dist_sample(dist, 1000))
#' max(paths)
#'
#' @name dist_chain
#' @export
dist_chain <- function(dist, init, update = NULL, steps) {
  check_required(dist)
  check_required(init)
  check_required(steps)
  steps <- vec_cast(steps, integer())
  if (anyNA(steps) || any(steps < 1L)) abort("`steps` must be a positive number.")
  init <- chain_init(init)
  if (is.null(update)) {
    if (any(vapply(init, is.list, logical(1L)))) {
      abort("`update` is required for states with several parts.")
    }
    update <- function(state, y, i) y
  }
  args <- vec_recycle_common(
    dist = chain_functions(dist, "dist", 2L), init = init,
    update = chain_functions(update, "update", 3L), steps = steps
  )

  out <- rep(dist_missing(1L), length(args$steps))
  missing <- vapply(args$init, function(s) is.null(s) || anyNA(unlist(s)), logical(1L))
  for (at in split(which(!missing), args$steps[!missing])) {
    x <- lapply(args, vctrs::vec_slice, at)
    x$steps <- matrix(seq_len(x$steps[1L]), length(at), x$steps[1L], byrow = TRUE)
    out[at] <- new_chain(x[c("dist", "init", "update", "steps")])
  }
  out
}

# Chains with the same number of steps, as simpler distributions where possible
new_chain <- function(x) {
  n <- nrow(x$steps)
  h <- ncol(x$steps)
  out <- new_dist(!!!x, class = "dist_chain")
  for (at in chain_groups(x)) {
    first <- chain_first(x, at)
    if (h == 1L) {
      out[at] <- first
      next
    }
    if (!all(family(first) == "normal")) next
    mvn <- tryCatch(suppressWarnings(chain_as_mvnorm(x, at)), chain_error = function(e) NULL)
    if (is.null(mvn)) next
    linear <- !vapply(mvn$mu, is.null, logical(1L))
    if (any(linear)) out[at[linear]] <- dist_multivariate_normal(mvn$mu[linear], mvn$sigma[linear])
  }
  out
}

# The functions of each chain (with `n` arguments), as a list
chain_functions <- function(x, arg, n, call = rlang::caller_env()) {
  if (is.function(x)) x <- list(x)
  if (!is.list(x) || !all(vapply(x, is.function, logical(1L)))) {
    abort(sprintf("`%s` must be a function, or a list with a function for each chain.", arg), call = call)
  }
  few <- vapply(x, function(f) {
    args <- names(formals(args(f)))
    length(args) < n && !"..." %in% args
  }, logical(1L))
  if (any(few)) {
    abort(sprintf(
      "`%s` must be a function of %s.", arg,
      if (n == 2L) "the state and the step number, such as `function(state, i)`" else
        "the state, the value of the step and the step number, such as `function(state, y, i)`"
    ), call = call)
  }
  x
}

# The initial state of each chain as a list, where each part of a state has a
# single number, or a matrix with one row
chain_init <- function(init, call = rlang::caller_env()) {
  init <- if (is.data.frame(init)) {
    lapply(seq_len(nrow(init)), function(i) {
      lapply(init, function(x) if (is.matrix(x)) x[i, , drop = FALSE] else x[[i]])
    })
  } else if (is.matrix(init)) {
    lapply(seq_len(nrow(init)), function(i) init[i, , drop = FALSE])
  } else if (is.list(init)) {
    if (is.null(names(init))) init else list(init)
  } else {
    as.list(unname(init))
  }
  part <- function(x) {
    if (!is.numeric(x) && !is.logical(x)) {
      abort(sprintf("The initial state must be numeric, not <%s>.", class(x)[1L]), call = call)
    }
    if (is.matrix(x)) {
      if (nrow(x) != 1L) abort("Matrices in the initial state of a chain must have one row.", call = call)
      return(x)
    }
    if (length(x) == 1L) return(as.vector(unname(x)))
    matrix(x, 1L, dimnames = if (!is.null(names(x))) list(NULL, names(x)))
  }
  lapply(init, function(x) if (is.null(x)) NULL else if (is.list(x)) lapply(x, part) else part(x))
}

# Group chains which can be computed together, as they have the same functions
# and the same shape of state
chain_groups <- function(x) {
  key <- vapply(seq_along(x[["init"]]), function(i) {
    state <- x[["init"]][[i]]
    shape <- if (is.list(state)) paste(names(state), lapply(state, dim)) else paste(list(dim(state)))
    paste(c(rlang::obj_address(x[["dist"]][[i]]), rlang::obj_address(x[["update"]][[i]]), shape), collapse = " ")
  }, character(1L))
  unname(split(seq_along(key), factor(key, unique(key))))
}

# The initial states of the chains `i`, with a path for each. A single path is
# repeated, so that subsets of matrices in the state don't lose their dimensions.
chain_states <- function(x, i) {
  states <- x[["init"]][if (length(i) == 1L) c(i, i) else i]
  bind <- function(parts) if (is.matrix(parts[[1L]])) do.call(rbind, parts) else unlist(parts)
  if (!is.list(states[[1L]])) return(bind(states))
  parts <- lapply(seq_along(states[[1L]]), function(k) bind(lapply(states, `[[`, k)))
  stats::setNames(parts, names(states[[1L]]))
}

# Call a function given by the user for step `i`, describing any errors
chain_call <- function(arg, f, ...) {
  rlang::try_fetch(f(...), error = function(cnd) {
    abort(sprintf("Can't compute the `%s` function of a chain.", arg), class = "chain_error", parent = cnd, call = NULL)
  })
}

# The distribution of step `i` for each of `n` paths
chain_step <- function(dist, state, n, i) {
  d <- chain_call("dist", dist, state, i)
  if (!is_distribution(d)) {
    abort(sprintf("The `dist` function of a chain must give a distribution, not <%s>.", class(d)[1L]), call = NULL)
  }
  if (!length(d) %in% c(1L, max(n, 2L))) {
    abort(sprintf(
      "The `dist` function of a chain must give a distribution for each of the %i paths, not %i.", max(n, 2L), length(d)
    ), call = NULL)
  }
  if (any(n_variates(d) > 1L, na.rm = TRUE)) abort("The steps of a chain must be univariate distributions.", call = NULL)
  if (n == 1L) d[1L] else d
}

# The distribution of the first step for each of the chains `i`, which share
# their functions
chain_first <- function(x, i) {
  chain_step(x[["dist"]][[i[1L]]], chain_states(x, i), length(i), 1L)
}

# Step through paths of the chains `i` (one path for each), which share their
# functions. `value(d, t)` gives the values of step `t` from its distributions.
chain_paths <- function(x, i, value) {
  h <- ncol(x[["steps"]])
  dist <- x[["dist"]][[i[1L]]]
  update <- x[["update"]][[i[1L]]]
  state <- chain_states(x, i)
  y <- matrix(0, length(i), h)
  for (t in seq_len(h)) {
    y[, t] <- value(chain_step(dist, state, length(i), t), t)
    if (t < h) state <- chain_call("update", update, state, rep_len(y[, t], max(length(i), 2L)), t)
  }
  y
}

# The mean and covariance of the chains `i` as lists, which are `NULL` for the
# chains that aren't multivariate normal. The effect of each innovation is the
# change from the path without innovations, and other paths check that these are
# linear.
chain_as_mvnorm <- function(x, i) {
  h <- ncol(x[["steps"]])
  z <- rbind(
    0, diag(h), 4, -4, rep_len(c(4, -4), h),
    3 * sin(seq_len(h)^2), 0.1 * cos(3 * seq_len(h)^2)
  )
  m <- nrow(z)
  sd <- matrix(0, length(i) * m, h)
  y <- chain_paths(x, rep(i, each = m), function(d, t) {
    if (!all(family(d) == "normal")) abort("Not a normal chain.", class = "chain_error")
    par <- parameters(d)
    sd[, t] <<- par$sigma
    par$mu + par$sigma * rep(z[, t], length(i))
  })

  out <- lapply(seq_along(i), function(k) {
    at <- (k - 1L) * m + seq_len(m)
    path <- y[at, , drop = FALSE]
    effects <- sweep(path[1L + seq_len(h), , drop = FALSE], 2L, path[1L, ])
    same <- function(a, b) {
      all(is.finite(a)) && all(abs(a - b) <= 1e-8 * max(abs(a), abs(b)))
    }
    s <- sd[at, , drop = FALSE]
    linear <- same(s, s[rep(1L, m), , drop = FALSE]) &&
      same(path, sweep(z %*% effects, 2L, path[1L, ], `+`))
    if (linear) list(mu = path[1L, ], sigma = crossprod(effects))
  })
  list(mu = lapply(out, `[[`, "mu"), sigma = lapply(out, `[[`, "sigma"))
}

#' @export
format.dist_chain <- function(x, ...) {
  sprintf("chain[%i]", n_variates(x))
}

#' @export
n_variates.dist_chain <- function(x, ...) {
  rep_len(ncol(x[["steps"]]), nrow(x[["steps"]]))
}

#' @export
log_density.dist_chain <- function(x, at, ...) {
  at <- do.call(rbind, mv_arg_rows(at, nrow(x[["steps"]])))
  out <- numeric(nrow(at))
  for (i in chain_groups(x)) {
    chain_paths(x, i, function(d, t) {
      out[i] <<- out[i] + dist_paired(log_density, rep_len(d, length(i)), at = at[i, t], .ptype = double())
      at[i, t]
    })
  }
  out
}

#' @export
density.dist_chain <- function(x, at, ...) {
  exp(log_density(x, at, ...))
}

#' @export
generate.dist_chain <- function(x, times, ...) {
  times <- vctrs::vec_recycle(times, nrow(x[["steps"]]))
  out <- lapply(times, function(n) matrix(0, n, ncol(x[["steps"]])))
  for (i in chain_groups(x)) {
    path <- rep(i, times[i])
    if (!length(path)) next
    y <- chain_paths(x, path, function(d, t) {
      if (length(d) == 1L) generate(d, length(path))[[1L]] else unlist(generate(d, 1L))
    })
    out[i] <- lapply(i, function(k) y[path == k, , drop = FALSE])
  }
  out
}

# Samples of simulated paths, as a family record
chain_as_sample <- function(x, times) {
  dist_sample(generate(x, times))@x[[1L]]
}

#' @export
cdf.dist_chain <- function(x, q, ..., times = 5000, tail = "lower") {
  cdf(chain_as_sample(x, times), q, tail = tail)
}

#' @export
quantile.dist_chain <- function(x, p, kind = c("marginal", "equicoordinate"), ..., times = 5000, tail = "lower") {
  quantile(chain_as_sample(x, times), p, kind = match.arg(kind), tail = tail)
}

#' @export
median.dist_chain <- function(x, ..., times = 5000) {
  median(chain_as_sample(x, times))
}

#' @export
mean.dist_chain <- function(x, ..., times = 5000) {
  mean(chain_as_sample(x, times))
}

#' @export
covariance.dist_chain <- function(x, ..., times = 5000) {
  covariance(chain_as_sample(x, times))
}

#' @export
variance.dist_chain <- function(x, ...) {
  do.call(rbind, lapply(covariance(x, ...), diag))
}

#' @export
support.dist_chain <- function(x, ...) {
  h <- ncol(x[["steps"]])
  first <- lapply(seq_len(nrow(x[["steps"]])), function(i) {
    vctrs::vec_data(support(chain_first(x, i)))
  })
  lim <- lapply(first, function(s) {
    lim <- range(s$lim[[1L]])
    ifelse(lim == 0, 0, c(-Inf, Inf))
  })
  new_support_region(
    lapply(first, function(s) matrix(s$x[[1L]][0L], 0L, h)),
    lapply(lim, function(l) matrix(l, 2L, h)),
    .mapply(function(s, l) s$closed[[1L]] & is.finite(l), list(first, lim), NULL)
  )
}

# The first step has the distribution given by the initial state, and later
# steps are samples from the same paths
#' @export
record_marginals.dist_chain <- function(x, j, ..., times = 5000) {
  out <- record_marginals(chain_as_sample(x, times), j)
  out[j == 1L] <- chain_first(x, 1L)
  out
}

#' @export
joint_marginal.dist_chain <- function(x, j, ..., times = 5000) {
  joint_marginal(chain_as_sample(x, times), j)
}
