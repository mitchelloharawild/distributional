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
#' (see [class_variates]). If the steps are multivariate, the variates of the chain
#' are an array with dimensions for the steps and their variables.
#'
#' @param dist A function of the state and the number of the step, such as
#'   `function(state, i)`, which gives the distribution of the step.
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
#' @param marginal An optional function of the initial state and the number of
#'   the step, such as `function(init, i)`, which gives the distribution of step
#'   `i` when the steps before it are unknown.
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
#'   **Multivariate steps**: The value of a step with several variables is a matrix
#'   with a row for each path and a column for each variable. The dimensions of the
#'   variates are named `step` and `variable`, for unfurling with the `margin`
#'   argument of [subvec::unfurl_longer()]. These dimensions are only available if
#'   all of the chains have the same steps and variables.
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
#'   **Marginal distributions**: The distribution of each step on its own is
#'   usually wider than the distribution given by `dist`, as the earlier steps are
#'   unknown. These distributions are given by `marginal`, and are used for the
#'   statistics of each step (such as the mean, variance and quantiles). Unfurled
#'   steps are shown as these distributions, with an arrow as they depend on each
#'   other. [marginals()] replaces a chain with these distributions, which
#'   removes the dependence between the steps. It is an error without `marginal`.
#'
#'   `marginal` isn't checked against `dist` and `update`. It doesn't describe the
#'   dependence between steps, so `generate()`, the density and the covariance
#'   always use `dist` and `update`.
#'
#'   **Simulated statistics**: The covariance, and the statistics of each step
#'   without `marginal`, are estimated from simulated paths, so they change
#'   slightly each time they are computed. The number of paths is given by the
#'   `times` argument of the statistic (5000 by default). Use [dist_sample()] to
#'   simulate the paths once, for statistics that all use the same paths, and for
#'   arithmetic and totals of the steps.
#'
#'   **Support**: The support of the `marginal` distribution of each step. Without
#'   `marginal`, it is the union of the supports of the distributions given by
#'   `dist` for simulated states (1000 by default, given by `times`). If a finite
#'   limit differs between these states then the support is unknown, which gives a
#'   missing value with a warning. Supports which only change for rare states can
#'   be missed.
#'
#' @seealso [dist_sample()], [dist_multivariate_normal()],
#'   `vignette("chains", package = "distributional")` for ARIMA and ETS models.
#'
#' @examples
#' # A random walk from 10, where the variance of each step on its own increases
#' dist <- dist_chain(
#'   dist = function(y, i) dist_normal(y, 1), init = 10, steps = 4,
#'   marginal = function(init, i) dist_normal(init, sqrt(i))
#' )
#' dist
#'
#' # The distribution of each step, which are dependent
#' steps <- subvec::unfurl_longer(dist)
#' steps
#' hilo(steps, 80)
#' generate(steps, 3)
#'
#' # The change in the last step, from a sample of paths
#' paths <- subvec::unfurl_longer(dist_sample(dist, 1000))
#' variance(paths[4] - paths[3])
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
#' # A vector autoregression, with two variables in each step
#' phi <- matrix(c(0.7, 0.2, -0.1, 0.5), 2)
#' dist <- dist_chain(
#'   function(y, i) dist_multivariate_normal(y %*% t(phi), list(diag(2))),
#'   init = list(c(10, 5)), steps = 4
#' )
#' dist
#' subvec::unfurl_longer(dist, margin = "step")
#'
#' # Counts which depend on the previous count
#' dist <- dist_chain(function(y, i) dist_poisson(2 + 0.5 * y), init = 3, steps = 4)
#' dist
#' mean(dist)
#' density(dist, cbind(3, 4, 2, 3))
#'
#' # A chain of two states, with known marginal distributions
#' dist <- dist_chain(
#'   dist = function(y, i) dist_bernoulli(0.2 + 0.7 * y), init = 1, steps = 4,
#'   marginal = function(init, i) dist_bernoulli(2/3 + 0.7^i * (init - 2/3))
#' )
#' subvec::unfurl_longer(dist)
#'
#' # Simulate paths of the counts once
#' dist <- dist_chain(function(y, i) dist_poisson(2 + 0.5 * y), init = 3, steps = 4)
#' paths <- subvec::unfurl_longer(dist_sample(dist, 1000))
#' max(paths)
#'
#' @name dist_chain
#' @export
dist_chain <- function(dist, init, update = function(state, y, i) y, steps, marginal = NULL) {
  check_required(dist)
  check_required(init)
  check_required(steps)
  steps <- vec_cast(steps, integer())
  if (anyNA(steps) || any(steps < 1L)) abort("`steps` must be a positive number.")
  init <- chain_init(init)
  if (missing(update) && any(vapply(init, is.list, logical(1L)))) {
    abort("`update` is required for states with several parts.")
  }
  args <- vec_recycle_common(
    dist = chain_functions(dist, "dist", 2L), init = init,
    update = chain_functions(update, "update", 3L), steps = steps,
    marginal = if (is.null(marginal)) list(NULL) else chain_functions(marginal, "marginal", 2L)
  )

  out <- rep(dist_missing(1L), length(args$steps))
  missing <- vapply(args$init, function(s) is.null(s) || anyNA(unlist(s)), logical(1L))
  for (at in split(which(!missing), args$steps[!missing])) {
    x <- lapply(args, vctrs::vec_slice, at)
    part <- new_chain(x[c("dist", "init", "update", "steps", "marginal")])
    out[at] <- part
    if (length(at) == sum(!missing)) variates(out) <- variates(part)
  }
  out
}

# Chains with the same number of steps. `steps` becomes an n x steps x variables
# array, which has the shape of the chain.
new_chain <- function(x) {
  h <- x$steps[1L]
  groups <- chain_groups(x)
  first <- lapply(groups, function(at) chain_first(x, at))
  k <- vapply(first, step_variates, integer(1L))
  vars <- unique(lapply(first, variates))
  out <- rep(dist_missing(1L), length(x$steps))

  for (g in seq_along(groups)) {
    at <- groups[[g]]
    if (h == 1L) {
      variates(first[[g]]) <- NULL
      out[at] <- first[[g]]
      next
    }
    rec <- lapply(x, vctrs::vec_slice, at)
    rec$steps <- array(rep(seq_len(h * k[g]), each = length(at)), c(length(at), h, k[g]))
    known <- !is.null(rec$marginal[[1L]])
    if (known) chain_marginals(rec, mean, 1L)
    out[at] <- new_dist(!!!rec, class = c(if (known) "dist_chain_marginal", "dist_chain"))
  }

  # The steps are the first dimension of the variates
  if (all(k > 1L) && length(unique(k)) == 1L && length(vars) == 1L) {
    vars <- vars[[1L]]
    if (!is.list(vars)) vars <- list(variable = vars %||% seq_len(k[1L]))
    variates(out) <- c(list(step = seq_len(h)), vars)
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
      if (arg == "marginal") "the initial state and the step number, such as `function(init, i)`" else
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
    paste(c(rlang::obj_address(x[["dist"]][[i]]), rlang::obj_address(x[["update"]][[i]]), rlang::obj_address(x[["marginal"]][[i]]), shape), collapse = " ")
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

# The number of variates in each step
step_variates <- function(d) {
  k <- unique(stats::na.omit(n_variates(d)))
  if (length(k) > 1L) abort("The steps of a chain must have the same number of variates.", call = NULL)
  if (length(k)) as.integer(k) else 1L
}

# The distribution of step `i` for each of `n` paths, from `dist` or `marginal`
chain_step <- function(f, state, n, i, arg = "dist") {
  d <- chain_call(arg, f, state, i)
  if (!is_distribution(d)) {
    abort(sprintf("The `%s` function of a chain must give a distribution, not <%s>.", arg, class(d)[1L]), call = NULL)
  }
  if (!length(d) %in% c(1L, max(n, 2L))) {
    abort(sprintf(
      "The `%s` function of a chain must give a distribution for each of the %i paths, not %i.", arg, max(n, 2L), length(d)
    ), call = NULL)
  }
  if (n == 1L) d[1L] else d
}

# The distribution of the first step for each of the chains `i`, which share
# their functions
chain_first <- function(x, i) {
  chain_step(x[["dist"]][[i[1L]]], chain_states(x, i), length(i), 1L)
}

# Step through paths of the chains `i` (one path for each), which share their
# functions. `value(d, t)` gives the values of step `t` from its distributions, as
# a matrix with a column for each variate. The result has a column for each
# variate of the chain: every step of the first variable, then of the next.
chain_paths <- function(x, i, value) {
  n <- length(i)
  h <- dim(x[["steps"]])[2L]
  k <- dim(x[["steps"]])[3L]
  dist <- x[["dist"]][[i[1L]]]
  update <- x[["update"]][[i[1L]]]
  state <- chain_states(x, i)
  y <- array(0, c(n, h, k))
  for (t in seq_len(h)) {
    d <- chain_step(dist, state, n, t)
    if (step_variates(d) != k && !all(is.na(d))) {
      abort("The steps of a chain must have the same number of variates.", call = NULL)
    }
    vars <- variates(d)
    variates(d) <- NULL
    y[, t, ] <- value(d, t)
    if (t == h) break
    # A single path is repeated, as in the states
    at <- if (n == 1L) c(1L, 1L) else seq_len(n)
    y_t <- if (k == 1L) y[at, t, 1L] else {
      matrix(y[at, t, ], ncol = k, dimnames = if (is.character(vars)) list(NULL, vars))
    }
    state <- chain_call("update", update, state, y_t, t)
  }
  matrix(y, n)
}

# A statistic of the `marginal` distributions of `steps`, as a matrix with a row
# for each chain and a column for each variate
chain_marginals <- function(x, stat, steps = seq_len(dim(x[["steps"]])[2L])) {
  k <- dim(x[["steps"]])[3L]
  out <- array(0, c(nrow(x[["steps"]]), length(steps), k))
  for (g in chain_groups(x)) {
    state <- chain_states(x, g)
    for (t in seq_along(steps)) {
      d <- chain_step(x[["marginal"]][[g[1L]]], state, length(g), steps[t], "marginal")
      if (step_variates(d) != k) {
        abort("The `marginal` function of a chain must have the same number of variates as `dist`.", call = NULL)
      }
      variates(d) <- NULL
      out[g, t, ] <- as.matrix(stat(d))[rep_len(seq_along(d), length(g)), ]
    }
  }
  matrix(out, nrow(out))
}

#' @export
format.dist_chain <- function(x, ...) {
  sprintf("chain[%i]", n_variates(x))
}

#' @export
family.dist_chain <- function(object, ...) {
  rep_len("chain", nrow(object[["steps"]]))
}

#' @export
n_variates.dist_chain <- function(x, ...) {
  rep_len(as.integer(prod(dim(x[["steps"]])[-1L])), nrow(x[["steps"]]))
}

#' @export
log_density.dist_chain <- function(x, at, ...) {
  at <- do.call(rbind, mv_arg_rows(at, nrow(x[["steps"]])))
  h <- dim(x[["steps"]])[2L]
  k <- dim(x[["steps"]])[3L]
  out <- numeric(nrow(at))
  for (i in chain_groups(x)) {
    chain_paths(x, i, function(d, t) {
      y <- at[i, t + (seq_len(k) - 1L) * h, drop = k == 1L]
      out[i] <<- out[i] + dist_paired(log_density, rep_len(d, length(i)), at = y, .ptype = double())
      y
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
  out <- lapply(times, function(n) matrix(0, n, prod(dim(x[["steps"]])[-1L])))
  for (i in chain_groups(x)) {
    path <- rep(i, times[i])
    if (!length(path)) next
    y <- chain_paths(x, path, function(d, t) chain_draw(d, length(path)))
    out[i] <- lapply(i, function(k) y[path == k, , drop = FALSE])
  }
  out
}

# Draw a value for each of `n` paths, from one distribution or one for each path
chain_draw <- function(d, n) {
  if (length(d) == 1L) return(generate(d, n)[[1L]])
  y <- generate(d, 1L)
  if (is.matrix(y[[1L]])) do.call(rbind, y) else unlist(y)
}

# A sample of simulated paths as a family record, for statistics
chain_sample <- function(x, times) {
  dist_sample(generate(x, times))@x[[1L]]
}

# The parameters are those of the chain, rather than of its steps
#' @export
parameters.dist_chain <- function(x, ...) {
  out <- NextMethod()[c("dist", "init", "update", "steps", "marginal")]
  out$steps <- rep_len(dim(x[["steps"]])[2L], nrow(out))
  out
}

#' @export
cdf.dist_chain <- function(x, q, ..., times = 5000, tail = "lower") {
  cdf(chain_sample(x, times), q, tail = tail)
}

#' @export
quantile.dist_chain <- function(x, p, kind = c("marginal", "equicoordinate"), ..., times = 5000, tail = "lower") {
  quantile(chain_sample(x, times), p, kind = match.arg(kind), tail = tail)
}

#' @export
median.dist_chain <- function(x, ..., times = 5000) {
  median(chain_sample(x, times))
}

#' @export
mean.dist_chain <- function(x, ..., times = 5000) {
  mean(chain_sample(x, times))
}

#' @export
covariance.dist_chain <- function(x, ..., times = 5000) {
  covariance(chain_sample(x, times))
}

#' @export
variance.dist_chain <- function(x, ...) {
  do.call(rbind, lapply(covariance(x, ...), diag))
}

#' @export
support.dist_chain <- function(x, ...) {
  vec_c(!!!lapply(seq_len(nrow(x[["steps"]])), function(i) {
    rec <- vctrs::vec_slice(x, i)
    support_join(variate_supports(rec, seq_len(n_variates(rec)), ...))
  }))
}

#' @export
variate_supports.dist_chain_marginal <- function(x, j, ...) {
  support(record_marginals(x, j))
}

# The support of a step is the union of the supports given by `dist` for the
# states before it. From simulated states, a limit is known if it is infinite for
# any path, or the same for every path.
#' @export
variate_supports.dist_chain <- function(x, j, ..., times = 1000) {
  h <- dim(x[["steps"]])[2L]
  k <- dim(x[["steps"]])[3L]
  out <- vec_init(new_support_region(), h * k)
  chain_paths(x, rep(1L, times), function(d, t) {
    s <- support(d[!is.na(d)])
    if (length(s)) for (v in seq_len(k)) {
      lim <- vapply(field(s, "lim"), function(l) as.double(matrix(l, 2L, k)[, v]), numeric(2L))
      closed <- vapply(field(s, "closed"), identity, logical(2L))
      limit <- function(side, end) {
        if (any(lim[side, ] == end)) end else if (all(lim[side, ] == lim[side, 1L])) lim[side, 1L] else NA
      }
      lim <- c(limit(1L, -Inf), limit(2L, Inf))
      if (anyNA(lim)) next
      proto <- lapply(field(s, "x"), function(p) as.vector(p)[0L])
      whole <- vapply(proto, function(p) is.integer(p) || is.logical(p), logical(1L))
      out[t + (v - 1L) * h] <<- new_support_region(
        proto[if (all(whole)) 1L else which(!whole)[1L]], list(lim),
        list(is.finite(lim) & apply(closed, 1L, any))
      )
    }
    if (t < h) chain_draw(d, times) else 0
  })
  if (anyNA(out[j])) {
    warn(c(
      sprintf("The support of some steps of `%s` is unknown, as it depends on the steps before them.", format(x)),
      i = "Give their distributions with the `marginal` argument of `dist_chain()`."
    ), call = NULL)
  }
  out[j]
}

# Marginal distributions are only simulated for statistics (with `simulate`)
#' @export
record_marginals.dist_chain <- function(x, j, ..., simulate = FALSE, times = 5000) {
  if (!simulate) {
    abort(c(
      sprintf("The marginal distributions of `%s` are unknown.", format(x)),
      i = "Give them with the `marginal` argument of `dist_chain()`, or use `dist_sample(x, times)` for a sample of paths."
    ), call = NULL)
  }
  record_marginals(chain_sample(x, times), j)
}

#' @export
joint_marginal.dist_chain <- function(x, j, ..., simulate = FALSE, times = 5000) {
  if (!simulate) {
    abort(c(
      sprintf("The joint distribution of some of the variates of `%s` is unknown.", format(x)),
      i = "Use `dist_sample(x, times)` for a sample of paths."
    ), call = NULL)
  }
  joint_marginal(chain_sample(x, times), j)
}

# Statistics of single steps use the distributions given by `marginal`
#' @export
record_marginals.dist_chain_marginal <- function(x, j, ...) {
  h <- dim(x[["steps"]])[2L]
  state <- chain_states(x, 1L)
  step <- (j - 1L) %% h + 1L
  out <- dist_missing(length(j))
  for (t in unique(step)) {
    at <- which(step == t)
    d <- chain_step(x[["marginal"]][[1L]], state, 1L, t, "marginal")
    out[at] <- if (step_variates(d) == 1L) d else record_marginals(dist_elem(d, 1L), (j[at] - 1L) %/% h + 1L)
  }
  out
}

#' @export
joint_marginal.dist_chain_marginal <- function(x, j, ...) {
  h <- dim(x[["steps"]])[2L]
  step <- (j - 1L) %% h + 1L
  if (length(unique(step)) > 1L || length(j) != dim(x[["steps"]])[3L]) return(NextMethod())
  d <- chain_step(x[["marginal"]][[1L]], chain_states(x, 1L), 1L, step[1L], "marginal")
  variates(d) <- NULL
  d
}

#' @export
mean.dist_chain_marginal <- function(x, ...) {
  chain_marginals(x, mean)
}

#' @export
variance.dist_chain_marginal <- function(x, ...) {
  chain_marginals(x, variance)
}

#' @export
median.dist_chain_marginal <- function(x, ...) {
  chain_marginals(x, median)
}

#' @export
quantile.dist_chain_marginal <- function(x, p, kind = c("marginal", "equicoordinate"), ..., tail = "lower") {
  kind <- match.arg(kind)
  if (kind == "equicoordinate") return(NextMethod())
  p <- vctrs::vec_recycle(p, nrow(x[["steps"]]))
  out <- matrix(NA_real_, length(p), n_variates(x)[1L])
  for (at in split(seq_along(p), match(p, unique(p)))) {
    out[at, ] <- chain_marginals(vctrs::vec_slice(x, at), function(d) quantile(d, p[at[1L]], tail = tail))
  }
  out
}
