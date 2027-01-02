#' Modify a distribution with a transformation
#'
#' @description
#' `r lifecycle::badge('maturing')`
#'
#' A transformed distribution applies a transformation to an existing
#' distribution. This is useful for creating derived distributions such as 
#' log-normal (exponential transformation of normal), or other custom 
#' transformations of base distributions.
#'
#' The [`density()`] method is approximate as it is based on numerical
#' derivatives. The [`mean()`] and [`variance()`] methods are computed by
#' numerical integration over the base distribution.
#'
#' @param dist A univariate distribution vector.
#' @param transform A function used to transform the distribution. This doesn't
#' need to be monotonic (see Details).
#' @param inverse The inverse of the `transform` function, or `NULL` if it isn't
#' known. This is optional, but makes `cdf()` and `density()` of monotonic
#' transformations faster. It is only required for multivariate distributions,
#' and for monotonic transformations of distributions with point masses that
#' can't be found (such as some [dist_convolved()]).
#'
#' @details
#'
#' `r pkgdown_doc_link("dist_transformed")`
#'
#'   Let \eqn{Y = g(X)} where \eqn{X} is the base distribution with
#'   transformation function `transform` = \eqn{g} and `inverse` = \eqn{g^{-1}}.
#'
#'   The direction of the transformation (increasing or decreasing) is detected
#'   by evaluating \eqn{g} at quantiles of \eqn{X} with probabilities from
#'   \eqn{3 \times 10^{-5}}{3e-5} to \eqn{1 - 3 \times 10^{-5}}{1 - 3e-5} (4
#'   standard deviations of a normal distribution), rather than at the (frequently
#'   infinite) support limits. A transformation that is monotonic there but not
#'   further into the tails (such as \eqn{g(x) = x^2} for a \eqn{N(5, 1)}
#'   distribution) is treated as monotonic. The error in its probabilities is at
#'   most the probability of the tail in which it changes direction, which is up to
#'   2e-4 for \eqn{x^2} of a normal distribution.
#'
#'   **Non-monotonic transformations**: When \eqn{g} isn't monotonic, such as for
#'   `dist_normal()^2` or `abs(dist_normal())`, or there is no `inverse`,
#'   \eqn{X} is split into pieces on which it is monotonic. These are found
#'   numerically from \eqn{g} alone, with one search over the range of all
#'   distributions that share the transformation. The c.d.f. is then
#'   \deqn{
#'     F_Y(y) = P(g(X) \le y) = \sum_i P(a_i < X \le b_i)
#'   }{
#'     F_Y(y) = P(g(X) <= y) = sum_i P(a_i < X <= b_i)
#'   }
#'   over the intervals \eqn{(a_i, b_i]} where \eqn{g(x) \le y}{g(x) <= y}, and the
#'   density is
#'   \deqn{
#'     f_Y(y) = \sum_{x: g(x) = y} \frac{f_X(x)}{|g'(x)|}
#'   }{
#'     f_Y(y) = sum over x with g(x) = y of f_X(x) / |g'(x)|
#'   }
#'   The density is `Inf` where \eqn{g'(x) = 0}, and at a flat section of \eqn{g}
#'   (where \eqn{Y} has a point mass). Quantiles are found by inverting the c.d.f.
#'
#'   The result is `NA` with a warning if there are too many pieces to find, such
#'   as for `sin(5000 * dist_normal())`, or if the point masses of \eqn{X} can't be
#'   found. The point masses of most distributions are found from their c.d.f. if
#'   they have a probability of more than about 1e-4. The density is `NA` if
#'   \eqn{X} has both point masses and a continuous part. As \eqn{g} can only be evaluated at a finite
#'   number of points, very narrow features (less than about 0.03 standard
#'   deviations wide) may not be found. The probabilities then have an error of up
#'   to the probability of the feature, without a warning.
#'
#'   A non-monotonic transformation of a distribution on the integers (such as
#'   `(dist_poisson(3) - 3)^2`) is computed exactly by summing over the support of
#'   \eqn{X}:
#'   \deqn{
#'     P(Y \in A) = \sum_{x} P(X = x) 1\{g(x) \in A\}.
#'   }{
#'     P(Y in A) = sum over x of P(X = x) 1{g(x) in A}.
#'   }
#'   A finite support is enumerated exactly. An infinite support is enumerated
#'   between the lower and upper tail quantiles at \eqn{10^{-12}}, dropping a
#'   mass of less than \eqn{2 \times 10^{-12}}{2e-12}. When this is more than
#'   a million points (such as for `abs(dist_poisson(1e13) - 1e13)`), the
#'   result is `NA` with a warning. Quantiles are also `NA` with a warning for
#'   probabilities within \eqn{10^{-10}}{1e-10} of 0 or 1 if they are amongst the
#'   points that were dropped.
#'
#'   **Support**: \eqn{g(S_X)} where \eqn{S_X} is the support of \eqn{X}. The
#'   limits are unknown (`NA`) if they can't be found, such as when \eqn{g}
#'   oscillates towards an infinite limit of \eqn{X}. The support of a
#'   transformed discrete distribution is on the integers only when \eqn{g}
#'   maps the integers of its support to integers (such as
#'   `-dist_poisson(3)`), and is otherwise reported as an interval of the
#'   real numbers (such as `0.1 * dist_poisson(3)`).
#'
#'   **Mean**: Computed numerically from the base distribution \eqn{X}, without
#'   requiring the inverse of \eqn{g} (so \eqn{g} may be non-monotonic):
#'
#'   \deqn{
#'     E(Y) = E[g(X)] = \int_0^1 g(Q_X(p)) \, dp
#'   }{
#'     E(Y) = E[g(X)] = int_0^1 g(Q_X(p)) dp
#'   }
#'
#'   where \eqn{Q_X} is the quantile function of \eqn{X}. For smooth
#'   transformations this is computed for all of the distributions together with
#'   a fixed quadrature rule, using the substitution \eqn{p = \Phi(z)}{p = Phi(z)}.
#'   If a second rule doesn't agree (to a relative tolerance of 1e-10), these
#'   are integrated adaptively, which is slower. This is usually because
#'   \eqn{g(Q_X(p))} has a kink, jump or singularity, or is heavy tailed. Any
#'   that still aren't accurate are integrated one at a time with
#'   [`stats::integrate()`], which is much slower. In adaptive integration the far
#'   tails of \eqn{X}, which can't be resolved by probabilities near 1, are
#'   instead integrated as
#'   \eqn{\int g(x) f_X(x) \, dx}{int g(x) f_X(x) dx} using the density of
#'   \eqn{X}. A narrow peak of \eqn{g} between the points used can be missed
#'   without a warning, such as an indicator of a very short interval. The
#'   probability of an interval is better found with `cdf()`. When \eqn{X} is discrete on the integers, the expectation is
#'   instead summed over its support,
#'   \eqn{\sum_x g(x) P(X = x)}{sum_x g(x) P(X = x)}. When \eqn{X} is a sample
#'   ([dist_sample()]), its draws are transformed.
#'
#'   Following the closed-form moments of distributions such as
#'   [dist_cauchy()] and [dist_student_t()], the mean is `Inf` (or `-Inf`)
#'   when the expectation diverges in one direction, and `NA` when it is
#'   undefined (it diverges in both directions). Divergence is identified from
#'   the growth of the integral over successive blocks of the tails, and from
#'   whether \eqn{|g(x)| f_X(x)} is growing where \eqn{g(x)} overflows. For
#'   example, the mean of `exp(dist_student_t(df, mu, sigma))` is `Inf`, however
#'   small `sigma` is. This can't be noticed if the growth only starts beyond the
#'   overflow, so the mean is finite when `df` is in the thousands. The
#'   `median()` is a more useful point forecast in these cases. If the
#'   expectation can't be computed accurately, including when it can't be
#'   determined whether it diverges, `NA` is returned with a warning.
#'
#'   **Undefined transformations**: \eqn{g} may be undefined for some values of
#'   \eqn{X}, such as the square root or logarithm of a normal distribution. If
#'   this is in the tails of \eqn{X} with a probability of at most 1e-4, the mean
#'   and variance are of \eqn{g(X)} given that it is defined. This is the same as
#'   using [dist_truncated()] to limit \eqn{X} to these values, and there is a
#'   warning if the probability is more than 1e-8. They are `NA` with a warning if
#'   the probability is larger, or if the result isn't finite. For example, the
#'   inverse of a Box-Cox transformation with \eqn{\lambda < 0}{lambda < 0} is
#'   undefined beyond \eqn{-1/\lambda}{-1/lambda}, and has an infinite
#'   expectation near this limit if \eqn{\lambda \ge -1}{lambda >= -1}. The mean of
#'   a back-transformed normal distribution is then `NA`, unless the probability
#'   of reaching the limit is less than 1e-12.
#'
#'   The same applies to `cdf()`, `density()` and `quantile()`, so
#'   `cdf(log(dist_normal(2, 1)), 0)` is `NA`. Undefined values are only noticed at
#'   the quantiles used to detect the direction of \eqn{g}, so those with a
#'   probability of less than 3e-5 can be ignored without a warning.
#'
#'   **Variance**: Computed in the same way as the mean, as
#'   \eqn{\mathrm{Var}(Y) = E[(g(X) - E(Y))^2]}{Var(Y) = E[(g(X) - E(Y))^2]}.
#'
#'   **Probability density function (p.d.f)**: Using the change of variables 
#'   formula, for monotonic \eqn{g}:
#'
#'   \deqn{
#'     f_Y(y) = f_X(g^{-1}(y)) \left|\frac{d}{dy}g^{-1}(y)\right|
#'   }{
#'     f_Y(y) = f_X(g^(-1)(y)) |d/dy g^(-1)(y)|
#'   }
#'
#'   where \eqn{f_X} is the p.d.f. of the base distribution and the Jacobian
#'   \eqn{|d/dy \, g^{-1}(y)|} is computed numerically using 
#'   [`numDeriv::jacobian()`].
#'
#'   For a discrete base distribution, the probability mass function is the
#'   mass at the preimage, \eqn{P(Y = y) = P(X = g^{-1}(y))}, without the
#'   Jacobian. It is 0 when \eqn{y} is not the image of a point in the
#'   support (such as odd numbers for `2 * dist_poisson(3)`).
#'
#'   **Cumulative distribution function (c.d.f)**:
#'
#'   For monotonically increasing \eqn{g}:
#'   \deqn{
#'     F_Y(y) = F_X(g^{-1}(y))
#'   }{
#'     F_Y(y) = F_X(g^(-1)(y))
#'   }
#'
#'   For monotonically decreasing \eqn{g}:
#'   \deqn{
#'     F_Y(y) = 1 - F_X(g^{-1}(y)) + P(X = g^{-1}(y))
#'   }{
#'     F_Y(y) = 1 - F_X(g^(-1)(y)) + P(X = g^(-1)(y))
#'   }
#'
#'   where \eqn{F_X} is the c.d.f. of the base distribution. The probability
#'   mass \eqn{P(X = g^{-1}(y))} is 0 for continuous distributions.
#'
#'   **Quantile function**: The inverse of the c.d.f.
#'
#'   For monotonically increasing \eqn{g}:
#'   \deqn{
#'     Q_Y(p) = g(Q_X(p))
#'   }{
#'     Q_Y(p) = g(Q_X(p))
#'   }
#'
#'   For monotonically decreasing \eqn{g}:
#'   \deqn{
#'     Q_Y(p) = g(Q_X(1-p))
#'   }{
#'     Q_Y(p) = g(Q_X(1-p))
#'   }
#'
#'   where \eqn{Q_X} is the quantile function of the base distribution.
#'
#' @seealso [numDeriv::jacobian()], [stats::integrate()]
#'
#' @examples
#' # Create a log normal distribution
#' dist <- dist_transformed(dist_normal(0, 0.5), exp, log)
#' density(dist, 1) # dlnorm(1, 0, 0.5)
#' cdf(dist, 4) # plnorm(4, 0, 0.5)
#' quantile(dist, 0.1) # qlnorm(0.1, 0, 0.5)
#' generate(dist, 10) # rlnorm(10, 0, 0.5)
#'
#' # Transformations don't need to be monotonic
#' dist <- dist_normal(1, 1)^2
#' cdf(dist, 4) # pchisq(4, 1, ncp = 1)
#' quantile(dist, 0.1) # qchisq(0.1, 1, ncp = 1)
#' support(dist)
#'
#' # Limit the values to at least 0, which has a point mass at 0
#' dist <- dist_transformed(dist_normal(1, 1), function(x) pmax(x, 0))
#' cdf(dist, 0) # pnorm(0, 1)
#' mean(dist)
#'
#' # The value of a random variable can be used several times in the function.
#' # In `exp(x) / (1 + exp(x))`, each `x` would be a different random variable.
#' dist <- dist_transformed(dist_normal(1, 1), function(x) exp(x) / (1 + exp(x)))
#' mean(dist)
#'
#' @export
dist_transformed <- function(dist, transform, inverse = NULL){
  vec_is(dist, new_dist())
  if(is.function(transform)) transform <- list(transform)
  if(is.function(inverse) || is.null(inverse)) inverse <- list(inverse)
  if (!is.list(transform) || !all(vapply(transform, is.function, logical(1L)))) {
    abort("`transform` must be a function, or a list of functions.")
  }
  if (!is.list(inverse) || !all(vapply(inverse, function(f) is.function(f) || is.null(f), logical(1L)))) {
    abort("`inverse` must be a function, a list of functions, or `NULL` if it isn't known.")
  }
  new_dist(dist = dist,
           transform = transform, inverse = inverse,
           dimnames = variates(dist), class = "dist_transformed")
}

#' @export
format.dist_transformed <- function(x, ...){
  sprintf(
    "t(%s)",
    format(x[["dist"]])
  )
}

# The transformations are functions, so distributions can only be handled
# together when they share the same `transform` and `inverse`, or when these only
# differ in their constants (see `paired_fn()`). This splits the positions of `x`
# into such groups (usually a single group, as in `exp(dist_normal(1:3))`), calls
# `.f(dist, transform, inverse, idx)` once for each group with its inner
# distributions, `idx` being their positions in `x`, and returns the results (each
# of size `length(idx)`) in the order of `x`. If not `paired`, `.f` is only given
# ordinary functions that are the same for all of its distributions.
transformed_by_group <- function(x, .f, paired = TRUE) {
  tf <- x[["transform"]]
  inv <- x[["inverse"]]
  dist <- x[["dist"]]
  n <- vec_size(x)
  if ("transformed" %in% stats::family(dist)) {
    collapsed <- collapse_transformed(dist, tf, inv)
    dist <- collapsed$dist
    tf <- collapsed$transform
    inv <- collapsed$inverse
  }

  # Group positions by identical functions
  group <- vec_group_id(vctrs::new_data_frame(list(
    tf = fn_group_id(tf), inv = fn_group_id(inv)
  )))

  if (attr(group, "n") == 1L) {
    return(.f(dist, tf[[1L]], inv[[1L]], seq_len(n)))
  }

  # Combine the groups of functions which only differ in their constants
  merged <- as.integer(group)
  if (paired && all(slot_dims(dist) == 1L)) {
    first <- match(seq_len(attr(group, "n")), group)
    tf_parts <- fn_templates(tf[first])
    inv_parts <- fn_templates(inv[first])
    merged <- vec_group_id(vctrs::new_data_frame(list(
      tf = tf_parts$key, inv = inv_parts$key
    )))[group]
  }
  idx <- unname(split(seq_len(n), merged))
  res <- lapply(idx, function(i) {
    g <- group[i]
    if (all(g == g[1L])) return(.f(dist[i], tf[[i[1L]]], inv[[i[1L]]], i))
    .f(dist[i], fn_combine(tf_parts$parts[g]), fn_combine(inv_parts$parts[g]), i)
  })
  vec_slice(vec_c(!!!res), order(unlist(idx)))
}

# The inverse is required for `stat` of transformed multivariate distributions
check_inverse <- function(inv, stat) {
  if (!is.null(inv)) return(invisible())
  abort(c(
    sprintf("The `inverse` of the transformation is needed for the %s of transformed multivariate distributions.", stat),
    i = "It can be specified with `dist_transformed(dist, transform, inverse)`."
  ), call = NULL)
}

# Positions `idx` of an argument paired with the distributions (size `n`), or
# the argument itself when it is recycled (size 1)
transformed_arg <- function(a, idx, n) {
  if (vec_size(a) == n) vec_slice(a, idx) else vec_recycle(a, length(idx))
}

# The probabilities at which the direction of a transformation is checked: evenly
# spaced over the region of mass, and in the tails to 4 standard deviations (for
# a normal distribution). A transformation that is only non-monotonic beyond these
# (or between the last two) is treated as monotonic. The error is at most the
# probability of the tail that this ignores, which is up to 2e-4 for `x^2`.
direction_probs <- local({
  tail <- stats::pnorm(-c(4, 3, 2.3))
  c(tail, seq(0, 1, length.out = 23L)[2:22], rev(1 - tail))
})
# These reach further, for quantiles in the far tails and the support
direction_probs_far <- local({
  tail <- 10^(-8:-2)
  sort(unique(c(tail, direction_probs, 1 - tail)))
})

# Whether `f` is a function that returns its only argument
is_identity <- function(f) {
  !is.primitive(f) && length(formals(f)) == 1L && identical(body(f), as.name(names(formals(f))))
}

# The derivative of the vectorised function `f` at each of `x`, with the same
# Richardson extrapolation as `numDeriv::grad()`
derivative <- function(f, x) {
  derivative_error(f, x, abs(1e-4 * x) + 1e-4 * (abs(x) < sqrt(.Machine$double.eps / 7e-7)))$value
}

# The same with steps of size `h`, and an estimate of the relative error (`Inf` if undefined)
derivative_error <- function(f, x, h) {
  d <- lapply(2^(0:3), function(v) (f(x + h / v) - f(x - h / v)) / (2 * h / v))
  for (m in 1:3) {
    last <- d[[length(d)]]
    d <- .mapply(function(a, b) (b * 4^m - a) / (4^m - 1), list(d[-length(d)], d[-1L]), NULL)
  }
  error <- abs(1 - last / d[[1L]])
  list(value = d[[1L]], error = ifelse(is.na(error), Inf, error))
}

# Direction of the transformation `f` for each of the distributions in `dist`:
# 1L = increasing, -1L = decreasing, 0L = non-monotonic or undefined at some of the
# quantiles at `p`. This is checked once for each distinct distribution.
#
# If the inverse `inv` is given, the direction is also 0L where it isn't the inverse
# for these distributions. For example, `sqrt()` is only the inverse of `x^2` for
# positive values, and so not for `dist_normal(-10, 1)^2`.
transformed_dir <- function(f, dist, p = direction_probs, inv = NULL) {
  n <- vec_size(dist)
  # Shortcut for identity function (used widely in ggdist)
  if (is_identity(f)) return(rep(1L, n))
  id <- distinct_id(dist, f, inv)
  first <- !duplicated(id)
  f <- fn_slice(f, first)
  inv <- fn_slice(inv, first)
  q <- quantile(dist[first], p)
  if (!is.list(q)) q <- list(q)
  # The transformation is usually strictly monotonic and finite, which is checked
  # for all of the distributions together
  dir <- rep(NA_integer_, length(q))
  if (all(lengths(q) == length(p)) && !is.matrix(q[[1L]])) {
    v <- suppressWarnings(fn_slice(f, rep(seq_along(q), each = length(p)))(unlist(q, use.names = FALSE)))
    if (length(v) == length(p) * length(q)) {
      v <- matrix(as.double(v), nrow = length(p))
      d <- v[-1L, , drop = FALSE] - v[-length(p), , drop = FALSE]
      finite <- is.finite(colSums(v))
      dir[finite & colSums(d > 0) == nrow(d)] <- 1L
      dir[finite & colSums(d < 0) == nrow(d)] <- -1L
    }
  }
  todo <- which(is.na(dir))
  dir[todo] <- vapply(todo, function(i) monotonic_dir_q(fn_slice(f, i), q[[i]]), integer(1L))
  if (!is.null(inv) && all(lengths(q) == length(p)) && !is.matrix(q[[1L]])) {
    dir[!is_inverse(f, inv, matrix(as.double(unlist(q)), nrow = length(p)), p)] <- 0L
  }
  dir[id]
}

# Whether `inv` gives the values back at the median or near the quartiles, from the
# quantiles `q` (in columns) at `p`. This is only to notice the inverse for another
# part of `f`, so allows for `inv` to be approximate. Values where `inv` is
# undefined are left for the methods, which don't use them.
is_inverse <- function(f, inv, q, p) {
  k <- vapply(c(0.25, 0.5, 0.75), function(at) which.min(abs(p - at)), integer(1L))
  x <- q[k, , drop = FALSE]
  i <- rep(seq_len(ncol(q)), each = 3L)
  y <- tryCatch(suppressWarnings(fn_slice(inv, i)(fn_slice(f, i)(as.vector(x)))), error = function(e) NULL)
  if (length(y) != length(x)) return(rep(TRUE, ncol(q)))
  allowed <- rep((x[3L, ] - x[1L, ]) / 2, each = 3L) + 1e-6 * abs(x)
  colSums(abs(as.double(y) - x) > allowed) %in% c(0:2, NA)
}

# The support of `dist`, found once for each distinct distribution as this can be
# slow (such as for `dist_wrap()`)
distinct_support <- function(dist) {
  id <- vec_group_id(dist)
  vec_slice(support(dist[!duplicated(id)]), id)
}

# The support of the distributions `dist` transformed by `tf`, from the
# support of `dist` (`base_sup`) and the direction `dir` of `tf`
transformed_support <- function(dist, tf, base_sup = distinct_support(dist),
                                dir = transformed_dir(tf, dist, direction_probs_far)) {
  # Once for each distinct distribution
  id <- distinct_id(dist, tf)
  first <- !duplicated(id)
  if (!all(first)) {
    return(vec_slice(transformed_support(dist[first], fn_slice(tf, first), dir = dir[first]), id))
  }
  lim <- field(base_sup, "lim")
  closed <- field(base_sup, "closed")

  # Mapping the support limits through the transform and sorting them only
  # gives the correct image when the transform is monotonic over the *whole*
  # support. If this contradicts its direction, or a limit maps to NA, return
  # unknown (NA) limits rather than a wrong image. The clamping in `cdf()` and
  # `density()` is guarded on `!is.na(lim)` and degrades to no clamping, and
  # `support()` finds these limits from the pieces of the transform.
  for (i in vec_seq_along(dist)) {
    # Missing distributions have no limits
    if (length(lim[[i]]) != 2L) {
      lim[[i]] <- c(NA_real_, NA_real_)
      closed[[i]] <- c(FALSE, FALSE)
    }
    lim_i <- suppressWarnings(fn_slice(tf, i)(lim[[i]]))
    # The limits are also wrong if they contradict the direction where there is
    # mass, such as both being Inf for `dist_normal(10, 1)^2`
    if (all(!is.na(lim_i)) && dir[i] != 0L && lim_ordered(lim[[i]], lim_i, dir[i])) {
      # A decreasing transform swaps the limits, and with them their closedness.
      if (is.unsorted(lim_i)) {
        lim_i <- rev(lim_i)
        closed[[i]] <- rev(closed[[i]])
      }
    } else {
      lim_i <- c(NA_real_, NA_real_)
    }
    lim[[i]] <- lim_i
  }
  proto <- field(base_sup, "x")
  lattice <- support_is_lattice(base_sup)
  if (any(lattice)) {
    pts <- quantile(dist[lattice], direction_probs_far)
    if (!is.list(pts)) pts <- list(pts)
    proto[lattice] <- .mapply(function(proto, pts, lim, i) {
      transformed_lattice_proto(proto, pts, lim, fn_slice(tf, i))
    }, list(proto[lattice], pts, field(base_sup, "lim")[lattice], which(lattice)), NULL)
  }
  new_support_region(proto, lim, closed)
}

# Whether the image `to` of the limits `from` is in the order given by the
# direction `dir` of the transformation
lim_ordered <- function(from, to, dir) {
  from[1L] == from[2L] || (if (dir == 1L) to[1L] < to[2L] else to[1L] > to[2L])
}

# The prototype of the support of a transformed distribution on the integers
# (or logicals), from points `pts` of its base support (its quantiles) and its
# limits `lim`. The image is still on the integers when the transformation
# maps these points (and their neighbours) to integers, up to the rounding
# error tolerated by R's discrete p-functions, as for `2 * dist_poisson(3)` or
# `-dist_poisson(3)`. Otherwise (as for `0.1 * dist_poisson(3)`) the image is
# not on the integers, and is described as a subset of the real numbers.
# Logical support is kept only when the transformation maps 0 and 1 to
# themselves.
transformed_lattice_proto <- function(proto, pts, lim, tf) {
  k <- c(pts, lim)
  k <- unique(k[is.finite(k)])
  k <- unique(c(k, k + 1))
  if (is.logical(proto)) k <- c(0, 1)
  v <- suppressWarnings(tf(k))
  v <- v[!is.na(v)]
  if (!length(v)) return(proto)
  finite <- is.finite(v)
  int <- all(abs(v[finite] - round(v[finite])) < 1e-7 * pmax(1, abs(v[finite])))
  if (!int) return(double())
  if (is.logical(proto) && !identical(sort(as.double(v)), c(0, 1))) return(integer())
  proto
}

#' @export
support.dist_transformed <- function(x, ...) {
  transformed_by_group(x, function(dist, tf, inv, idx) {
    id <- distinct_id(dist, tf, inv)
    first <- !duplicated(id)
    dist <- dist[first]
    tf <- fn_slice(tf, first)
    inv <- fn_slice(inv, first)
    base_sup <- distinct_support(dist)
    sup <- transformed_support(dist, tf, base_sup)
    lim <- field(sup, "lim")
    closed <- field(sup, "closed")

    # Limits of transformations which aren't monotonic over the whole support. Without
    # an inverse, a finite limit may also be included for an infinite limit of the
    # base distribution (such as 0 for `pmax(x, 0)`).
    unknown <- which(.mapply(function(from, to) {
      length(to) == 2L && !anyNA(from) &&
        (all(is.na(to)) || is.null(inv) && any(is.infinite(from)) && any(is.finite(to)))
    }, list(field(base_sup, "lim"), lim), NULL) == TRUE)
    # These are found together for distributions with the same function
    for (i in if (inherits(tf, "paired_fn")) as.list(unknown) else if (length(unknown)) list(unknown)) {
      range <- transformed_range(point_mass_parts(dist[i]), fn_slice(tf, i))
      ok <- !is.na(range$lower) & !is.na(range$upper)
      lim[i[ok]] <- Map(c, range$lower, range$upper)[ok]
      closed[i[ok]] <- range$closed[ok]
    }
    vec_slice(new_support_region(field(sup, "x"), lim, closed), id)
  })
}

# The limits of the support of distributions transformed by `tf`, from their parts
# (see `point_mass_parts()`). These are `NA` if they are unknown.
transformed_range <- function(parts, tf) {
  y <- if (length(parts$x)) rep_len(as.double(suppressWarnings(tf(parts$x))), length(parts$x)) else numeric()
  m <- length(parts$rest)
  lower <- upper <- rep(NA_real_, m)
  closed <- matrix(FALSE, m, 2L)
  undefined <- numeric(m)
  lattice <- is_lattice(parts$rest)
  for (i in which(lattice)) {
    points <- transformed_points(parts$rest[i], tf)
    if (is.null(points)) next
    undefined[i] <- points$undefined
    if (points$undefined == 1) next
    lower[i] <- points$lim[1L]
    upper[i] <- points$lim[2L]
    closed[i, ] <- !points$open
  }
  i <- which(!lattice)
  if (length(i)) {
    pieces <- transformed_pieces(parts$rest[i], tf)
    range <- pieces_range(pieces)
    ok <- pieces$ok & pieces$unresolved <= pieces_tol
    undefined[i] <- ifelse(pieces$ok, pieces$undefined, 0)
    lower[i] <- ifelse(ok, range$lower, NA)
    upper[i] <- ifelse(ok, range$upper, NA)
    closed[i, ] <- do.call(rbind, range$closed)
  }

  # Parts of a distribution with the same support have the same limits, which can
  # be unknown for those that are far from them
  key <- vec_group_id(vctrs::new_data_frame(list(
    id = parts$rest_id, lim = vapply(field(support(parts$rest), "lim"), paste, character(1L), collapse = " ")
  )))
  same <- match(key, ifelse(is.na(lower), NA, key))
  i <- which(is.na(lower) & !is.na(same) & undefined < 1)
  lower[i] <- lower[same[i]]
  upper[i] <- upper[same[i]]
  closed[i, ] <- closed[same[i], ]

  # The limits of all parts for which g is defined
  n <- length(parts$n)
  id <- c(parts$id, parts$rest_id)
  p <- c(ifelse(is.na(y) & !is.na(parts$x), parts$p, 0), parts$rest_p * undefined)
  use <- !(c(is.na(y) & !is.na(parts$x), undefined == 1))
  lower <- c(y, lower)
  upper <- c(y, upper)
  closed <- rbind(matrix(TRUE, length(y), 2L), closed)
  group <- lapply(split(seq_along(id), factor(id, seq_len(n))), function(k) k[use[k]])
  lo <- vapply(group, function(k) if (length(k)) min(lower[k]) else NA_real_, numeric(1L))
  hi <- vapply(group, function(k) if (length(k)) max(upper[k]) else NA_real_, numeric(1L))
  lo[!(sum_by(p, id, n) <= 1e-4)] <- NA_real_
  list(
    lower = unname(lo), upper = unname(hi),
    closed = lapply(seq_len(n), function(i) {
      k <- group[[i]]
      c(any(closed[k[lower[k] == lo[i]], 1L]), any(closed[k[upper[k] == hi[i]], 2L]))
    })
  )
}

# The preimage `inv(at)` of `at` in the base distributions, for finding their
# point masses. The inverse is often inexact in floating point (`0.3 / 0.1` is
# `2.9999999999999996`), so it is replaced by the nearest integer when the
# transformation maps that integer back to `at`, up to rounding error. This
# doesn't rely on the inverse being exact, and leaves a value that isn't the
# image of an integer (such as 1.5 for `2 * dist_poisson(3)` at 3) as it is.
# The tolerance is a few thousand ulps (relative): wide enough for rounding
# error in the transformation, but narrow enough not to mistake neighbouring
# points of a shifted lattice (such as `dist_poisson(3) + 1e9`) for `at`.
#
# This is `NULL` if there is no inverse, or if it raises an error.
transformed_preimage <- function(tf, inv, at) {
  if (is.null(inv)) return(NULL)
  y <- tryCatch(suppressWarnings(inv(at)), error = function(e) NULL)
  if (is.null(y)) return(NULL)
  k <- round(y)
  fwd <- suppressWarnings(tf(k))
  snap <- which(
    is.finite(fwd) & is.finite(at) & abs(fwd - at) <= 1e-12 * pmax(abs(at), abs(fwd))
  )
  y[snap] <- k[snap]
  y
}

# The mass of the transformed distributions at `at`. This is the mass of the base
# distributions `dist` at the preimage of `at`. A value outside the image of the
# support has no preimage with mass, so its mass is 0.
#
# A non-monotonic transformation of a distribution on the integers can map several
# points to `at`, and one of a continuous distribution has a mass at the value of a
# flat section. These (and those without an inverse) don't use the preimage.
transformed_mass <- function(dist, tf, inv, at, ...) {
  at <- vec_recycle(at, vec_size(dist))
  dir <- transformed_dir(tf, dist, inv = inv)
  y <- transformed_preimage(tf, inv, at)
  if (is.null(y)) return(transformed_nonmonotonic(dist, tf, at, "mass", dir = dir))
  out <- point_mass_at(dist, y)
  nonmono <- which(dir == 0L)
  if (length(nonmono)) {
    out[nonmono] <- transformed_nonmonotonic(dist[nonmono], fn_slice(tf, nonmono), at[nonmono], "mass")
  }
  out
}

#' @export
point_mass_at.dist_transformed <- function(x, at, ...){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    transformed_mass(dist, tf, inv, transformed_arg(at, idx, n), ...)
  })
}

# The density of a continuous base distribution is transformed with the
# Jacobian of the inverse. A discrete base distribution has a probability mass
# rather than a density, which is the mass at the preimage of `at` (and 0 when
# `at` isn't in the image of the support), without a Jacobian.
#' @export
density.dist_transformed <- function(x, at, ...){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    at <- transformed_arg(at, idx, n)
    # The support of the base distribution can be slow to compute (such as
    # for `dist_wrap()`), so it is computed once
    if (any(slot_dims(dist) > 1L)) {
      # The density of a multivariate distribution is transformed with the
      # determinant of the Jacobian of the inverse, for each point (row)
      check_inverse(inv, "density")
      inv_f <- function(v) suppressWarnings(inv(v))
      jacobian <- vapply(seq_len(vec_size(at)), function(i) {
        abs(det(as.matrix(numDeriv::jacobian(inv_f, vec_slice(at, i)))))
      }, numeric(1L))
      return(dist_paired(density, dist, at = inv_f(at), ...) * jacobian)
    }
    at <- vec_recycle(at, vec_size(dist))
    base_sup <- distinct_support(dist)
    discrete <- support_is_lattice(base_sup)
    # Usually every distribution in the group is discrete or none is, and
    # they are then computed without subsetting
    sub <- function(v, i) if (all(i)) v else v[i]
    d <- rep(NA_real_, length(at))
    if (any(discrete)) {
      d[discrete] <- transformed_mass(
        sub(dist, discrete), fn_slice(tf, discrete), fn_slice(inv, discrete), sub(at, discrete), ...
      )
    }
    dir <- transformed_dir(tf, dist, inv = inv)
    cont <- !discrete & dir != 0L & !is.null(inv)
    if (any(cont)) {
      at_c <- sub(at, cont)
      inv_c <- fn_slice(inv, cont)
      inv_f <- function(v) suppressWarnings(inv_c(v))
      d[cont] <- tryCatch({
        dist_paired(density, sub(dist, cont), at = inv_f(at_c), ...) * abs(derivative(inv_f, at_c))
      }, error = function(e) NA_real_)
    }
    if (!is.null(inv)) {
      d <- clamp_support(d, at, transformed_support(dist, tf, base_sup, dir), 0, 0, outside = TRUE)
    }

    # The stored inverse only gives one of the points mapped to `at` by a
    # non-monotonic transformation, or there may not be one
    todo <- which(is.na(d) & !is.na(at) & !discrete)
    if (length(todo)) {
      d[todo] <- transformed_nonmonotonic(dist[todo], fn_slice(tf, todo), at[todo], "density", dir = dir[todo])
    }
    d
  })
}

# Replace the values `x` at points `at` that are beyond the limits of the support
# `sup` with `lower` or `upper`. A closed limit is within the support, and if
# `outside` is `FALSE` only limits that are open are used.
clamp_support <- function(x, at, sup, lower, upper, outside = FALSE) {
  lim <- vec_c(!!!field(sup, "lim"))
  lo <- lim[c(TRUE, FALSE)]
  hi <- lim[c(FALSE, TRUE)]
  closed <- vec_c(!!!field(sup, "closed"))
  closed_lo <- closed[c(TRUE, FALSE)]
  closed_hi <- closed[c(FALSE, TRUE)]
  valid <- !is.na(lo) & !is.na(hi)
  x[which(valid & (if (outside) at < lo | (at == lo & !closed_lo) else at <= lo & !closed_lo))] <- lower
  x[which(valid & (if (outside) at > hi | (at == hi & !closed_hi) else at >= hi & !closed_hi))] <- upper
  x
}

# Call the inner generic `.f` (`cdf` or `quantile`) with the argument `a`
# (paired with the distributions), accounting for the direction of the
# transformation. A decreasing transformation swaps the tails.
#
# Swapping the tails is only exact for continuous distributions, so the
# results of a decreasing transformation are corrected by
# `decreasing(dist, a, out, base_tail)`, where `out` is the result of `.f` in
# the swapped tail `base_tail` (see `transformed_cdf_mass()` and
# `transformed_quantile_atom()`).
#
# The results are `NA` where the direction `dir` is 0 (non-monotonic).
transformed_inner <- function(.f, dist, a, dir, ..., tail = "lower", decreasing = NULL) {
  swap <- c("lower" = "upper", "upper" = "lower")[[tail]]
  out <- rep(NA_real_, vec_size(dist))
  for (d in c(1L, -1L)) {
    i <- which(dir == d)
    if (!length(i)) next
    res <- dist_paired(.f, dist[i], vec_slice(a, i), ..., tail = if (d == 1L) tail else swap)
    if (is.matrix(res)) {
      # Multivariate distributions give a row for each distribution, with a
      # column for each variate
      if (!is.matrix(out)) out <- matrix(out, nrow = length(out), ncol = ncol(res))
      out[i, ] <- res
    } else {
      out[i] <- res
      if (d == -1L && !is.null(decreasing)) {
        out[i] <- decreasing(dist[i], a[i], out[i], swap)
      }
    }
  }
  out
}

# For a decreasing transformation `g`, the swapped tail gives P(g(X) <= q) as
# P(X > g^-1(q)), but it is P(X >= g^-1(q)). They differ by the mass of the
# base distribution at `a = g^-1(q)`, which is added to the lower tail (when
# the base tail is "upper") and subtracted from the upper tail.
transformed_cdf_mass <- function(dist, a, p, base_tail) {
  m <- point_mass_at(dist, a)
  pmin(pmax(if (base_tail == "upper") p + m else p - m, 0), 1)
}

# For a decreasing transformation `g`, the quantile at `p` is g(k) for the
# largest `k` with P(X >= k) >= p, while the base quantile in the swapped tail
# is the smallest `k` with P(X > k) <= p. They differ when P(X > k) is `p`
# (up to rounding error): `p` is then the cdf at an atom, and the quantile is
# at the next atom, k + 1 for distributions on the integers. The upper tail is
# the same, with P(X <= k) in place of P(X > k).
transformed_quantile_atom <- function(dist, p, k, base_tail) {
  lattice <- is_lattice(dist)
  if (!any(lattice)) return(k)
  s <- dist_paired(cdf, dist, q = k, tail = base_tail)
  next_atom <- which(lattice & is.finite(k) & abs(s - p) <= 1e-12 * p)
  k[next_atom] <- k[next_atom] + 1
  k
}

#' @export
cdf.dist_transformed <- function(x, q, ..., tail = "lower"){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    q <- transformed_arg(q, idx, n)
    q <- vec_recycle(q, vec_size(dist))
    dir <- transformed_dir(tf, dist, inv = inv)
    # The support of a multivariate distribution has a limit for each variate
    if (any(slot_dims(dist) > 1L)) {
      check_inverse(inv, "cdf")
      warn_transformed("cdf", dir == 0L, dir == 0L, 0)
      return(transformed_inner(cdf, dist, suppressWarnings(inv(q)), dir, ..., tail = tail))
    }
    p <- rep(NA_real_, vec_size(dist))
    y <- transformed_preimage(tf, inv, q)
    if (!is.null(y)) {
      p <- transformed_inner(
        cdf, dist, y, dir, ..., tail = tail, decreasing = transformed_cdf_mass
      )
      # TODO: Rework for support of closed limits and prevent computation
      lower <- as.numeric(tail == "upper")
      p <- clamp_support(p, q, transformed_support(dist, tf, dir = dir), lower, 1 - lower)
    }
    # Non-monotonic transformations, and those without an inverse (at `q`)
    todo <- which(is.na(p) & !is.na(q))
    if (length(todo)) {
      p[todo] <- transformed_nonmonotonic(dist[todo], fn_slice(tf, todo), q[todo], "cdf", tail, dir[todo])
    }
    p
  })
}

#' @export
quantile.dist_transformed <- function(x, p, ..., tail = "lower"){
  n <- vec_size(x)
  transformed_by_group(x, function(dist, tf, inv, idx) {
    p <- transformed_arg(p, idx, n)
    p <- vec_recycle(p, vec_size(dist))
    dir <- transformed_dir(tf, dist)
    if (any(slot_dims(dist) > 1L)) {
      warn_transformed("quantile", dir == 0L, dir == 0L, 0)
      return(tf(transformed_inner(quantile, dist, p, dir, ..., tail = tail)))
    }
    # Check further into the tails for the quantiles that are there
    far <- which(dir != 0L & (p < direction_probs[1L] | p > 1 - direction_probs[1L]))
    if (length(far)) {
      dir[far] <- transformed_dir(fn_slice(tf, far), dist[far], direction_probs_far)
      # The limits of the support, unless they contradict the direction
      end <- far[dir[far] != 0L & p[far] %in% c(0, 1)]
      if (length(end)) {
        base_sup <- distinct_support(dist[end])
        lim <- field(transformed_support(dist[end], fn_slice(tf, end), base_sup, dir[end]), "lim")
        unknown <- vapply(lim, anyNA, logical(1L)) & !vapply(field(base_sup, "lim"), anyNA, logical(1L))
        dir[end[unknown]] <- 0L
      }
    }
    out <- suppressWarnings(tf(transformed_inner(
      quantile, dist, p, dir, ..., tail = tail, decreasing = transformed_quantile_atom
    )))
    out[which(dir == 0L)] <- NA
    todo <- which(is.na(out) & !is.na(p))
    if (length(todo)) {
      out[todo] <- transformed_nonmonotonic(dist[todo], fn_slice(tf, todo), p[todo], "quantile", tail)
    }
    out
  })
}

#' @export
generate.dist_transformed <- function(x, times, ...){
  n <- vec_size(x)
  times <- vec_recycle(times, n)
  res <- transformed_by_group(x, function(dist, tf, inv, idx) {
    r <- generate(dist, times = list(times[idx]), ...)
    # Transform all draws at once, keeping those of each distribution together
    tf <- fn_slice(tf, rep(seq_along(idx), times[idx]))
    vec_chop(tf(vec_c(!!!r)), sizes = times[idx])
  })
  res
}

#' @export
mean.dist_transformed <- function(x, ...){
  transformed_moments(x, "mean")
}

#' @export
covariance.dist_transformed <- function(x, ...){
  transformed_moments(x, "variance")
}

# Whether the transformation `tf` of one continuous distribution has any point masses,
# or only point masses, from where it is flat
transformed_flat <- function(dist, tf) {
  q <- as.double(quantile(dist, stats::ppoints(999L))[[1L]])
  h <- pmax(1e-6 * (q[750L] - q[250L]), 1e-9 * abs(q))
  y <- suppressWarnings(cbind(tf(q), tf(q + h)))
  flat <- (y[, 1L] == y[, 2L])[is.finite(y[, 1L]) & is.finite(y[, 2L])]
  if (!length(flat)) return(c(any = NA, all = NA))
  runs <- rle(flat)
  # Jumps between point masses are isolated
  c(any = any(flat), all = mean(flat) > 0.9 && !any(runs$lengths[!runs$values] > 1L))
}

#' @export
is_dist_discrete.dist_transformed <- function(x, ...) {
  transformed_by_group(x, function(dist, tf, inv, idx) {
    out <- is_dist_discrete(dist)
    if (is_identity(tf)) return(out)
    out[!out] <- NA
    i <- which(is.na(out) & is_dist_continuous(dist) & !is_dist_multivariate(dist))
    out[i] <- vapply(i, function(i) transformed_flat(dist[i], tf)[["all"]], logical(1L))
    out
  }, paired = FALSE)
}

#' @export
is_dist_continuous.dist_transformed <- function(x, ...) {
  transformed_by_group(x, function(dist, tf, inv, idx) {
    # Point masses are still point masses after they are transformed
    out <- is_dist_continuous(dist)
    if (is_identity(tf)) return(out)
    out[which(out & is_dist_multivariate(dist))] <- NA
    i <- which(out)
    out[i] <- vapply(i, function(i) !transformed_flat(dist[i], tf)[["any"]], logical(1L))
    out
  }, paired = FALSE)
}

#' @export
is_dist_unimodal.dist_transformed <- function(x, ...) {
  # Other transformations can add or remove modes
  ifelse(vapply(x[["transform"]], is_identity, logical(1L)), is_dist_unimodal(x[["dist"]]), NA)
}

#' @export
modes.dist_transformed <- function(x, n = 512, ...) {
  if (all(vapply(x[["transform"]], is_identity, logical(1L)))) {
    return(apply_dist(x[["dist"]], modes, n = n, ..., .ptype = list()))
  }
  transformed_by_group(x, function(dist, tf, inv, idx) {
    out <- vector("list", length(idx))
    # Distributions which may be unimodal (`NA`) can have narrow peaks, as for mixtures
    one <- is_dist_unimodal(dist)
    i <- which(!is.na(one) & is_dist_continuous(dist) & !is_dist_multivariate(dist))
    if (length(i)) {
      out[i] <- transformed_modes(dist[i], tf, inv, if (all(one[i])) min(n, 128L) else n)
    }
    # Other distributions are searched one at a time
    for (i in which(lengths(out) == 0L)) {
      out[i] <- modes.dist_default(vec_slice(x, idx[i]), n = n, ...)
    }
    out
  }, paired = FALSE)
}

# The modes of the continuous distributions `dist` transformed by a monotonic
# `tf`, found together from their density at values of `dist`. These are `NULL` if `tf`
# isn't strictly monotonic, and for peaks that are flat or beside a limit.
transformed_modes <- function(dist, tf, inv, n) {
  out <- vector("list", length(dist))
  g <- function(x) suppressWarnings(tf(x))
  tail <- 10^-(12:4)
  p <- c(0, tail, stats::ppoints(n), 1 - tail, 1)
  q <- suppressWarnings(quantile(dist, p), classes = "simpleWarning")
  x <- lapply(q, function(q) {
    # The distance to a limit isn't precise for points close to it
    edge <- pmin(q - q[1L], q[length(q)] - q)
    q <- q[!edge > 0 | edge > 1e-8 * abs(q)]
    q <- sort(unique(q[is.finite(q)]))
    q <- sort(unique(c(q, q[-1L] - diff(q) / 2)))
    y <- g(q)
    q[is.finite(y) & !duplicated(y)]
  })
  dir <- transformed_dir(tf, dist, inv = inv)
  i <- which(dir != 0L & lengths(x) > 2L)
  if (!length(i)) return(out)

  lower <- vapply(q, `[`, numeric(1L), 1L)
  upper <- vapply(q, `[`, numeric(1L), length(p))
  scale <- vapply(q, stats::IQR, numeric(1L), na.rm = TRUE)
  # The log density of the transformed distributions at `tf(at)`
  f <- function(at, id) {
    slope <- transformed_slope(g, at, scale[id], lower[id], upper[id])
    y <- suppressWarnings(dist_paired(log_density, dist[id], at = at) - log(abs(slope)))
    replace(y, is.na(y), -Inf)
  }
  id <- rep(i, lengths(x[i]))
  y <- split(f(unlist(x[i]), id), factor(id, seq_along(x)))
  peaks <- vector("list", length(x))
  peaks[i] <- lapply(y[i], modes_peaks)

  ok <- vapply(i, function(i) {
    x <- x[[i]]
    y <- y[[i]]
    k <- peaks[[i]]
    # Limits of the support are only used if they have a density
    inside <- !x %in% q[[i]][c(1L, length(p))]
    ends <- range(which(y > -Inf))
    # Steps, such as from rounding
    mid <- x[x > q[[i]][2L + length(tail)] & x < q[[i]][length(p) - length(tail) - 1L]]
    steps <- g(mid) == g(mid + 1e-6 * scale[i])
    level <- abs(diff(y)) < 1e-8
    length(k) > 0L && all(diff(g(x)) * dir[i] > 0) && !any(y[inside] == Inf) &&
      !any(k %in% ends & inside[k]) && !any(steps, na.rm = TRUE) &&
      !any(level[-1L] & level[-length(level)], na.rm = TRUE)
  }, logical(1L))
  i <- i[ok]
  if (!length(i)) return(out)
  found <- modes_refine(function(at, id) f(at, i[id]), x[i], y[i], peaks[i])
  out[i] <- lapply(found, function(x) sort(tf(x)))
  out
}

# The derivative of `tf` at each of `x`, with steps relative to the `scale` of the
# distribution or the distance to its limits, whichever has less numerical error
transformed_slope <- function(tf, x, scale, lower, upper) {
  step <- pmax(abs(x), scale)
  edge <- pmin(x - lower, upper - x)
  wide <- derivative_error(tf, x, 1e-4 * step)
  near <- derivative_error(tf, x, pmin(1e-4 * step, ifelse(edge > 0, 0.1 * edge, Inf)))
  ifelse(near$error < wide$error, near$value, wide$value)
}

#' @export
mode_points.dist_transformed <- function(x, n) {
  lim <- as.double(quantile(wrap_dist(list(x)), c(0, 1))[[1L]])
  pts <- mode_points(dist_elem(x[["dist"]], 1L), n)
  pts <- c(lim, suppressWarnings(x[["transform"]][[1L]](pts)))
  sort(unique(pts[is.finite(pts)]))
}

#' @export
variance.dist_transformed <- covariance.dist_transformed

#' @method Math dist_transformed
#' @export
Math.dist_transformed <- function(x, ...) {
  tf <- x[["transform"]]
  inv <- x[["inverse"]]
  generic <- .Generic
  dots <- dots_list(...)
  inverse_fun <- get_unary_inverse(.Generic)

  # Compose the transformation with each distinct transformation (and inverse)
  key_tf <- fn_group_id(tf)
  key_inv <- fn_group_id(inv)
  trans <- fns_by_group(function(i) {
    new_function(exprs(x = ), body = expr((!!sym(generic))((!!tf[[i]])(x), !!!dots)))
  }, key_tf, key_inv)
  if (!is.null(inverse_fun) && length(dots)) {
    inverse_fun <- new_function(exprs(x = ), expr((!!inverse_fun)(x, !!!dots)))
  }
  inverse <- fns_by_group(function(i) compose_inverse(inv[[i]], inverse_fun), key_tf, key_inv)

  dist_record(dist_transformed(x[["dist"]], trans, inverse))
}

# The direction of `f` over the (ordered) base quantiles `q`: 1L = increasing, -1L =
# decreasing, 0L = non-monotonic or undefined at some of them
monotonic_dir_q <- function(f, q) {
  v <- suppressWarnings(f(q))
  # Undefined for a value of the distribution
  if (length(v) == length(q) && any(is.na(v) & !is.na(q))) return(0L)
  d <- diff(v[is.finite(v)])
  d <- d[d != 0]
  if (!length(d)) return(1L)
  if (all(d > 0)) return(1L)
  if (all(d < 0)) return(-1L)
  0L
}
