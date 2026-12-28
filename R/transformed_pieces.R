# Probabilities, densities and quantiles of g(X) for a continuous X, where the
# transformation g isn't monotonic or has no inverse. Only g itself is needed.
#
# * `transformed_pieces()` splits X into pieces on which g is monotonic. It
#   depends only on g and the distributions, for many distributions at once.
# * `pieces_cross()` finds where each piece crosses a value y, for many values.
# * `pieces_cdf()`, `pieces_mass()`, `pieces_density()` and `pieces_quantile()`
#   use the crossings, and `pieces_range()` gives the limits of the support.
# * `transformed_nonmonotonic()` applies these to paired distributions and
#   values, computing the pieces once for each distinct distribution.
#
# As g is only evaluated at a finite number of points, a feature that is
# narrower than the distance between them (about 0.02 standard deviations) can
# be missed. The error is then up to the probability of that feature.
#
# TODO: A computer algebra system (such as the symbolic package) could improve
# this when it can solve for g, see `_dev/non-monotonic-design.md`. The places
# where it would be used are marked with TODO(symbolic).

# Results are `NA` if more than this probability is in parts of X where g can't
# be split into monotonic pieces
pieces_tol <- 1e-8

# Normal scores of the initial grid, which reaches far enough for the relative
# accuracy of very small tail probabilities
pieces_grid <- c(-37:-9, seq(-160, 160) / 20, 9:37)

# The size of a change in `y` that can be explained by rounding error
rounding_error <- function(y1, y2) {
  out <- 16 * .Machine$double.eps * pmax(abs(y1), abs(y2))
  out[!is.finite(out)] <- 0
  out
}

# The sign of the change from `y1` to `y2`, or 0 if it is within rounding error
change_sign <- function(y1, y2) {
  d <- y2 - y1
  d[is.nan(d)] <- 0
  sign(d) * (abs(d) > rounding_error(y1, y2))
}

# Whether distributions have point masses, other than those on the integers.
# These aren't supported, as g(X) then has both a density and point masses.
has_point_mass <- function(dist) {
  fam <- stats::family(dist)
  out <- fam %in% c("sample", "degenerate", "inflated")
  for (i in which(fam %in% c("mixture", "convolved", "truncated"))) {
    d <- dist_elem(dist[i], 1L)
    inner <- if (fam[i] == "mixture") mixture_parts(d)$flat else d[["dist"]]
    if (!is_distribution(inner)) inner <- vec_c(!!!inner)
    atoms <- has_point_mass(inner) | is_lattice(inner)
    # A sum is continuous if any of its terms are
    out[i] <- if (fam[i] == "convolved") all(atoms) else any(atoms)
  }
  out
}

# Split `dist` into pieces on which `tf` is monotonic. This gives:
# * nodes `x` (sorted within each distribution `id`) with values `y`
# * pieces from node `start` to node `end` of distribution `piece_id`, with
#   probability `mass`. Those of a distribution are `piece_n` consecutive pieces
#   from `piece_1`.
# * `undefined`, the probability that g is undefined
# * `unresolved`, the probability of cells (between neighbouring nodes) in which
#   g isn't monotonic. This limits the error of the c.d.f.
# * `ok`, which is `FALSE` if the quantiles of X are missing or have point masses
transformed_pieces <- function(dist, tf, max_nodes = 2e4, max_rounds = 12L) {
  n <- vec_size(dist)
  g <- function(x) {
    y <- as.double(suppressWarnings(tf(x)))
    if (length(y) == length(x)) y else rep_len(y, length(x))
  }

  # Evaluate g at quantiles over evenly spaced normal scores, using the upper
  # tail above the median
  z <- pieces_grid
  q <- tryCatch(suppressWarnings(rbind(
    matrix(unlist(quantile(dist, stats::pnorm(z[z <= 0]))), ncol = n),
    matrix(unlist(quantile(dist, stats::pnorm(-z[z > 0]), tail = "upper")), ncol = n)
  )), error = function(e) matrix(NA_real_, length(z), n))
  centre <- q[abs(z) <= 4, , drop = FALSE]
  ok <- colSums(!is.finite(centre)) == 0 &
    colSums(centre[-1L, , drop = FALSE] <= centre[-nrow(centre), , drop = FALSE]) %in% 0
  ok <- ok & !has_point_mass(dist)
  median <- q[z == 0, ]
  # Cells narrower than this have a negligible probability
  narrow <- 1e-13 * (q[z == 0.5, ] - q[z == -0.5, ])
  body <- q[c(which(z == -8), which(z == 8)), , drop = FALSE]
  q[, !ok] <- NA_real_

  # `turn` marks turning points which have been located. `check` and `bad` are
  # for the cell after each node, if it needs to be checked and isn't monotonic.
  keep <- is.finite(q)
  nodes <- list(x = q[keep], id = col(q)[keep])
  nodes$y <- g(nodes$x)
  nodes$turn <- nodes$bad <- logical(length(nodes$x))
  nodes$check <- !nodes$turn
  sort_nodes <- function(nodes) {
    o <- order(nodes$id, nodes$x, !nodes$turn, !nodes$check)
    nodes <- lapply(nodes, `[`, o)
    m <- length(o)
    if (m < 2L) return(nodes)
    lapply(nodes, `[`, c(TRUE, nodes$id[-1L] != nodes$id[-m] | nodes$x[-1L] != nodes$x[-m]))
  }
  add_nodes <- function(nodes, id, x, turn = FALSE) {
    m <- length(x)
    new <- list(x = x, id = id, y = g(x), turn = rep(turn, m), bad = logical(m), check = rep(TRUE, m))
    nodes <- sort_nodes(Map(c, nodes, new[names(nodes)]))
    # The cells before new nodes have also changed
    changed <- which(nodes$check & !nodes$bad) - 1L
    nodes$check[changed[changed > 0L]] <- TRUE
    nodes
  }
  # Cells with the same distribution at both ends, and with g defined there
  find_cells <- function(nodes) {
    m <- length(nodes$x)
    if (m < 2L) return(integer())
    defined <- !is.na(nodes$y)
    which(nodes$id[-1L] == nodes$id[-m] & defined[-1L] & defined[-m])
  }
  nodes <- sort_nodes(nodes)

  # Find the limits of where g is defined by bisection
  m <- length(nodes$x)
  undefined <- is.na(nodes$y)
  i <- which(nodes$id[-1L] == nodes$id[-m] & undefined[-1L] != undefined[-m])
  if (length(i)) {
    a <- nodes$x[i + undefined[i + 1L]]
    b <- nodes$x[i + !undefined[i + 1L]]
    for (step in seq_len(60L)) {
      mid <- a / 2 + b / 2
      lost <- is.na(g(mid))
      a <- ifelse(lost, mid, a)
      b <- ifelse(lost, b, mid)
    }
    nodes <- add_nodes(nodes, rep(nodes$id[i], 2L), c(a, b))
  }

  # TODO(symbolic): Solutions of g'(x) = 0 could be added to the nodes here, which
  # would find turning points that are too close together for the grid.
  for (round in seq_len(max_rounds)) {
    # Locate the turning point between cells that change in opposite directions
    cells <- find_cells(nodes)
    s <- numeric(length(nodes$x))
    s[cells] <- change_sign(nodes$y[cells], nodes$y[cells + 1L])
    i <- which(s[-1L] * s[-length(s)] == -1) + 1L
    i <- i[!nodes$turn[i]]
    if (length(i)) {
      x <- turning_points(g, nodes$x[i - 1L], nodes$x[i + 1L], s[i - 1L])
      nodes <- add_nodes(nodes, nodes$id[i], x, turn = TRUE)
    }

    # Check that g moves in one direction within each new cell. The points are at
    # irregular distances, to not match the period of g. A rapidly oscillating g
    # can pass by chance, so once a cell has failed there are more points.
    cells <- find_cells(nodes)
    cells <- cells[nodes$check[cells] & !nodes$bad[cells]]
    cells <- cells[nodes$x[cells + 1L] - nodes$x[cells] > narrow[nodes$id[cells]]]
    nodes$check[] <- FALSE
    if (!length(cells)) break
    at <- if (round == 1L) c(0.391, 0.727) else c(0.137, 0.291, 0.455, 0.618, 0.833)
    width <- nodes$x[cells + 1L] - nodes$x[cells]
    inner <- outer(width, at) + nodes$x[cells]
    y <- cbind(nodes$y[cells], matrix(g(inner), ncol = length(at)), nodes$y[cells + 1L])
    s <- matrix(change_sign(y[, -ncol(y)], y[, -1L]), nrow = length(cells))
    split <- rowSums(is.na(y)) > 0 | (rowSums(s < 0) > 0 & rowSums(s > 0) > 0)
    if (!any(split)) break

    # Split these cells, unless there are too many
    size <- tabulate(nodes$id, n) + length(at) * tabulate(nodes$id[cells[split]], n)
    full <- split & (size[nodes$id[cells]] > max_nodes | round == max_rounds)
    nodes$bad[cells[full]] <- TRUE
    split <- split & !full
    if (round == 1L) nodes$check <- nodes$id %in% nodes$id[cells[split]]
    if (any(split)) {
      nodes <- add_nodes(nodes, rep(nodes$id[cells[split]], length(at)), as.vector(inner[split, ]))
    }
  }

  # Neighbouring cells are in the same piece until the direction changes. Flat
  # cells are in the piece before them (or after, if they are first).
  x <- nodes$x
  y <- nodes$y
  id <- nodes$id
  cells <- find_cells(nodes)
  s <- change_sign(y[cells], y[cells + 1L])
  run <- cumsum(c(TRUE, diff(cells) != 1L)[seq_along(cells)])
  change <- which(s != 0)
  change <- change[c(TRUE, run[change][-1L] != run[change][-length(change)] | s[change][-1L] != s[change][-length(change)])[seq_along(change)]]
  # The first direction of a run also applies to the flat cells before it
  begins <- !duplicated(run)
  is_first <- !duplicated(run[change])
  begins[change[!is_first]] <- TRUE
  begins <- which(begins)
  start <- cells[begins]
  end <- cells[c(begins[-1L] - 1L, length(cells))[seq_along(begins)]] + 1L

  # The probability of being beyond each end, from the nearest tail
  out <- list(dist = dist, g = g, n = n, x = x, y = y, id = id, median = median, narrow = narrow,
              start = start, end = end, piece_id = id[start])
  p1 <- pieces_tail(out, out$piece_id, x[start])
  p2 <- pieces_tail(out, out$piece_id, x[end])
  # The outermost pieces extend to the limits of X
  lower <- x[start]
  upper <- x[end]
  first <- !duplicated(id)[start]
  last <- !duplicated(id, fromLast = TRUE)[end]
  lower[first] <- -Inf
  upper[last] <- Inf
  p1[first] <- 0
  p2[last] <- 0
  out[c("lower", "upper", "p_lower", "p_upper")] <- list(lower, upper, p1, p2)
  out$mass <- pieces_between(out, out$piece_id, lower, p1, upper, p2)
  out$piece_1 <- match(seq_len(n), out$piece_id)
  out$piece_n <- tabulate(out$piece_id, n)

  total <- function(v, id) {
    res <- numeric(n)
    if (length(id)) res[unique(id)] <- rowsum(v, id, reorder = FALSE)
    res
  }
  out$undefined <- pmax(1 - total(out$mass, out$piece_id), 0)
  out$undefined[out$undefined < 1e-13] <- 0
  bad <- which(nodes$bad)
  out$unresolved <- total(pieces_between(
    out, id[bad], x[bad], pieces_tail(out, id[bad], x[bad]),
    x[bad + 1L], pieces_tail(out, id[bad], x[bad + 1L])
  ), id[bad])
  out$ok <- ok
  out$body <- body
  # Distributions can be missing, rather than have quantiles that aren't usable
  out$missing <- is.na(median)
  out
}

# The probability that X is beyond `x` for distributions `i`, in the lower tail if
# `x` is below the median, and in the upper tail otherwise
pieces_tail <- function(pieces, i, x) {
  upper <- x >= pieces$median[i]
  out <- numeric(length(x))
  for (tail in c("lower", "upper")) {
    j <- which(upper == (tail == "upper"))
    if (length(j)) out[j] <- dist_paired(cdf, pieces$dist[i[j]], q = x[j], tail = tail)
  }
  out
}

# The probability that X is between `a` and `b`, given their tail probabilities
pieces_between <- function(pieces, i, a, p_a, b, p_b) {
  median <- pieces$median[i]
  pmax(ifelse(a >= median, p_a - p_b, ifelse(b >= median, 1 - p_a - p_b, p_b - p_a)), 0)
}

# Local maxima (`s = 1`) or minima (`s = -1`) of g between `a` and `b`, by golden
# section search
turning_points <- function(g, a, b, s) {
  ratio <- (sqrt(5) - 1) / 2
  limits <- list(a + 1e-9 * (b - a), b - 1e-9 * (b - a))
  value <- function(x) {
    y <- s * g(x)
    y[is.na(y)] <- -Inf
    y
  }
  x1 <- b - ratio * (b - a)
  x2 <- a + ratio * (b - a)
  y1 <- value(x1)
  y2 <- value(x2)
  for (step in seq_len(80L)) {
    if (all(b - a <= 4 * .Machine$double.eps * (abs(a) + abs(b)))) break
    left <- y1 > y2
    a <- ifelse(left, a, x1)
    b <- ifelse(left, x2, b)
    x_new <- ifelse(left, b - ratio * (b - a), a + ratio * (b - a))
    y_new <- value(x_new)
    x_old <- ifelse(left, x1, x2)
    y_old <- ifelse(left, y1, y2)
    x1 <- ifelse(left, x_new, x_old)
    y1 <- ifelse(left, y_new, y_old)
    x2 <- ifelse(left, x_old, x_new)
    y2 <- ifelse(left, y_old, y_new)
  }
  x <- ifelse(y1 >= y2, x1, x2)
  y <- pmax(y1, y2)
  # The turning point is only found to within the square root of the rounding
  # error, so use a rounder number if it is at least as extreme (such as 0)
  for (digits in 1:8) {
    x_round <- round(x, digits)
    y_round <- value(x_round)
    better <- which(x_round > limits[[1L]] & x_round < limits[[2L]] & y_round >= y & is.finite(y_round))
    x[better] <- x_round[better]
    y[better] <- y_round[better]
  }
  x
}

# Roots of `f(x, i)` between each `a[i]` and `b[i]`, by Chandrupatla's method.
# This is as safe as bisection, and all roots are found together.
#
# TODO(symbolic): An inverse for each piece of g would replace this for finding
# crossings, which is much faster for many distributions.
find_roots <- function(f, a, b, f_a, f_b, max_steps = 100L) {
  x <- a
  f_x <- f_a
  i <- seq_along(a)
  c <- a
  f_c <- f_a
  t <- rep(0.5, length(a))
  for (step in seq_len(max_steps)) {
    if (!length(i)) break
    x_t <- a + t * (b - a)
    f_t <- f(x_t, i)
    # Move past a point where g is undefined, such as at a pole
    lost <- which(is.na(f_t))
    if (length(lost)) {
      x_t[lost] <- x_t[lost] + 1e-3 * (b[lost] - x_t[lost])
      f_t[lost] <- f(x_t[lost], i[lost])
      lost <- lost[is.na(f_t[lost])]
      f_t[lost] <- 0
    }
    same <- sign(f_t) == sign(f_a)
    c <- ifelse(same, a, b)
    f_c <- ifelse(same, f_a, f_b)
    b <- ifelse(same, b, a)
    f_b <- ifelse(same, f_b, f_a)
    a <- x_t
    f_a <- f_t

    a_best <- abs(f_a) < abs(f_b)
    x[i] <- ifelse(a_best, a, b)
    f_x[i] <- ifelse(a_best, f_a, f_b)
    tol <- (2 * .Machine$double.eps * abs(x[i]) + 1e-300) / abs(b - a)
    active <- which(tol <= 0.5 & f_x[i] != 0)
    # f(x) isn't 0 if it is undefined
    f_x[i[lost]] <- Inf

    i <- i[active]
    a <- a[active]
    b <- b[active]
    c <- c[active]
    f_a <- f_a[active]
    f_b <- f_b[active]
    f_c <- f_c[active]
    tol <- tol[active]
    # Inverse quadratic interpolation where this is safe, or else bisection
    xi <- (a - b) / (c - b)
    phi <- (f_a - f_b) / (f_c - f_b)
    t <- f_a / (f_b - f_a) * f_c / (f_b - f_c) + (c - a) / (b - a) * f_a / (f_c - f_a) * f_b / (f_c - f_b)
    safe <- phi^2 < xi & (1 - phi)^2 < 1 - xi & is.finite(t)
    t[!(safe %in% TRUE)] <- 0.5
    t <- pmin(pmax(t, tol), 1 - tol)
  }
  list(x = x, f = f_x)
}

# For values `y` of distributions `i`, find where each of their pieces crosses
# from g(x) <= y to g(x) > y (or g(x) < y to g(x) >= y if `strict`). This has a row
# for each pair `k` of a value and a `piece`, with whether g is `below` y at the
# start and end of the piece, the crossing `x` between them (if these differ),
# the difference `error` of g(x) from y (which isn't small at a jump), and the
# `cell` it is in.
pieces_cross <- function(pieces, i, y, strict = FALSE) {
  size <- pieces$piece_n[i]
  k <- rep(seq_along(i), size)
  piece <- rep(pieces$piece_1[i], size) + sequence(size) - 1L
  y <- y[k]
  is_below <- if (strict) `<` else `<=`
  from <- pieces$start[piece]
  to <- pieces$end[piece]
  below1 <- is_below(pieces$y[from], y)
  below2 <- is_below(pieces$y[to], y)
  x <- error <- rep(NA_real_, length(k))
  cell <- rep(NA_integer_, length(k))

  # With very many pieces, don't look within those that have no probability
  negligible <- pieces$mass[piece] < 1e-18 & size[k] > 50
  j <- which(below1 != below2 & !negligible)
  if (length(j)) {
    from <- from[j]
    to <- to[j]
    y <- y[j]
    # The cell is found by bisection, as nodes are in order within a piece
    while (any(wide <- to - from > 1L)) {
      mid <- (from + to) %/% 2L
      same <- is_below(pieces$y[mid], y) == below1[j]
      from <- ifelse(wide & same, mid, from)
      to <- ifelse(wide & !same, mid, to)
    }
    # A value equal to y is on the side given by `strict`, so that this finds the
    # end of a flat section
    nudge <- function(d) {
      d[which(d == 0)] <- if (strict) .Machine$double.xmin else -.Machine$double.xmin
      d
    }
    root <- find_roots(
      function(x, r) nudge(pieces$g(x) - y[r]),
      pieces$x[from], pieces$x[to], nudge(pieces$y[from] - y), nudge(pieces$y[to] - y)
    )
    x[j] <- root$x
    error[j] <- root$f
    cell[j] <- from
  }
  list(k = k, piece = piece, below1 = below1, below2 = below2, x = x, error = error, cell = cell)
}

# P(g(X) <= y) or P(g(X) > y), or P(g(X) < y) or P(g(X) >= y) if `strict`, given
# that g is defined
pieces_cdf <- function(pieces, i, y, tail = "lower", strict = FALSE) {
  cross <- pieces_cross(pieces, i, y, strict)
  piece <- cross$piece
  in1 <- cross$below1 == (tail == "lower")
  in2 <- cross$below2 == (tail == "lower")
  p <- ifelse(in1 & in2, pieces$mass[piece], 0)
  j <- which(!is.na(cross$x))
  if (length(j)) {
    x <- cross$x[j]
    id <- i[cross$k[j]]
    piece <- piece[j]
    p_x <- pieces_tail(pieces, id, x)
    p[j] <- ifelse(
      in1[j],
      pieces_between(pieces, id, pieces$lower[piece], pieces$p_lower[piece], x, p_x),
      pieces_between(pieces, id, x, p_x, pieces$upper[piece], pieces$p_upper[piece])
    )
  }
  out <- numeric(length(i))
  k <- unique(cross$k)
  out[k] <- rowsum(p, cross$k, reorder = FALSE)
  pmin(out / (1 - pieces$undefined[i]), 1)
}

# Which cells are flat, as g(X) has a point mass at their value
pieces_flat <- function(pieces) {
  m <- length(pieces$x)
  which(
    pieces$id[-1L] == pieces$id[-m] & pieces$y[-1L] == pieces$y[-m] &
      pieces$x[-1L] - pieces$x[-m] > pieces$narrow[pieces$id[-m]]
  )
}

# Whether g(X) has a point mass at `y`
pieces_has_mass <- function(pieces, i, y) {
  flat <- pieces_flat(pieces)
  vec_in(
    # Adding 0 so that 0 matches -0
    vctrs::new_data_frame(list(i = as.integer(i), y = y + 0)),
    vctrs::new_data_frame(list(i = as.integer(pieces$id[flat]), y = pieces$y[flat] + 0))
  )
}

# P(g(X) = y)
pieces_mass <- function(pieces, i, y) {
  out <- numeric(length(y))
  j <- which(pieces_has_mass(pieces, i, y))
  if (length(j)) {
    out[j] <- pmax(pieces_cdf(pieces, i[j], y[j]) - pieces_cdf(pieces, i[j], y[j], strict = TRUE), 0)
  }
  out
}

# The density of g(X) at y is the sum of f(x) / |g'(x)| over the crossings. It is
# infinite where g'(x) = 0, or if there is a point mass at y.
pieces_density <- function(pieces, i, y) {
  cross <- pieces_cross(pieces, i, y)
  k <- cross$k
  start <- pieces$start[cross$piece]
  end <- pieces$end[cross$piece]
  x <- cross$x
  cell <- cross$cell
  # `y` can also be the value at the end of a piece, which isn't crossed
  at <- which(pieces$y[start] == y[k] & is.na(x))
  x[at] <- pieces$x[start[at]]
  cell[at] <- start[at]
  at <- which(pieces$y[end] == y[k] & is.na(x))
  x[at] <- pieces$x[end[at]]
  cell[at] <- end[at] - 1L
  error <- ifelse(is.na(cross$x), 0, abs(cross$error))
  # At a jump or a pole, g passes y without being equal to it
  change <- pmin(abs(pieces$y[cell + 1L] - pieces$y[cell]), .Machine$double.xmax)
  j <- which(!is.na(x) & error <= 1e-7 * pmax(abs(y[k]), change))

  out <- numeric(length(y))
  if (length(j)) {
    x <- x[j]
    slope <- pieces_slope(
      pieces$g, x, pieces$x[start[j]], pieces$x[end[j]],
      pieces$x[cell[j] + 1L] - pieces$x[cell[j]]
    )
    f <- dist_paired(density, pieces$dist[i[k[j]]], at = x)
    f <- ifelse(f == 0, 0, f / slope)
    out[unique(k[j])] <- rowsum(f, k[j], reorder = FALSE)
  }
  out <- out / (1 - pieces$undefined[i])
  out[pieces_has_mass(pieces, i, y)] <- Inf
  out
}

# |g'(x)| for `x` in a piece between `lower` and `upper`, and a cell with the given
# `width`. Differences over four step sizes are extrapolated to a step of 0. They
# don't leave the piece, so are one-sided at its ends.
#
# TODO(symbolic): Use the symbolic derivative of g if there is one.
pieces_slope <- function(g, x, lower, upper, width) {
  below <- x - lower
  above <- upper - x
  one_sided <- pmin(below, above) < 1e-7 * (abs(x) + width)
  step <- ifelse(
    one_sided,
    pmin(0.05 * width, 0.2 * pmax(below, above)) * ifelse(above > below, 1, -1),
    pmin(pmax(0.25 * width, 1e-5 * abs(x)), 0.45 * pmin(below, above))
  )
  d <- vapply(0:3, function(j) {
    h <- step / 2^j
    x1 <- ifelse(one_sided, x, x - h)
    (g(x + h) - g(x1)) / (x + h - x1)
  }, numeric(length(x)))
  d <- matrix(d, ncol = 4L)
  for (m in 1:3) {
    ratio <- ifelse(one_sided, 2, 4)^m
    d[, 4:(m + 1L)] <- (ratio * d[, 4:(m + 1L)] - d[, 3:m]) / (ratio - 1)
  }
  slope <- abs(d[, 4L])
  # Use a much smaller step if the slope changes within this one, near a kink,
  # and the difference isn't explained by its larger rounding error
  h <- step * 1e-4
  x1 <- ifelse(one_sided, x, x - h)
  local <- abs((g(x + h) - g(x1)) / (x + h - x1))
  error <- .Machine$double.eps * (abs(x) * local + abs(g(x))) / abs(h)
  secant <- abs((g(x + step) - g(x)) / step)
  kink <- which(
    abs(slope - local) > pmax(ifelse(one_sided, 1e-3, 1e-6) * pmax(local, secant), 100 * error)
  )
  slope[kink] <- local[kink]
  # Zero, if the change is only rounding error
  slope[which(slope * abs(step) <= 1e-13 * abs(g(x)))] <- 0
  slope
}

# The smallest y with P(g(X) <= y) >= p, or P(g(X) > y) <= p for the upper tail
pieces_quantile <- function(pieces, i, p, tail = "lower") {
  # Work with the smaller tail, so that small probabilities are accurate
  upper <- if (tail == "upper") p <= 0.5 else p > 0.5
  p <- ifelse(upper == (tail == "upper"), p, 1 - p)
  # Increasing in y, and at least 0 from the quantile
  excess <- function(y, k, strict = FALSE) {
    out <- numeric(length(y))
    j <- which(!upper[k])
    if (length(j)) out[j] <- pieces_cdf(pieces, i[k[j]], y[j], strict = strict) - p[k[j]]
    j <- which(upper[k])
    if (length(j)) out[j] <- p[k[j]] - pieces_cdf(pieces, i[k[j]], y[j], "upper", strict = strict)
    out[abs(out) <= 1e-15 * p[k]] <- 0
    out
  }

  # Find which values at the nodes the quantile is between by bisection
  o <- order(pieces$id, pieces$y)
  o <- o[!is.na(pieces$y[o])]
  o <- o[!duplicated(vctrs::new_data_frame(list(pieces$id[o], pieces$y[o])))]
  node_y <- pieces$y[o]
  from <- match(i, pieces$id[o])
  to <- from + tabulate(pieces$id[o], pieces$n)[i] - 1L
  k <- seq_along(p)
  f_from <- excess(node_y[from], k)
  f_to <- excess(node_y[to], k)
  # The quantile is at one of the ends
  to <- ifelse(f_from >= 0, from, to)
  while (length(j <- which(to - from > 1L))) {
    mid <- (from[j] + to[j]) %/% 2L
    f_mid <- excess(node_y[mid], j)
    below <- f_mid < 0
    from[j[below]] <- mid[below]
    f_from[j[below]] <- f_mid[below]
    to[j[!below]] <- mid[!below]
    f_to[j[!below]] <- f_mid[!below]
  }
  a <- pmax(node_y[from], -.Machine$double.xmax)
  b <- node_y[to]
  out <- b

  # The node is the quantile if there is a point mass there which includes `p`
  j <- which(to > from & f_to > 0)
  mass <- pieces_has_mass(pieces, i[j], b[j])
  if (any(mass)) {
    f <- excess(b[j[mass]], j[mass], strict = TRUE)
    j <- setdiff(j, j[mass][f < 0])
  }
  b <- pmin(b, .Machine$double.xmax)
  # Search over a log scale if they are of different magnitudes (near a pole)
  wide <- pmax(abs(a), abs(b)) > pmax(100 * pmin(abs(a), abs(b)), 1e3)
  for (log in unique(wide[j])) {
    r <- j[wide[j] == log]
    scale <- if (log) function(y) sign(y) * log1p(abs(y)) else identity
    unscale <- if (log) function(t) sign(t) * pmin(expm1(abs(t)), .Machine$double.xmax) else identity
    out[r] <- unscale(find_roots(
      function(t, s) excess(unscale(t), r[s]), scale(a[r]), scale(b[r]), f_from[r], f_to[r]
    )$x)
  }

  # The limits of the support
  end <- which(p == 0)
  if (length(end)) {
    range <- pieces_range(pieces)
    out[end] <- ifelse(upper[end], range$upper[i[end]], range$lower[i[end]])
  }
  out
}

# The values of g at the limits `lim` of X. This can be undefined for an infinite
# limit when g isn't, such as `Inf - Inf` for `x^2 - x`. It is then infinite if g
# keeps growing in the same direction.
pieces_limit <- function(g, lim) {
  y <- g(lim)
  for (i in which(is.na(y) & is.infinite(lim))) {
    v <- g(sign(lim[i]) * 10^seq(8, 96, by = 8))
    v <- v[!is.nan(v)]
    v <- v[seq_len(min(which(is.infinite(v)), length(v)))]
    growing <- length(v) >= 3L && all(sign(v) == sign(v[1L])) &&
      all(diff(abs(v)) > 0) && abs(v[length(v)]) > 1e30
    if (growing) y[i] <- sign(v[1L]) * Inf
  }
  y
}

# The limits of g(X), and whether they are included (`closed`). These are `NA` if
# they are unknown, as g is undefined at a limit of X and is still moving there.
pieces_range <- function(pieces) {
  sup <- support(pieces$dist)
  ends <- lapply(c(-1, 1), function(s) {
    out <- vapply(seq_len(pieces$n), function(i) {
      j <- which(pieces$id == i & !is.na(pieces$y))
      if (!length(j)) return(c(NA_real_, 0))
      x <- pieces$x[j]
      y <- s * pieces$y[j]
      lim <- as.double(field(sup, "lim")[[i]])
      y_lim <- s * pieces_limit(pieces$g, lim)
      largest <- max(y, y_lim, na.rm = TRUE)

      # Is it reached inside of the support, before g could underflow?
      inside <- x > max(lim[1L], -Inf, na.rm = TRUE) & x < min(lim[2L], Inf, na.rm = TRUE) &
        x >= pieces$body[1L, i] & x <= pieces$body[2L, i]
      at <- x[inside & y == largest]
      if (length(at) && abs(largest) > 1e6 * abs(stats::median(y))) {
        # At a pole, g is much smaller at points which are very close
        near <- pieces$g(at[1L] + c(-1, 1) * 1e6 * pieces$narrow[i])
        if (all(abs(near) < abs(largest) / 2, na.rm = TRUE)) largest <- Inf
      }
      if (!length(at) && anyNA(y_lim) && is.finite(largest)) return(c(NA_real_, 0))
      closed <- length(at) || any(field(sup, "closed")[[i]] & y_lim == largest, na.rm = TRUE)
      c(s * largest, closed && is.finite(largest))
    }, numeric(2L))
    list(value = out[1L, ], closed = out[2L, ] == 1)
  })
  list(
    lower = ends[[1L]]$value, upper = ends[[2L]]$value,
    closed = Map(c, ends[[1L]]$closed, ends[[2L]]$closed)
  )
}

# ------------------------------------------------------------------------------
# Transformations of distributions which aren't monotonic, or have no inverse
# ------------------------------------------------------------------------------

# The `stat` of distributions `dist` transformed by `tf`, at the values (or
# probabilities) `a` paired with them:
# * "cdf": P(g(X) <= a), or P(g(X) > a) for the upper `tail`
# * "mass": P(g(X) = a)
# * "density": the density of g(X) at a (the mass, for X on the integers)
# * "quantile": the quantile of g(X) at the probability a
#
# As for the moments, these are given that g is defined if it is undefined with a
# probability of at most 1e-4, and are otherwise `NA`. They are also `NA` if they
# can't be computed accurately. There is one warning for all of these.
#
# The direction `dir` of `tf` is given for transformations that can be monotonic,
# as their inverse would then allow point masses.
transformed_nonmonotonic <- function(dist, tf, a, stat, tail = "lower", dir = 0L) {
  out <- rep(NA_real_, vec_size(dist))
  undefined <- numeric(length(out))
  failed <- logical(length(out))
  valid <- !is.na(a)
  if (stat == "quantile") valid <- valid & a >= 0 & a <= 1

  # Everything that depends only on the distribution is computed once for each
  id <- vec_group_id(dist)
  dist <- dist[!duplicated(id)]
  dir <- vec_recycle(dir, length(id))
  groups <- split(which(valid), factor(id[valid], levels = seq_len(vec_size(dist))))
  lattice <- is_lattice(dist)
  for (i in which(lattice & lengths(groups) > 0L)) {
    k <- groups[[i]]
    points <- transformed_points(dist[i], tf)
    failed[k] <- is.null(points)
    if (is.null(points)) next
    undefined[k] <- points$undefined
    if (points$undefined <= 1e-4) {
      out[k] <- points_stat(points, a[k], stat, tail)
      failed[k] <- is.na(out[k])
    }
  }

  todo <- which(!lattice & lengths(groups) > 0L)
  # Limit how many distributions and pieces are held in memory at once
  for (i in split(todo, (seq_along(todo) - 1L) %/% 1000L)) {
    pieces <- transformed_pieces(dist[i], tf)
    k <- unlist(groups[i], use.names = FALSE)
    j <- rep(seq_along(i), lengths(groups[i]))
    undefined[k] <- ifelse(pieces$ok, pieces$undefined, 0)[j]
    failed[k] <- (!pieces$missing & (!pieces$ok | pieces$unresolved > pieces_tol))[j]
    use <- (pieces$ok & pieces$undefined <= 1e-4 & pieces$unresolved <= pieces_tol)[j]
    k <- k[use]
    j <- j[use]
    for (b in split(seq_along(k), cumsum(as.double(pieces$piece_n[j])) %/% 1e6)) {
      out[k[b]] <- switch(stat,
        cdf = pieces_cdf(pieces, j[b], a[k[b]], tail),
        mass = pieces_mass(pieces, j[b], a[k[b]]),
        density = pieces_density(pieces, j[b], a[k[b]]),
        quantile = pieces_quantile(pieces, j[b], a[k[b]], tail)
      )
    }
    failed[k] <- is.na(out[k])
  }
  invertible <- which(failed & dir != 0L)
  inverse <- any(has_point_mass(dist[unique(id[invertible])]))
  warn_transformed(stat, is.na(out), failed, undefined, inverse)
  out
}

# The distinct values `y` of `tf` for a distribution `dist` on the integers (in
# order), their masses, and the probability that `tf` is `undefined`. The points
# of an infinite support that aren't enumerated (see `lattice_points()`) can be
# below or above these values if `open`, with limits `lim`. `NULL` is returned if
# the points can't be enumerated.
transformed_points <- function(dist, tf) {
  x <- lattice_points(dist_elem(dist, 1L))
  if (is.null(x)) return(NULL)
  mass <- density(dist, x)[[1L]]
  if (anyNA(mass)) return(NULL)
  x <- x[mass > 0]
  mass <- mass[mass > 0]
  y <- as.double(suppressWarnings(tf(x)))
  undefined <- sum(mass[is.na(y)])
  mass <- mass[!is.na(y)]
  y <- y[!is.na(y)]
  if (!length(y)) return(list(undefined = 1))

  o <- order(y)
  y <- y[o]
  # Values within rounding error of each other are the same point. As in
  # `transformed_preimage()`, this is wide enough for most transformations.
  gap <- y[-1L] - y[-length(y)]
  same <- y[-1L] == y[-length(y)] |
    (is.finite(gap) & gap <= 1e-12 * pmax(abs(y[-1L]), abs(y[-length(y)])))
  group <- cumsum(c(TRUE, !same))
  mass <- as.vector(rowsum(mass[o], group)) / (1 - undefined)
  y <- y[!duplicated(group, fromLast = TRUE)]

  lim <- as.double(field(support(dist), "lim")[[1L]])
  lim <- suppressWarnings(as.double(tf(lim[is.infinite(lim)])))
  lim <- c(min(lim, y), max(lim, y))
  open <- c(!isTRUE(lim[1L] >= y[1L]), !isTRUE(lim[2L] <= y[length(y)]))
  list(y = y, mass = mass, undefined = undefined, open = open, lim = lim)
}

# A `stat` of `transformed_points()` at `a` (see `transformed_nonmonotonic()`)
points_stat <- function(points, a, stat, tail) {
  y <- points$y
  n <- length(y)
  lower <- cumsum(points$mass)
  upper <- rev(cumsum(rev(points$mass)))
  if (stat == "quantile") {
    # The smallest y with P(Y <= y) >= a, or P(Y > y) <= a for the upper tail
    if (tail == "lower") {
      k <- findInterval(a * (1 - 1e-12), lower, left.open = TRUE) + 1L
      p <- cbind(a, 1 - a)
    } else {
      k <- n - findInterval(a * (1 + 1e-12), rev(upper))
      p <- cbind(1 - a, a)
    }
    out <- y[pmin(pmax(k, 1L), n)]
    # Points beyond those enumerated are only quantiles for probabilities near 0
    # and 1. The limits of the support are the quantiles at 0 and 1.
    for (end in which(points$open)) {
      out[p[, end] < 1e-10] <- NA_real_
      out[p[, end] == 0] <- points$lim[end]
    }
    return(out)
  }
  tol <- 1e-12 * abs(a)
  tol[is.infinite(a)] <- 0
  k <- findInterval(a + tol, y)
  if (stat == "cdf") {
    return(if (tail == "lower") c(0, pmin(lower, 1))[k + 1L] else c(pmin(upper, 1), 0)[k + 1L])
  }
  at <- k > 0L & (y[pmax(k, 1L)] == a | abs(y[pmax(k, 1L)] - a) <= tol) %in% TRUE
  ifelse(at, points$mass[pmax(k, 1L)], 0)
}

# Warn that a `stat` is missing (`na`) since it couldn't be computed (`failed`) or
# g(X) is `undefined` with this probability, or that this was ignored. As for the
# moments (see `expect_warn()`), probabilities up to 1e-8 are ignored silently.
# The missing `inverse` can be why it couldn't be computed.
warn_transformed <- function(stat, na, failed, undefined, inverse = FALSE) {
  is_undefined <- na & undefined > 1e-4
  ignored <- !na & undefined > 1e-8
  failed <- failed & !is_undefined
  if (!any(failed | is_undefined | ignored)) return(invisible())
  signal_transformed(
    stat, any(failed), max(0, undefined[is_undefined]), max(0, undefined[ignored]), inverse
  )
}

signal_transformed <- function(stat, failed, undefined, ignored, inverse) {
  name <- c(cdf = "the cdf", mass = "the probability", density = "the density", quantile = "quantiles")[unique(stat)]
  name <- paste(name, collapse = " and ")
  prob <- function(p) format(p, digits = 2)
  msg <- c(
    if (failed) sprintf(
      if (inverse) {
        "Cannot compute %s of a transformation accurately without its inverse, returning `NA`."
      } else {
        "Cannot compute %s of a non-monotonic transformation accurately, returning `NA`."
      }, name
    ),
    if (undefined > 0) sprintf(
      "Returning `NA` for %s, as the transformation is undefined with probability %s.", name, prob(undefined)
    ),
    if (ignored > 0) sprintf(
      "Ignoring values with an undefined transformation for %s, which have probability %s.", name, prob(ignored)
    )
  )
  names(msg) <- c("", rep("!", length(msg) - 1L))
  rlang::warn(
    c(msg, i = if (inverse) {
      "Use the `inverse` argument of `dist_transformed()` for transformations of distributions with point masses."
    }, i = if (undefined > 0 || ignored > 0) {
      "Use `dist_truncated()` to limit the distribution to values with a defined transformation, before transforming it."
    }),
    class = "distributional_transformed",
    stat = stat, failed = failed, undefined = undefined, ignored = ignored, inverse = inverse
  )
}

# Combine the warnings of `warn_transformed()` from `expr` into one, as methods can
# call others many times (such as `hdr()`, for each distribution)
with_one_warning <- function(expr) {
  stat <- character()
  failed <- inverse <- FALSE
  undefined <- ignored <- 0
  out <- withCallingHandlers(expr, distributional_transformed = function(w) {
    stat <<- c(stat, w$stat)
    failed <<- failed || w$failed
    inverse <<- inverse || w$inverse
    undefined <<- max(undefined, w$undefined)
    ignored <<- max(ignored, w$ignored)
    tryInvokeRestart("muffleWarning")
  })
  if (length(stat)) signal_transformed(stat, failed, undefined, ignored, inverse)
  out
}

# Collapse directly nested transformations of distributions onto their innermost
# base distributions, whose quantiles don't need the inner transformation to be
# computed. `inv` can be omitted if it isn't needed.
collapse_transformed <- function(dist, tf, inv = NULL) {
  while (any(nested <- stats::family(dist) %in% "transformed")) {
    dist <- lapply(vec_seq_along(dist), function(i) dist[i])
    for (i in which(nested)) {
      inner <- dist_elem(dist[[i]], 1L)
      dist[[i]] <- inner[["dist"]]
      tf[[i]] <- compose_fns(tf[[i]], inner[["transform"]][[1L]])
      if (!is.null(inv)) inv[i] <- list(compose_inverse(inner[["inverse"]][[1L]], inv[[i]]))
    }
    dist <- vec_c(!!!dist)
  }
  list(dist = dist, transform = tf, inverse = inv)
}
