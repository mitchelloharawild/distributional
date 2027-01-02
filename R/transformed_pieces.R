# Probabilities, densities and quantiles of g(X) for a continuous X, where the
# transformation g isn't monotonic or has no inverse. Only g itself is needed.
#
# * `transformed_pieces()` splits X into pieces on which g is monotonic. These
#   depend only on g, so there is one search for them (`search_pieces()`) over the
#   range of all distributions. `pieces_of()` gives those for each distribution.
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
# this when it can solve for g. The places
# where it would be used are marked with TODO(symbolic).

# Results are `NA` if more than this probability is in parts of X where g can't
# be split into monotonic pieces
pieces_tol <- 1e-8

# Normal scores of the initial grid, which reaches far enough for the relative
# accuracy of very small tail probabilities
pieces_grid <- c(-37:-9, seq(-160, 160) / 20, 9:37)
# Fewer normal scores, for distributions where `pieces_steps()` points between these
# quantiles are enough. The closest are to notice a distribution that isn't
# continuous.
pieces_knots <- c(
  -37, -30, -24, -19, -15, -12, -10, seq(-16, 0) / 2, 0.01, 0.02, 0.03,
  seq(1, 16) / 2, 10, 12, 15, 19, 24, 30, 37
)
pieces_steps <- function(z) {
  far <- abs(z[-1L]) > 8 | abs(z[-length(z)]) > 8
  pmax(round(diff(z) / ifelse(far, 1, 0.05)), 1)
}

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

# Split the distributions `dist` into pieces on which `tf` is monotonic. This gives:
# * nodes `x` (in order) with values `y`, which are shared by all distributions
# * pieces from node `start` to node `end`, for distribution `piece_id` with
#   probability `mass`. Those of a distribution are `piece_n` consecutive pieces
#   from `piece_1`.
# * `undefined`, the probability that g is undefined
# * `unresolved`, the probability of cells (between neighbouring nodes) in which
#   g isn't monotonic. This limits the error of the c.d.f.
# * `ok`, which is `FALSE` if the quantiles of X are missing or repeated
transformed_pieces <- function(dist, tf) {
  pieces_of(search_pieces(dist, tf))
}

# The pieces only depend on g, so there is one search for them over the range of
# all of the distributions. The distributions are described by `pieces_grids()`.
search_pieces <- function(dist, tf) {
  g <- function(x) {
    y <- as.double(suppressWarnings(tf(x)))
    if (length(y) == length(x)) y else rep_len(y, length(x))
  }
  grid <- pieces_grids(dist)
  out <- c(list(dist = dist, g = g), grid[c("ok", "missing", "median", "narrow", "body", "lo", "hi")])
  out <- c(out, find_pieces(g, grid$x, grid$id, grid$id_narrow, grid$is_far))

  # The pieces that overlap the range of each distribution
  out$first <- findInterval(out$lo, out$x[out$to]) + 1L
  out$size <- pmax(findInterval(out$hi, out$x[out$from], left.open = TRUE) - out$first + 1L, 0L)
  out$size[!out$ok] <- 0L
  out$unresolved <- pieces_unresolved(out)
  # These are `NA`, and can have very many pieces
  out$size[out$unresolved > pieces_tol] <- 0L
  out
}

# The pieces of the distributions `i` from `search_pieces()`
pieces_of <- function(search, i = seq_along(search$ok)) {
  each <- c("ok", "missing", "median", "narrow", "lo", "hi", "unresolved")
  out <- c(
    list(dist = search$dist[i], n = length(i), body = search$body[, i, drop = FALSE]),
    search[c("g", "x", "y")], lapply(search[each], `[`, i)
  )
  size <- search$size[i]
  id <- rep(seq_along(i), size)
  k <- rep(search$first[i], size) + sequence(size) - 1L
  out$start <- search$from[k]
  out$end <- search$to[k]
  out$piece_id <- id
  out$piece_n <- size
  out$piece_1 <- cumsum(size) - size + 1L

  # The probability of being beyond each end, from the nearest tail. The outermost
  # pieces extend to the limits of X, unless g is undefined there.
  lower <- out$x[out$start]
  upper <- out$x[out$end]
  lower[lower <= out$lo[id]] <- -Inf
  upper[upper >= out$hi[id]] <- Inf
  p1 <- p2 <- numeric(length(id))
  j <- which(is.finite(lower))
  p1[j] <- pieces_tail(out, id[j], lower[j])
  j <- which(is.finite(upper))
  p2[j] <- pieces_tail(out, id[j], upper[j])
  out[c("lower", "upper", "p_lower", "p_upper")] <- list(lower, upper, p1, p2)
  out$mass <- pieces_between(out, id, lower, p1, upper, p2)
  out$undefined <- pmax(1 - sum_by(out$mass, id, out$n), 0)
  # (unknown for those that aren't resolved, which have no pieces)
  out$undefined[out$undefined < 1e-13 | out$unresolved > pieces_tol] <- 0
  out
}

# Sums of `v` for each `id` in 1 to `n`
sum_by <- function(v, id, n) {
  out <- numeric(n)
  if (length(id)) out[unique(id)] <- rowsum(v, id, reorder = FALSE)
  out
}

# The probability of cells in which g isn't monotonic, for each distribution
pieces_unresolved <- function(search) {
  n <- length(search$ok)
  a <- search$x[search$bad]
  b <- search$x[search$bad + 1L]
  first <- findInterval(search$lo, b) + 1L
  size <- pmax(findInterval(search$hi, a, left.open = TRUE) - first + 1L, 0L)
  size[!search$ok] <- 0L
  if (sum(as.double(size)) > 1e6) {
    # Too many to add, so use the probability of being beyond the nearest of these
    # cells to the median
    id <- which(size > 0L)
    median <- search$median[id]
    left <- findInterval(median, a, left.open = TRUE)
    right <- findInterval(median, b) + 1L
    p <- numeric(length(id))
    j <- which(left > 0L)
    p[j] <- pieces_tail(search, id[j], pmin(b[left[j]], median[j]))
    j <- which(right <= length(a))
    p[j] <- p[j] + pieces_tail(search, id[j], pmax(a[right[j]], median[j]))
    return(sum_by(p, id, n))
  }
  id <- rep(seq_len(n), size)
  k <- rep(first, size) + sequence(size) - 1L
  a <- a[k]
  b <- b[k]
  sum_by(pieces_between(
    search, id, a, pieces_tail(search, id, a), b, pieces_tail(search, id, b)
  ), id, n)
}

# The initial grid `x` over the range from `lo` to `hi` of each distribution. This is
# at least as fine as the quantiles of each distribution over evenly spaced normal
# scores, and is in separate parts `id` where the ranges don't overlap.
pieces_grids <- function(dist) {
  n <- vec_size(dist)
  lo <- hi <- median <- narrow <- rep(NA_real_, n)
  body <- matrix(NA_real_, 2L, n)
  ok <- logical(n)

  # Most distributions are smooth, so points between fewer quantiles are enough
  use <- seq_len(n)
  fine <- stats::family(dist) %in% c("convolved", "truncated", "wrap", "percentile", "remainder")
  # Limit how many quantiles are held in memory at once
  chunks <- split(use, list(fine[use], (seq_along(use) - 1L) %/% 1000L), drop = TRUE)
  nodes <- lapply(unname(chunks), function(i) {
    # Use the upper tail above the median
    z <- if (fine[i[1L]]) pieces_grid else pieces_knots
    q <- tryCatch(suppressWarnings(rbind(
      matrix(unlist(quantile(dist[i], stats::pnorm(z[z <= 0]))), ncol = length(i)),
      matrix(unlist(quantile(dist[i], stats::pnorm(-z[z > 0]), tail = "upper")), ncol = length(i))
    )), error = function(e) matrix(NA_real_, length(z), length(i)))
    centre <- q[abs(z) <= 4, , drop = FALSE]
    ok[i] <<- colSums(!is.finite(centre)) == 0 &
      colSums(centre[-1L, , drop = FALSE] <= centre[-nrow(centre), , drop = FALSE]) %in% 0
    median[i] <<- q[z == 0, ]
    # Cells narrower than this have a negligible probability
    narrow[i] <<- 1e-13 * (q[z == 0.5, ] - q[z == -0.5, ])
    body[, i] <<- q[c(which(z == -8), which(z == 8)), ]

    q[!is.finite(q)] <- NA
    q[, !ok[i]] <- NA
    lo[i] <<- suppressWarnings(apply(q, 2L, min, na.rm = TRUE))
    hi[i] <<- suppressWarnings(apply(q, 2L, max, na.rm = TRUE))
    a <- q[-length(z), , drop = FALSE]
    size <- rep(pieces_steps(z), length(i))
    width <- (q[-1L, , drop = FALSE] - a) / size
    use <- which(width > 0)
    size <- size[use]
    width <- rep(width[use], size)
    x <- rep(a[use], size) + (sequence(size) - 1) * width
    if (n == 1L) list(x = x, width = width) else thin_grid(x, width)
  })
  x <- unlist(lapply(nodes, `[[`, "x"))
  if (length(nodes) > 1L) x <- thin_grid(x, unlist(lapply(nodes, `[[`, "width")))$x

  # Join the ranges that overlap
  use <- which(ok)
  use <- use[order(lo[use])]
  furthest <- cummax(hi[use])
  new <- c(TRUE, lo[use][-1L] > furthest[-length(use)])[seq_along(use)]
  id <- cumsum(new)
  begin <- lo[use][new]
  x <- sort(unique(c(x, begin, furthest[c(new[-1L], TRUE)[seq_along(use)]])))
  body_lo <- sort(body[1L, use])
  body_hi <- sort(body[2L, use])
  list(
    x = x, id = findInterval(x, begin),
    # Whether no distribution is within 8 standard deviations
    is_far = function(a, b) findInterval(b, body_lo) <= findInterval(a, body_hi),
    id_narrow = as.vector(tapply(narrow[use], id, min)),
    ok = ok, missing = is.na(median), median = median, narrow = narrow, body = body, lo = lo, hi = hi
  )
}

# Remove points `x` that are close to others, relative to the `width` of the cells
# they are from. Widths are only compared with those of a similar size, so that the
# grid is fine enough for each distribution when they have different scales.
thin_grid <- function(x, width) {
  size <- 2^(floor(log2(width)) - 1)
  keep <- !duplicated(vctrs::vec_group_id(vctrs::new_data_frame(list(size = size, at = floor(x / size)))))
  list(x = x[keep], width = width[keep])
}

# Find pieces of g that are monotonic, from an initial grid `x` with parts `id` (in
# order). The pieces are from node `from` to node `to`, and the cells after the nodes
# `bad` aren't monotonic. There can be up to `max_nodes` for each in the initial grid.
# Cells between a and b are in the far tails of all distributions if `is_far(a, b)`.
find_pieces <- function(g, x, id, narrow, is_far, max_nodes = 60, max_rounds = 30L) {
  n <- length(narrow)
  max_nodes <- pmin(max_nodes * tabulate(id, n), 2e6)
  # `turn` marks turning points which have been located. `check` and `bad` are
  # for the cell after each node, if it needs to be checked and isn't monotonic.
  nodes <- list(x = x, id = id)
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

    # Only split cells in the far tails once, as they have a negligible probability
    if (round > 1L) {
      far <- split & is_far(nodes$x[cells], nodes$x[cells + 1L])
      nodes$bad[cells[far]] <- TRUE
      split <- split & !far
    }

    # Split these cells. If there are too many, use some of the space that is left
    # for the narrowest and `wait` with the others. The narrowest have the most
    # probability, or are for the distributions with the smallest scale.
    wait <- logical(length(cells))
    size <- tabulate(nodes$id, n)
    space <- (max_nodes - size) / length(at)
    if (round > 1L) space <- space / 2
    for (k in which(tabulate(nodes$id[cells[split]], n) > space)) {
      j <- which(split & nodes$id[cells] == k)
      wait[j[rank(width[j], ties.method = "first") > space[k]]] <- TRUE
    }
    # There is no more space when most of it has been used
    full <- split & (round == max_rounds | (wait & size[nodes$id[cells]] > 0.8 * max_nodes[nodes$id[cells]]))
    nodes$bad[cells[full]] <- TRUE
    split <- split & !full & !wait
    if (round == 1L) nodes$check <- nodes$id %in% nodes$id[cells[split]]
    nodes$check[cells[wait & !full]] <- TRUE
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

  list(x = x, y = y, from = start, to = end, bad = which(nodes$bad))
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
# `cell` it is in. Without `roots`, only the cell is found.
pieces_cross <- function(pieces, i, y, strict = FALSE, roots = TRUE) {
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
    cell[j] <- from
  }
  if (roots && length(j)) {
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
  }
  list(k = k, piece = piece, below1 = below1, below2 = below2, x = x, error = error, cell = cell)
}

# P(g(X) <= y) or P(g(X) > y), or P(g(X) < y) or P(g(X) >= y) if `strict`, given
# that g is defined
pieces_cdf <- function(pieces, i, y, tail = "lower", strict = FALSE) {
  cross <- pieces_cross(pieces, i, y, strict)
  pieces_sum(pieces, i, cross, cross$x, tail)
}

# The lowest and highest that `pieces_cdf()` can be, given the cells that the
# crossings are in. This is much faster, as the crossings aren't needed.
pieces_cdf_bounds <- function(pieces, i, y, tail = "lower") {
  cross <- pieces_cross(pieces, i, y, roots = FALSE)
  # The probability increases with the crossing if the start is included
  increasing <- cross$below1 == (tail == "lower")
  list(
    lower = pieces_sum(pieces, i, cross, pieces$x[cross$cell + !increasing], tail),
    upper = pieces_sum(pieces, i, cross, pieces$x[cross$cell + increasing], tail)
  )
}

# The probability of the parts of each piece on the side of y given by `tail`, when
# it is crossed at `x`
pieces_sum <- function(pieces, i, cross, x, tail) {
  piece <- cross$piece
  in1 <- cross$below1 == (tail == "lower")
  in2 <- cross$below2 == (tail == "lower")
  p <- ifelse(in1 & in2, pieces$mass[piece], 0)
  j <- which(!is.na(x))
  if (length(j)) {
    x <- x[j]
    id <- i[cross$k[j]]
    piece <- piece[j]
    p_x <- pieces_tail(pieces, id, x)
    p[j] <- ifelse(
      in1[j],
      pieces_between(pieces, id, pieces$lower[piece], pieces$p_lower[piece], x, p_x),
      pieces_between(pieces, id, x, p_x, pieces$upper[piece], pieces$p_upper[piece])
    )
  }
  pmin(sum_by(p, cross$k, length(i)) / (1 - pieces$undefined[i]), 1)
}

# Whether g(X) has a point mass at `y`, from a flat section of g in its range
pieces_has_mass <- function(pieces, i, y) {
  out <- logical(length(y))
  m <- length(pieces$x)
  flat <- which(pieces$y[-1L] == pieces$y[-m])
  if (!length(flat)) return(out)
  # Neighbouring flat cells with the same value are one section
  value <- pieces$y[flat]
  new <- c(TRUE, diff(flat) != 1L | value[-1L] != value[-length(value)])
  a <- pieces$x[flat[new]]
  b <- pieces$x[flat[c(new[-1L], TRUE)] + 1L]
  # (0 matches -0)
  value <- pieces$y[flat[new]] + 0
  o <- order(value)
  first <- findInterval(y, value[o], left.open = TRUE) + 1L
  size <- findInterval(y, value[o]) - first + 1L
  size[is.na(size)] <- 0L
  k <- rep(seq_along(y), size)
  section <- o[rep(first, size) + sequence(size) - 1L]
  a <- pmax(a[section], pieces$lo[i[k]])
  b <- pmin(b[section], pieces$hi[i[k]])
  j <- which(b - a > pieces$narrow[i[k]])
  id <- i[k[j]]
  mass <- pieces_between(
    pieces, id, a[j], pieces_tail(pieces, id, a[j]), b[j], pieces_tail(pieces, id, b[j])
  )
  out[k[j][mass > 0]] <- TRUE
  out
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
  change <- abs(pieces$y[cell + 1L] - pieces$y[cell])
  change[is.infinite(change)] <- 0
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
    pmin(pmax(0.05 * width, 1e-5 * abs(x)), 0.2 * pmax(below, above)) * ifelse(above > below, 1, -1),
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

  # Whether y is below the quantile. The bounds are usually enough to know this.
  is_below <- function(y, k) {
    out <- logical(length(y))
    for (up in unique(upper[k])) {
      j <- which(upper[k] == up)
      bounds <- pieces_cdf_bounds(pieces, i[k[j]], y[j], if (up) "upper" else "lower")
      p_j <- p[k[j]]
      lowest <- if (up) p_j - bounds$upper else bounds$lower - p_j
      highest <- if (up) p_j - bounds$lower else bounds$upper - p_j
      # (allowing for rounding error)
      out[j] <- highest < 0
      unsure <- j[highest >= -1e-14 * p_j - 1e-300 & lowest <= 1e-14 * p_j + 1e-300]
      out[unsure] <- excess(y[unsure], k[unsure]) < 0
    }
    out
  }

  # Find which values at the nodes the quantile is between by bisection
  node_y <- sort(unique(pieces$y))
  k <- seq_along(p)
  from <- rep(1L, length(p))
  to <- rep(length(node_y), length(p))
  # The quantile is at one of the ends
  to[!is_below(node_y[from], k)] <- 1L
  while (length(j <- which(to - from > 1L))) {
    mid <- (from[j] + to[j]) %/% 2L
    below <- is_below(node_y[mid], j)
    from[j[below]] <- mid[below]
    to[j[!below]] <- mid[!below]
  }
  f_from <- excess(node_y[from], k)
  f_to <- excess(node_y[to], k)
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
  if (!any(pieces$ok)) {
    unknown <- rep(NA_real_, pieces$n)
    return(list(lower = unknown, upper = unknown, closed = rep(list(c(FALSE, FALSE)), pieces$n)))
  }
  sup <- support(pieces$dist)
  lims <- lapply(field(sup, "lim"), function(l) if (length(l) == 2L) as.double(l) else c(NA_real_, NA_real_))
  key <- vec_group_id(vctrs::new_data_frame(list(
    a = vapply(lims, `[`, numeric(1L), 1L), b = vapply(lims, `[`, numeric(1L), 2L)
  )))
  closed <- field(sup, "closed")
  closed <- vapply(closed, function(x) if (length(x) == 2L) x else c(FALSE, FALSE), logical(2L))
  # The range of each distribution, without its far tails
  body_lo <- pmax(pieces$lo, pieces$body[1L, ])
  body_hi <- pmin(pieces$hi, pieces$body[2L, ])

  # An infinite support can have turning points that no distribution is near to
  further <- if (any(is.infinite(unlist(lims)))) search_further(pieces)

  near_ends <- range(pieces$x, 0) + c(-1, 1) * 2^20 * diff(range(pieces$x))
  value <- matrix(NA_real_, pieces$n, 2L)
  reached <- matrix(FALSE, pieces$n, 2L)
  for (k in unique(key[pieces$ok])) {
    i <- which(key == k & pieces$ok)
    lim <- lims[[i[1L]]]
    all_y <- pieces_limit(pieces$g, lim)
    nodes <- if (any(is.infinite(lim))) further else pieces
    inside <- which(nodes$x > max(lim[1L], -Inf, na.rm = TRUE) &
      nodes$x < min(lim[2L], Inf, na.rm = TRUE) & !is.na(nodes$y))
    x <- nodes$x[inside]
    for (end in 1:2) {
      s <- c(-1, 1)[end]
      y <- s * nodes$y[inside]
      y_lim <- s * all_y
      if (!length(y)) next
      largest <- max(y, y_lim, na.rm = TRUE)
      at <- x[y == largest]
      if (length(at) && is.finite(largest) && abs(largest) > 1e6 * abs(stats::median(y))) {
        # At a pole, g is much smaller at points which are very close
        near <- pieces$g(at[1L] + c(-1, 1) * 1e6 * min(pieces$narrow[i]))
        if (all(abs(near) < abs(largest) / 2, na.rm = TRUE)) largest <- Inf
      }
      value[i, end] <- s * largest
      if (is.infinite(largest)) next

      # If g isn't defined at the limits, it could keep increasing towards them. It
      # doesn't if searching much further has no larger value (such as for `sin()`).
      almost <- largest - 8 * .Machine$double.eps * abs(largest)
      if (anyNA(y_lim) && !any(y[x >= near_ends[1L] & x <= near_ends[2L]] >= almost)) {
        value[i, end] <- NA_real_
        next
      }
      in_tail <- length(at) > 0L && !any(largest <= y_lim, na.rm = TRUE)
      at_end <- in_tail && length(at) == 1L && at %in% range(x)
      # In the far tails, g could underflow to its limit
      extreme <- pieces$x[which(s * pieces$y >= almost & pieces$x > lim[1L] & pieces$x < lim[2L])]
      in_body <- findInterval(body_hi[i], extreme) > findInterval(body_lo[i], extreme, left.open = TRUE)
      if (at_end) value[i[!in_body], end] <- NA_real_
      reached[i, end] <- in_body | in_tail |
        colSums(closed[which(y_lim == largest), i, drop = FALSE]) > 0
    }
  }
  value[is.na(value[, 1L]) | is.na(value[, 2L]), ] <- NA_real_
  list(
    lower = value[, 1L], upper = value[, 2L], closed = Map(c, reached[, 1L], reached[, 2L])
  )
}

# The nodes of `pieces`, and those from searching further towards infinity at
# increasing distances
search_further <- function(pieces) {
  ends <- range(pieces$x)
  steps <- (ends[2L] - ends[1L]) * 2^seq(-4, 40, by = 0.5)
  x <- c(ends[1L] - steps, pieces$x, ends[2L] + steps)
  x <- sort(unique(x[is.finite(x)]))
  all_far <- function(a, b) rep(TRUE, length(a))
  find_pieces(pieces$g, x, rep(1L, length(x)), min(pieces$narrow, na.rm = TRUE), all_far)
}

# ------------------------------------------------------------------------------
# Transformations of distributions which aren't monotonic, or have no inverse
# ------------------------------------------------------------------------------

# The `stat` of distributions `dist` transformed by `tf`, at the values (or
# probabilities) `a` paired with them:
# * "cdf": P(g(X) <= a), or P(g(X) > a) for the upper `tail`
# * "mass": P(g(X) = a)
# * "density": the density of g(X) at a (the mass, for X on the integers). This is
#   `NA` for distributions with other point masses.
# * "quantile": the quantile of g(X) at the probability a
#
# The distributions are split by `point_mass_parts()` into their point masses, which are
# transformed directly, and other parts which use the pieces of g.
#
# As for the moments, these are given that g is defined if it is undefined with a
# probability of at most 1e-4, and are otherwise `NA`. They are also `NA` if they
# can't be computed accurately. There is one warning for all of these.
#
# The direction `dir` of `tf` is given for transformations that can be monotonic,
# as their inverse could then be used instead.
transformed_nonmonotonic <- function(dist, tf, a, stat, tail = "lower", dir = 0L) {
  out <- rep(NA_real_, vec_size(dist))
  # The pieces are found together for distributions with the same function
  if (inherits(tf, "paired_fn")) {
    dir <- vec_recycle(dir, length(out))
    id <- vec_group_id(vctrs::new_data_frame(stats::setNames(attr(tf, "k"), seq_along(attr(tf, "k")))))
    with_one_warning(for (i in split(seq_along(out), id)) {
      out[i] <- transformed_nonmonotonic(dist[i], fn_slice(tf, i[1L]), a[i], stat, tail, dir[i])
    })
    return(out)
  }
  valid <- !is.na(a)
  if (stat == "quantile") valid <- valid & a >= 0 & a <= 1

  # Everything that depends only on the distribution is computed once for each
  id <- as.vector(vec_group_id(dist))
  split <- point_mass_parts(dist[!duplicated(id)])
  parts <- transformed_parts(split, tf)
  use <- valid & parts$undefined[id] <= 1e-4
  if (stat == "density") use <- use & !parts$has_mass[id]
  k <- which(use)
  out[k] <- if (stat == "quantile") {
    parts_quantile(parts, id[k], a[k], tail)
  } else {
    parts_stat(parts, id[k], a[k], stat, tail)
  }
  # The limits of the support can be known from only some of the parts
  end <- if (stat == "quantile") k[is.na(out[k]) & a[k] %in% c(0, 1) & !split$whole[id[k]]]
  if (length(end)) {
    range <- transformed_range(split, tf)
    out[end] <- ifelse(a[end] == (tail == "upper"), range$lower[id[end]], range$upper[id[end]])
  }

  undefined <- ifelse(valid, parts$undefined[id], 0)
  failed <- valid & is.na(out) & !parts$missing[id]
  inverse <- any(failed & parts$has_mass[id] & dir != 0L)
  warn_transformed(stat, is.na(out), failed, undefined, inverse)
  out
}

# The parts of distributions from `point_mass_parts()` transformed by `tf`:
# * `points`, a list of the point masses of each distribution (or `NULL`)
# * `rest_stat()`, the statistics of the other parts, with probability `rest_p` in
#   distribution `rest_id`
# These probabilities are given that g is defined, and `undefined` is the probability
# that it isn't.
transformed_parts <- function(parts, tf) {
  n <- length(parts$n)
  y <- if (length(parts$x)) as.double(suppressWarnings(tf(parts$x))) else numeric()
  y <- rep_len(y, length(parts$x))
  lost <- is.na(y) & !is.na(parts$x)
  rest <- transformed_rest(parts$rest, tf)
  undefined <- sum_by(ifelse(lost, parts$p, 0), parts$id, n) + sum_by(parts$rest_p * rest$undefined, parts$rest_id, n)
  undefined[undefined < 1e-13] <- 0

  points <- vector("list", n)
  keep <- which(!lost)
  for (k in split(keep, parts$id[keep])) {
    i <- parts$id[k[1L]]
    points[[i]] <- collect_points(y[k], parts$p[k] / (1 - undefined[i]))
  }
  p <- parts$rest_p * (1 - rest$undefined) / (1 - undefined[parts$rest_id])
  use <- which(p > 0)
  list(
    points = points, has_mass = seq_len(n) %in% parts$id, undefined = undefined,
    rest_stat = rest$stat, rest_p = p, missing = seq_len(n) %in% parts$rest_id[rest$missing],
    rest_of = split(use, factor(parts$rest_id[use], seq_len(n)))
  )
}

# The distinct values `y` (in order) and their masses
collect_points <- function(y, mass) {
  if (anyNA(y)) return(list(y = NA_real_, mass = NA_real_, open = c(FALSE, FALSE)))
  o <- order(y)
  y <- y[o]
  # Values within rounding error of each other are the same point. As in
  # `transformed_preimage()`, this is wide enough for most transformations.
  gap <- y[-1L] - y[-length(y)]
  same <- y[-1L] == y[-length(y)] |
    (is.finite(gap) & gap <= 1e-12 * pmax(abs(y[-1L]), abs(y[-length(y)])))
  group <- cumsum(c(TRUE, !same))
  list(
    y = y[!duplicated(group, fromLast = TRUE)],
    mass = as.vector(rowsum(mass[o], group)), open = c(FALSE, FALSE)
  )
}

# The statistics of distributions without other point masses transformed by `tf`.
# `stat()` gives these for the distributions `i` at `a`, given that g is defined.
transformed_rest <- function(dist, tf) {
  n <- length(dist)
  lattice <- is_lattice(dist)
  undefined <- numeric(n)
  missing <- ok <- logical(n)
  points <- vector("list", n)
  for (i in which(lattice)) {
    x <- transformed_points(dist[i], tf)
    ok[i] <- !is.null(x)
    if (!ok[i]) next
    undefined[i] <- x$undefined
    points[[i]] <- x
  }

  other <- which(!lattice)
  chunks <- list()
  if (length(other)) {
    search <- search_pieces(dist[other], tf)
    # Limit how many pieces are held in memory at once
    chunks <- unname(split(seq_along(other), cumsum(as.double(search$size)) %/% 1e6))
    for (b in chunks) {
      pieces <- pieces_of(search, b)
      undefined[other[b]] <- ifelse(pieces$ok, pieces$undefined, 0)
      missing[other[b]] <- pieces$missing
      ok[other[b]] <- pieces$ok & pieces$unresolved <= pieces_tol
    }
  }

  stat <- function(i, a, stat, tail) {
    out <- rep(NA_real_, length(i))
    for (k in split(seq_along(i), i)) {
      j <- i[k[1L]]
      if (lattice[j] && ok[j]) out[k] <- points_stat(points[[j]], a[k], stat, tail)
    }
    for (b in chunks) {
      j <- match(i, other[b])
      k <- which(!is.na(j) & ok[i])
      if (!length(k)) next
      if (length(chunks) > 1L) pieces <- pieces_of(search, b)
      for (k in split(k, cumsum(as.double(pieces$piece_n[j[k]])) %/% 1e6)) {
        out[k] <- switch(stat,
          cdf = pieces_cdf(pieces, j[k], a[k], tail),
          mass = pieces_mass(pieces, j[k], a[k]),
          density = pieces_density(pieces, j[k], a[k]),
          quantile = pieces_quantile(pieces, j[k], a[k], tail)
        )
      }
    }
    out
  }
  list(undefined = undefined, missing = missing, stat = stat)
}

# The sum of a `stat` other than quantiles over the parts of the distributions `i`
parts_stat <- function(parts, i, a, stat, tail) {
  out <- numeric(length(i))
  for (k in split(seq_along(i), i)) {
    points <- parts$points[[i[k[1L]]]]
    if (!is.null(points)) out[k] <- points_stat(points, a[k], stat, tail)
  }
  r <- unlist(parts$rest_of[i], use.names = FALSE)
  if (!length(r)) return(out)
  k <- rep(seq_along(i), lengths(parts$rest_of)[i])
  out + sum_by(parts$rest_p[r] * parts$rest_stat(r, a[k], stat, tail), k, length(i))
}

parts_quantile <- function(parts, i, p, tail) {
  # The quantile is between the smallest and largest quantiles of the parts
  k <- rep(seq_along(i), lengths(parts$rest_of)[i])
  r <- as.integer(unlist(parts$rest_of[i], use.names = FALSE))
  q <- parts$rest_stat(r, p[k], "quantile", tail)
  for (j in split(seq_along(i), i)) {
    points <- parts$points[[i[j[1L]]]]
    if (is.null(points)) next
    points$mass <- points$mass / sum(points$mass)
    q <- c(q, points_stat(points, p[j], "quantile", tail))
    k <- c(k, j)
  }
  q <- split(q, factor(k, seq_along(i)))
  lo <- vapply(q, min, numeric(1L), USE.NAMES = FALSE)
  hi <- vapply(q, max, numeric(1L), USE.NAMES = FALSE)
  out <- if (tail == "lower") ifelse(p == 0, lo, hi) else ifelse(p == 0, hi, lo)
  todo <- which(p > 0 & p < 1 & lo < hi)

  # The quantiles that are at a point mass
  for (j in split(todo, i[todo])) {
    points <- parts$points[[i[j[1L]]]]
    if (is.null(points)) next
    at <- parts_stat(parts, rep(i[j[1L]], length(points$y)), points$y, "cdf", tail)
    if (anyNA(at)) next
    if (tail == "lower") {
      m <- findInterval(p[j] * (1 - 1e-12), cummax(at), left.open = TRUE) + 1L
      on <- m <= length(at) & c(at - points$mass, Inf)[m] < p[j]
    } else {
      m <- length(at) - findInterval(p[j] * (1 + 1e-12), rev(cummin(at))) + 1L
      on <- m <= length(at) & c(at + points$mass, -Inf)[m] > p[j]
    }
    out[j[on]] <- points$y[m[on]]
    todo <- setdiff(todo, j[on])
  }
  if (length(todo)) {
    out[todo] <- cdf_search(
      function(q, k) parts_stat(parts, i[todo[k]], q, "cdf", tail), lo[todo], hi[todo], p[todo], tail
    )
  }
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

  points <- collect_points(y, mass / (1 - undefined))
  y <- points$y

  lim <- as.double(field(support(dist), "lim")[[1L]])
  lim <- suppressWarnings(as.double(tf(lim[is.infinite(lim)])))
  lim <- c(min(lim, y), max(lim, y))
  open <- c(!isTRUE(lim[1L] >= y[1L]), !isTRUE(lim[2L] <= y[length(y)]))
  list(y = y, mass = points$mass, undefined = undefined, open = open, lim = lim)
}

# A `stat` of `transformed_points()` at `a` (see `transformed_nonmonotonic()`)
points_stat <- function(points, a, stat, tail) {
  if (anyNA(points$y)) return(rep(NA_real_, length(a)))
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
