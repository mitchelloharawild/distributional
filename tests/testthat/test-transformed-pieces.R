no_inverse <- function(...) stop("The inverse isn't needed")
transformed <- function(dist, transform) dist_transformed(dist, transform, no_inverse)

test_that("transformations are split into monotonic pieces", {
  pieces <- transformed_pieces(dist_normal(c(0, 1)), function(x) x^2)
  expect_equal(pieces$piece_n, c(2, 2))
  expect_equal(pieces$x[pieces$end[c(1, 3)]], c(0, 0))
  expect_equal(pieces$mass, c(0.5, 0.5, pnorm(0, 1), pnorm(0, 1, lower.tail = FALSE)))
  expect_equal(pieces$unresolved, c(0, 0))

  # Turning points that are closer together than the initial grid
  pieces <- transformed_pieces(dist_uniform(0, 1), function(x) sin(2 * pi * 500 * x))
  expect_equal(pieces$piece_n, 1001)
  expect_equal(pieces$unresolved, 0)
  # Which can't all be found
  expect_gt(transformed_pieces(dist_normal(), function(x) sin(5000 * x))$unresolved, 0.1)
  expect_gt(transformed_pieces(dist_cauchy(0, 1), sin)$unresolved, 1e-5)

  # The limits of where the transformation is defined
  pieces <- transformed_pieces(dist_normal(1:2), log)
  expect_equal(pieces$undefined, pnorm(0, 1:2))
})

test_that("find_roots() finds roots together", {
  f <- function(x, i) (x - i)^3
  a <- c(-10, 0, 2.5)
  b <- c(5, 2.5, 100)
  expect_equal(find_roots(f, a, b, f(a, 1:3), f(b, 1:3))$x, 1:3, tolerance = 1e-5)
})
