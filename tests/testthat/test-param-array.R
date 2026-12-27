test_that("as_param_array() takes scalars as vectors or lists", {
  expect_identical(as_param_array(c(1, 2), 0), c(1, 2))
  expect_identical(as_param_array(c(a = 1, b = 2), 0), c(1, 2))
  expect_identical(as_param_array(list(1, 2L), 0), c(1, 2))
  expect_identical(as_param_array(1:2, 0, ptype = double()), c(1, 2))
  # Any vector type is kept
  d <- as.Date("2020-01-01")
  expect_identical(as_param_array(list(d, d + 1), 0), c(d, d + 1))
  expect_identical(as_param_array(factor("a"), 0), factor("a"))
  expect_identical(as_param_array(list(), 0), logical())
  expect_error(as_param_array(list(1, c(1, 2)), 0), "size 1")
  expect_error(as_param_array(matrix(1:4, 2), 0), "must be a vector")
  expect_error(as_param_array(1.5, 0, ptype = integer()), "lose|loss")
})

test_that("as_param_array() takes vectors as a vector, matrix or list", {
  # One distribution
  expect_identical(as_param_array(c(1, 2), 1), matrix(c(1, 2), 1))
  expect_identical(as_param_array(1, 1), matrix(1, 1))
  # n distributions along the first dimension
  m <- matrix(1:6, 3)
  expect_identical(as_param_array(m, 1), m)
  expect_identical(as_param_array(list(c(1, 4), c(2, 5), c(3, 6)), 1), matrix(c(1, 2, 3, 4, 5, 6), 3))
  # Scalars are vectors of length 1
  expect_identical(as_param_array(list(1, 2), 1), matrix(c(1, 2), 2))
  expect_error(as_param_array(array(1:8, c(2, 2, 2)), 1), "3 dimensions")
  expect_error(as_param_array(list(c(1, 2), diag(2)), 1), "must each be a vector")
})

test_that("as_param_array() takes matrices as a matrix, array or list", {
  s <- matrix(c(2, 1, 1, 3), 2)
  expect_identical(as_param_array(s, 2), array(s, c(1, 2, 2)))
  a <- as_param_array(list(diag(2), s), 2)
  expect_identical(dim(a), c(2L, 2L, 2L))
  expect_identical(a[1, , ], diag(2))
  expect_identical(a[2, , ], s)
  expect_identical(as_param_array(a, 2), a)
  # Non-square matrices
  r <- as_param_array(list(matrix(1:6, 3), matrix(7:12, 3)), 2)
  expect_identical(dim(r), c(2L, 3L, 2L))
  expect_identical(r[2, , ], matrix(7:12, 3))
  # A scalar is a 1 x 1 matrix
  expect_identical(as_param_array(1, 2), array(1, c(1, 1, 1)))
  expect_identical(as_param_array(list(1, 2), 2), array(c(1, 2), c(2, 1, 1)))
  expect_error(as_param_array(c(1, 2), 2), "1 dimension")
  expect_error(as_param_array(list(c(1, 2)), 2), "must each be a matrix")
})

test_that("as_param_array() doesn't take data frames", {
  expect_error(as_param_array(data.frame(a = 1:2, b = c(1.5, 2)), 1), "can't be a data frame")
  expect_error(as_param_array(data.frame(a = 1), 0), "can't be a data frame")
})

test_that("as_param_array() keeps the variate names", {
  expect_identical(
    as_param_array(c(a = 1, b = 2), 1),
    matrix(c(1, 2), 1, dimnames = list(NULL, c("a", "b")))
  )
  expect_identical(
    dimnames(as_param_array(matrix(1:4, 2, dimnames = list(c("x", "y"), c("a", "b"))), 1)),
    list(NULL, c("a", "b"))
  )
  # From any element of a list, which must agree
  expect_identical(
    dimnames(as_param_array(list(c(1, 2), c(a = 1, b = 2)), 1)),
    list(NULL, c("a", "b"))
  )
  expect_error(as_param_array(list(c(a = 1, b = 2), c(b = 1, c = 2)), 1), "same names")
  v <- c("a", "b")
  s <- matrix(c(2, 1, 1, 3), 2, dimnames = list(v, v))
  expect_identical(dimnames(as_param_array(list(diag(2), s), 2)), list(NULL, v, v))
  expect_identical(dimnames(as_param_array(s, 2)), list(NULL, v, v))
  # Names of the distributions are dropped
  expect_null(dimnames(as_param_array(list(a = c(1, 2), b = c(3, 4)), 1)))
})

test_that("as_param_array() casts to a common type", {
  expect_type(as_param_array(list(1:2, c(1.5, 2)), 1), "double")
  expect_type(as_param_array(list(c(TRUE, FALSE)), 1), "logical")
  expect_type(as_param_array(list(c("a", "b")), 1), "character")
  expect_type(as_param_array(list(1:2), 1, ptype = double()), "double")
  expect_error(as_param_array(list(c(1, 2), c("a", "b")), 1), "combine")
  expect_error(as_param_array(list(c(1.5, 2)), 1, ptype = integer()), "loss")
  # Only atomic types can be held in arrays
  expect_error(as_param_array(list(factor(c("a", "b"))), 1), "logical, integer")
  expect_error(as_param_array(as.Date("2020-01-01"), 1), "logical, integer")
  expect_error(as_param_array(list(list(1, 2)), 1), "logical, integer")
})

test_that("as_param_array() handles empty, NULL and NA elements", {
  expect_identical(dim(as_param_array(list(), 1)), c(0L, 0L))
  expect_identical(dim(as_param_array(list(), 2)), c(0L, 0L, 0L))
  expect_type(as_param_array(list(), 1, ptype = double()), "double")
  # Length 0 elements have 0 variates
  expect_identical(as_param_array(list(double(), double()), 1), matrix(double(), 2, 0))
  expect_error(as_param_array(list(c(1, 2), NULL), 1), "Element 2 is `NULL`")
  expect_error(as_param_array(NULL, 1), "must not be `NULL`")
  # NA is a missing distribution, filled with NA
  expect_identical(as_param_array(list(c(1, 2), NA), 1), matrix(c(1, NA, 2, NA), 2))
  expect_identical(as_param_array(list(NA, diag(2)), 2)[1, , ], matrix(NA_real_, 2, 2))
  # unless the shape has size 1, where it's a value
  expect_identical(as_param_array(list(1, NA), 1), matrix(c(1, NA), 2))
})

test_that("as_param_array() errors or lists ragged elements", {
  expect_error(as_param_array(list(c(1, 2), c(1, 2, 3)), 1), "same shape")
  expect_error(as_param_array(list(diag(2), diag(3)), 2), "Element 2 is 3 x 3")
  expect_identical(
    as_param_array(list(1:2, c(a = 1.5, b = 2, c = 3)), 1, ragged = "list"),
    list(c(1, 2), c(a = 1.5, b = 2, c = 3))
  )
  # Missing distributions are NULL in a list
  expect_identical(
    as_param_array(list(c(1, 2), c(1, 2, 3), NA), 1, ragged = "list"),
    list(c(1, 2), c(1, 2, 3), NULL)
  )
  expect_identical(as_param_array(list(c(1, 2), NA), 1, ragged = "list"), list(c(1, 2), NULL))
  # Regular lists are arrays
  expect_identical(as_param_array(list(1:2, 3:4), 1, ragged = "list"), matrix(c(1L, 3L, 2L, 4L), 2))
})

test_that("as_param_array() names the argument in errors", {
  f <- function(mu) as_param_array(mu, 1)
  expect_error(f(array(1:8, c(2, 2, 2))), "`mu`")
  expect_error(f(list(c(1, 2), c(1, 2, 3))), "`mu`")
  expect_error(f(list(c(1, 2), c("a", "b"))), "mu\\[\\[2\\]\\]")
})
