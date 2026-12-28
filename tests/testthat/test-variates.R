test_that("variate names belong to the vector of distributions", {
  mv <- dist_multivariate_normal(list(c(1, 2), c(3, 4)), list(diag(2)))
  mt <- dist_multivariate_t(df = 3, list(c(5, 6)), list(diag(2)))
  variates(mv) <- c("a", "b")
  expect_identical(variates(mv), c("a", "b"))
  expect_identical(colnames(mean(mv)), c("a", "b"))

  # Mixed families and missing distributions
  x <- c(mv, mt, NA)
  expect_identical(variates(x), c("a", "b"))
  expect_identical(colnames(mean(x)), c("a", "b"))
  expect_equal(mean(x)[3, ], c(a = 5, b = 6))
  expect_equal(mean(x)[4, ], c(a = NA_real_, b = NA_real_))
  variates(x) <- c("p", "q")
  expect_identical(variates(x), c("p", "q"))
  expect_identical(colnames(mean(x)), c("p", "q"))
  expect_identical(colnames(generate(x[1:3], 2)[[3]]), c("p", "q"))
  variates(x) <- NULL
  expect_null(variates(x))
  expect_null(colnames(mean(x)))

  # Setting names on a vector with several families or missing values
  y <- c(mt, dist_missing(1), mv)
  variates(y) <- c("u", "v")
  expect_identical(variates(y), c("u", "v"))

  # new_dist() keeps names, even without parameters
  expect_identical(variates(new_dist(dimnames = c("x", "y"))), c("x", "y"))
})

test_that("c() keeps the variate names of the inputs which have them", {
  mv <- dist_multivariate_normal(list(c(1, 2)), list(diag(2)))
  variates(mv) <- c("a", "b")
  mt <- dist_multivariate_t(df = 3, list(c(5, 6)), list(diag(2)))

  expect_identical(variates(c(mv, dist_missing(1))), c("a", "b"))
  expect_identical(variates(c(dist_missing(1), mv)), c("a", "b"))
  expect_identical(variates(c(mv, NA)), c("a", "b"))
  expect_identical(variates(c(mt, mv, mt)), c("a", "b"))
  expect_identical(variates(c(mv, mv)), c("a", "b"))
  expect_null(variates(c(mt, mt)))
  expect_identical(variates(vctrs::vec_c(mt, mv, NA)), c("a", "b"))

  # Different names can't be combined
  mt2 <- mt
  variates(mt2) <- c("p", "q")
  expect_error(c(mv, mt2), "different variate names")
  expect_error(vctrs::vec_c(mv, mt2), "different variate names")
})

test_that("vector operations keep variate names", {
  mv <- dist_multivariate_normal(list(c(1, 2), c(3, 4)), list(diag(2)))
  mt <- dist_multivariate_t(df = 3, list(c(5, 6)), list(diag(2)))
  x <- c(mv, NA, mt)
  variates(x) <- c("a", "b")
  ab <- c("a", "b")

  # Subsetting
  expect_identical(variates(x[2]), ab)
  expect_identical(variates(x[c(1, 4)]), ab)
  expect_identical(variates(x[NA]), ab)
  expect_identical(variates(x[0]), ab)
  expect_identical(variates(x[[1]]), ab)
  expect_identical(variates(vctrs::vec_slice(x, 2:3)), ab)
  expect_identical(variates(rep(x, 2)), ab)
  expect_identical(variates(unique(c(x, x))), ab)
  expect_identical(lapply(unname(split(x, c(1, 2, 1, 2))), variates), list(ab, ab))

  # Replacing elements keeps the names of the vector
  y <- x
  y[3] <- mt
  expect_identical(variates(y), ab)
  expect_equal(mean(y)[3, ], c(a = 5, b = 6))

  # Binding data frames
  df1 <- data.frame(id = 1:4)
  df1$d <- x
  df2 <- data.frame(id = 5L)
  df2$d <- dist_missing(1)
  expect_identical(variates(vctrs::vec_rbind(df1, df2)$d), ab)
  expect_identical(variates(vctrs::vec_rbind(df2, df1)$d), ab)

  # Serialisation
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f))
  saveRDS(x, f)
  expect_identical(variates(readRDS(f)), ab)
})

test_that("mixtures of named distributions keep their common names", {
  mv <- dist_multivariate_normal(list(c(1, 2)), list(diag(2)))
  variates(mv) <- c("a", "b")
  m <- dist_mixture(mv, mv, weights = c(0.5, 0.5))
  expect_identical(variates(m), c("a", "b"))
  expect_equal(mean(m), matrix(c(1, 2), 1, dimnames = list(NULL, c("a", "b"))))

  # Components with different names give a mixture without names
  mv2 <- mv
  variates(mv2) <- c("p", "q")
  m2 <- dist_mixture(mv, mv2, weights = c(0.5, 0.5))
  expect_null(variates(m2))
  expect_equal(mean(m2), matrix(c(1, 2), 1))
})

test_that("variate names are part of the equality of distributions", {
  mv <- dist_multivariate_normal(list(c(1, 2)), list(diag(2)))
  named <- mv
  variates(named) <- c("a", "b")
  expect_true(named == named)
  expect_false(named == mv)
  expect_false(isTRUE(all.equal(named, mv)))
})

test_that("dimnames() is a deprecated alias of variates()", {
  x <- c(dist_multivariate_normal(list(c(1, 2)), list(diag(2))), NA)
  lifecycle::expect_deprecated(dimnames(x) <- c("a", "b"))
  expect_identical(variates(x), c("a", "b"))
  lifecycle::expect_deprecated(expect_identical(dimnames(x), c("a", "b")))
})

test_that("variate names are part of the type of distributions", {
  mv <- dist_multivariate_normal(list(c(1, 2)), list(diag(2)))
  named <- mv
  variates(named) <- c("a", "b")

  # As in 0.9.0, the type includes the variate names
  expect_error(vctrs::vec_assert(named, new_dist()), class = "vctrs_error_assert_ptype")
  expect_error(vctrs::vec_assert(mv, new_dist(dimnames = "a")), class = "vctrs_error_assert_ptype")
  expect_silent(vctrs::vec_assert(named, new_dist(dimnames = c("a", "b"))))
  expect_false(vctrs::vec_is(named, new_dist()))
  expect_silent(assert_distribution(named))
  expect_error(assert_distribution(1), class = "vctrs_error_assert_ptype")
  expect_identical(vctrs::vec_ptype_abbr(named), "dist")
  expect_identical(vctrs::vec_ptype_full(named), "distribution")

  # The prototype keeps the names, which the common type takes
  expect_identical(variates(vctrs::vec_ptype(named)), c("a", "b"))
  expect_identical(variates(vctrs::vec_ptype_common(named, new_dist())), c("a", "b"))
  expect_identical(variates(vctrs::vec_ptype_common(dist_normal(), named)), c("a", "b"))
  expect_identical(variates(vctrs::vec_c(dist_normal(), named)), c("a", "b"))
  expect_identical(variates(vctrs::vec_slice(named, 0L)), c("a", "b"))
  expect_identical(
    variates(vctrs::vec_rbind(data.frame(x = named), data.frame(x = mv))$x),
    c("a", "b")
  )

  # Different names still can't be combined
  other <- mv
  variates(other) <- c("x", "y")
  expect_error(vctrs::vec_ptype_common(named, other), "different variate names")
  expect_error(vctrs::vec_c(named, other), "different variate names")
  expect_error(c(named, other), "different variate names")
})

test_that("arithmetic keeps the variate names", {
  d <- dist_normal(1:2)
  variates(d) <- "y"
  expect_identical(variates(d + 1), "y")
  expect_identical(variates(1 + d), "y")
  expect_identical(variates(d * c(1, 2)), "y")
  expect_identical(variates(-d), "y")
  expect_identical(variates(exp(d)), "y")
  expect_identical(variates(d + d), "y")
  expect_identical(variates(dist_normal() + d), "y")
  expect_identical(variates(c(d, dist_poisson(2), NA) * 2), "y")
  expect_identical(variates(sum(d)), "y")

  s <- dist_sample(list(cbind(a = 1:3, b = 4:6)))
  variates(s) <- c("a", "b")
  expect_identical(variates(s * 2), c("a", "b"))
  expect_equal(mean(s * 2), matrix(c(4, 10), 1, dimnames = list(NULL, c("a", "b"))))

  # Comparisons give events, which don't have the variate names
  expect_null(variates(d > 1))
})

test_that("parameters() aren't named after the variates", {
  d <- dist_sample(list(1:3, 4:6))
  variates(d) <- "Beer"
  expect_named(parameters(d), "x")
  n <- dist_normal(1:2)
  variates(n) <- "y"
  expect_named(parameters(n), c("mu", "sigma"))
})

test_that("moments of empty named distributions have a column per variate", {
  m <- dist_multivariate_normal(list(c(1, 2)), list(diag(2)))
  variates(m) <- c("a", "b")
  empty <- matrix(double(), 0L, 2L, dimnames = list(NULL, c("a", "b")))
  expect_identical(mean(m[0]), empty)
  expect_identical(variance(m[0]), empty)
  expect_identical(median(m[0]), empty)
  expect_identical(quantile(m[0], 0.5), empty)
  expect_identical(covariance(m[0]), list())
  missing <- matrix(NA_real_, 2L, 2L, dimnames = list(NULL, c("a", "b")))
  expect_identical(mean(m[c(NA, NA)]), missing)
  # Shaped as for distributions that aren't missing
  expect_identical(dim(mean(m)), c(1L, 2L))
})

test_that("combining empty named distributions keeps the variate names", {
  z <- dist_normal(1:2, 1)
  variates(z) <- "y"
  expect_identical(variates(vctrs::vec_c(z[0], z[0])), "y")
  expect_identical(variates(c(z[0], z[0])), "y")
  expect_identical(variates(vctrs::vec_slice(z, integer())), "y")
  df <- data.frame(d = z[0])
  expect_identical(variates(vctrs::vec_rbind(df, df)$d), "y")
  expect_silent(vctrs::vec_assert(z[0], z))
})

test_that("the number of variates is length(variates(x))", {
  sigma <- diag(2)
  dimnames(sigma) <- list(c("a", "b"), c("a", "b"))
  expect_length(variates(dist_multivariate_normal(list(1:2), list(sigma))), 2L)
  # Unnamed multivariate distributions have no variate names
  expect_length(variates(dist_multivariate_normal(list(1:2), list(diag(2)))), 0L)
  expect_false("n_variates" %in% getNamespaceExports("distributional"))
})

test_that("n_variates() gives the number of variates of each distribution", {
  x <- c(
    dist_normal(),
    dist_multivariate_normal(list(1:2), list(diag(2))),
    NA,
    dist_sample(list(cbind(1:3, 4:6, 7:9))),
    dist_truncated(dist_normal(), 0),
    dist_mixture(dist_normal(), dist_normal(1), weights = c(0.5, 0.5))
  )
  expect_identical(n_variates(x), c(1L, 2L, NA, 3L, 1L, 1L))
  expect_identical(n_variates(x[0]), integer())
  # dim() isn't the number of variates
  expect_null(dim(x))
})
