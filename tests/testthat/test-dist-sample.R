test_that("Emperical/sample distribution", {
  x <- generate(dist_normal(0, 1), 100)
  dist <- dist_sample(x)

  expect_equal(format(dist), "sample[100]")

  # quantiles
  expect_equal(quantile(dist, 0.6), unname(quantile(x[[1]], 0.6)))
  expect_equal(quantile(dist, 0.24), unname(quantile(x[[1]], 0.24)))

  # pdf

  # cdf

  # F(Finv(a)) ~= a

  # stats
  expect_equal(mean(dist), mean(x[[1]]))
  expect_equal(median(dist), median(x[[1]]))
  expect_equal(median(dist[[1]]), median(x[[1]]))
  expect_equal(variance(dist), var(x[[1]]))

  # transform
  expect_equal(
    dist,
    dist + 1 - 1
  )
})

test_that("CDF of degenerate dist_sample() is correct", {
  expect_equal(cdf(dist_sample(list(2)), 2)[[1]], 1)
})

test_that("dist_sample() methods are vectorised over samples of different lengths", {
  set.seed(1)
  xs <- list(rnorm(10), rnorm(25, 2), rnorm(40, 5))
  dist <- dist_sample(xs)

  expect_equal(format(dist), c("sample[10]", "sample[25]", "sample[40]"))
  expect_equal(mean(dist), vapply(xs, mean, numeric(1L)))
  expect_equal(median(dist), vapply(xs, median, numeric(1L)))
  expect_equal(variance(dist), vapply(xs, var, numeric(1L)))

  # Broadcast and paired quantiles, with `type` passed to stats::quantile()
  expect_equal(quantile(dist, 0.3), vapply(xs, quantile, numeric(1L), probs = 0.3, names = FALSE))
  expect_equal(
    quantile(dist, 0.3, type = 6),
    vapply(xs, quantile, numeric(1L), probs = 0.3, type = 6, names = FALSE)
  )
  expect_equal(
    quantile(dist, c(0.1, 0.5, 0.9), type = 1)[[3]],
    quantile(xs[[3]], c(0.1, 0.5, 0.9), type = 1, names = FALSE)
  )

  # cdf
  expect_equal(cdf(dist, 1), vapply(xs, function(x) mean(x <= 1), numeric(1L)))
  expect_equal(
    cdf(dist, 1, tail = "upper"),
    vapply(xs, function(x) mean(x > 1), numeric(1L))
  )
  expect_equal(
    cdf(dist, list(q = c(0, 2, 5)))[[1]],
    c(mean(xs[[1]] <= 0), mean(xs[[2]] <= 2), mean(xs[[3]] <= 5))
  )

  # density
  expect_equal(
    density(dist, 0.5),
    vapply(xs, function(x) density(x, from = 0.5, to = 0.5, n = 1)$y, numeric(1L))
  )

  # support
  expect_equal(
    vctrs::field(support(dist), "lim"),
    lapply(xs, range)
  )

  # generate draws from the right sample, in the same random stream as a loop
  set.seed(2)
  g <- generate(dist, list(c(3L, 5L, 2L)))
  expect_equal(lengths(g), c(3L, 5L, 2L))
  set.seed(2)
  expect_equal(g, lapply(seq_along(xs), function(i) xs[[i]][sample.int(length(xs[[i]]), c(3L, 5L, 2L)[i], replace = TRUE)]))

  # transformations
  expect_equal(mean(dist + 1:3), mean(dist) + 1:3)
  expect_equal(mean(exp(dist)), vapply(xs, function(x) mean(exp(x)), numeric(1L)))
})

test_that("multivariate dist_sample() methods are vectorised", {
  set.seed(1)
  xs <- list(cbind(rnorm(10), rnorm(10, 5)), cbind(rnorm(30, 1), rnorm(30, 6)))
  dist <- dist_sample(xs)

  expect_equal(format(dist), c("sample[10]", "sample[30]"))
  expect_equal(mean(dist), rbind(colMeans(xs[[1]]), colMeans(xs[[2]])))
  expect_equal(median(dist), rbind(apply(xs[[1]], 2, median), apply(xs[[2]], 2, median)))
  expect_equal(covariance(dist), lapply(xs, cov))
  expect_equal(variance(dist), rbind(diag(cov(xs[[1]])), diag(cov(xs[[2]]))))
  expect_equal(
    quantile(dist, 0.5),
    rbind(apply(xs[[1]], 2, quantile, 0.5, names = FALSE), apply(xs[[2]], 2, quantile, 0.5, names = FALSE))
  )
  expect_equal(
    cdf(dist, list(q = rbind(c(0, 5), c(1, 6))))[[1]],
    c(mean(colSums(t(xs[[1]]) <= c(0, 5)) == 2), mean(colSums(t(xs[[2]]) <= c(1, 6)) == 2))
  )
  expect_equal(
    cdf(dist, matrix(c(0, 5), nrow = 1)),
    c(mean(colSums(t(xs[[1]]) <= c(0, 5)) == 2), mean(colSums(t(xs[[2]]) <= c(0, 5)) == 2))
  )

  g <- generate(dist, list(c(4L, 7L)))
  expect_equal(vapply(g, nrow, integer(1L)), c(4L, 7L))
  expect_equal(vapply(g, ncol, integer(1L)), c(2L, 2L))
})

test_that("dist_sample() takes a vector, matrix, array or list", {
  # A vector is one sample
  expect_identical(format(dist_sample(c(1, 2, 3))), "sample[3]")
  expect_identical(dist_sample(c(1, 2, 3)), dist_sample(list(c(1, 2, 3))))
  # A matrix is a sample of each row
  m <- matrix(1:6, 2)
  expect_identical(dist_sample(m), dist_sample(list(c(1L, 3L, 5L), c(2L, 4L, 6L))))
  expect_equal(mean(dist_sample(m)), c(3, 4))
  # An n x m x k array is a multivariate sample of each slice
  a <- array(as.double(1:24), c(2, 4, 3), dimnames = list(NULL, NULL, c("x", "y", "z")))
  d <- dist_sample(a)
  expect_identical(variates(d), c("x", "y", "z"))
  expect_identical(d, dist_sample(list(a[1, , ], a[2, , ])))
  expect_equal(unname(mean(d)), unname(rbind(colMeans(a[1, , ]), colMeans(a[2, , ]))))
  expect_equal(unname(covariance(d)[[2]]), unname(cov(a[2, , ])))
  # A common type
  expect_equal(mean(dist_sample(list(1:3, c(1.5, 2)))), c(2, 1.75))
  # Empty and missing samples
  expect_length(dist_sample(list()), 0L)
  expect_identical(is.na(dist_sample(list(1:3, NA))), c(FALSE, TRUE))
  expect_error(dist_sample(list(1:3, NULL)), "NULL")
  expect_error(dist_sample(list(factor("a"))), "logical, integer")
  expect_error(dist_sample(array(1, c(1, 1, 1, 1))), "4 dimensions")
})

test_that("arithmetic on dist_sample() keeps the shape of the samples", {
  xs <- list(c(1, 2, 3), c(4, 5), c(6, 7, 8, 9))
  d <- dist_sample(xs)
  expect_equal(mean(d * 2 + 1:3), vapply(xs, mean, numeric(1L)) * 2 + 1:3)
  expect_equal(mean(-d), -vapply(xs, mean, numeric(1L)))
  expect_equal(format(exp(d)), c("sample[3]", "sample[2]", "sample[4]"))
  mv <- dist_sample(list(cbind(a = 1:3, b = 4:6)))
  expect_equal(mean(-mv), matrix(c(-2, -5), 1, dimnames = list(NULL, c("a", "b"))))
  expect_equal(unname(mean(sqrt(mv))), matrix(c(mean(sqrt(1:3)), mean(sqrt(4:6))), 1))
})

test_that("cdf() of multivariate samples is of all variates", {
  d <- dist_sample(list(cbind(c(1, 5, 2, 8, 3), c(2, 3, 5, 7, 11))))
  # Only the 1st draw has both variates below, and the 3rd and 5th have one
  expect_equal(cdf(d, cbind(3, 4)), 1 / 5)
  expect_equal(cdf(d, cbind(3, 4), tail = "upper"), 4 / 5)
  expect_equal(cdf(d, quantile(d, 0.5, type = 1, kind = "equicoordinate")), 3 / 5)
})

test_that("Arithmetic and maths of dist_sample() pair the values with distributions", {
  x <- matrix(c(1, 4, 9, 16, 25, 36), 2)
  y <- c(a = 10, b = 20)

  expect_equal(dist_sample(x) - y, dist_sample(rbind(x[1, ] - 10, x[2, ] - 20)))
  expect_equal(y / dist_sample(x), dist_sample(rbind(10 / x[1, ], 20 / x[2, ])))
  expect_equal(y + dist_sample(list(1:3)), dist_sample(rbind(11:13, 21:23)))
  expect_equal(dist_sample(x) * dist_sample(list(1:3)), dist_sample(rbind(x[1, ] * 1:3, x[2, ] * 1:3)))
  expect_equal(sqrt(dist_sample(x)), dist_sample(sqrt(x)))
  expect_equal(log(dist_sample(x), base = 2), dist_sample(log2(x)))

  # Samples of different sizes in the same vector
  expect_equal(dist_sample(list(1:3, 1:2)) + y, dist_sample(list(11:13, 21:22)))
})

test_that("Arithmetic of multivariate dist_sample()", {
  x <- array(as.numeric(1:12), c(2, 3, 2))
  dist <- dist_sample(x)

  expect_equal(dist * c(10, 100), dist_sample(x * c(10, 100)))
  expect_equal(dist + dist, dist_sample(2 * x))
  expect_equal(exp(dist), dist_sample(exp(x)))

  # Univariate draws are used for every variate
  z <- matrix(as.numeric(1:6), 2)
  expected <- dist_sample(array(c(x[, , 1] - z, x[, , 2] - z), dim(x)))
  expect_equal(dist - dist_sample(z), expected)
  expect_equal(dist_sample(z) - dist, -expected)
})

test_that("Arithmetic of dist_sample() recycles draws and variates of size 1", {
  x <- matrix(as.numeric(1:6), 3)

  # One draw is a constant
  expect_equal(dist_sample(list(1:4)) + dist_sample(list(10)), dist_sample(list(11:14)))
  expect_equal(dist_sample(list(10)) - dist_sample(list(1:4)), dist_sample(list(9:6)))
  expect_equal(
    dist_sample(list(x)) * dist_sample(list(matrix(c(10, 100), 1))),
    dist_sample(list(cbind(x[, 1] * 10, x[, 2] * 100)))
  )

  # One variate is used for every variate
  expect_equal(dist_sample(list(x)) + dist_sample(list(matrix(1:3))), dist_sample(list(x + 1:3)))

  expect_error(dist_sample(list(1:4)) + dist_sample(list(1:2)), "4 and 2 draws")
  expect_error(dist_sample(list(x)) + dist_sample(list(cbind(x, 1))), "2 and 3 variates")
})
