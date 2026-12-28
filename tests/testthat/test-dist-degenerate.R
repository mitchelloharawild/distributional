test_that("Degenerate distribution", {
  dist <- dist_degenerate(1)

  expect_equal(
    dist,
    vec_cast(1, new_dist())
  )

  expect_equal(format(dist), "1")

  # quantiles
  expect_equal(quantile(dist, 0), 1)
  expect_equal(quantile(dist, 0.5), 1)
  expect_equal(quantile(dist, 1), 1)

  # pdf
  expect_equal(density(dist, 1), 1)
  expect_equal(density(dist, 0.5), 0)
  expect_equal(density(dist, 0.99999), 0)

  # cdf
  expect_equal(cdf(dist, 0), 0)
  expect_equal(cdf(dist, 1), 1)
  expect_equal(cdf(dist, 0.9999), 0)

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 1)), 1, tolerance = 1e-3)
  expect_equal(cdf(dist, quantile(dist, 0)), 1, tolerance = 1e-3)

  # stats
  expect_equal(mean(dist), 1)
  expect_equal(variance(dist), 0)
})

test_that("Degenerate distribution is vectorised over distributions", {
  dist <- dist_degenerate(c(1, 2, 3))

  expect_equal(format(dist), c("1", "2", "3"))
  expect_equal(quantile(dist, 0.5), c(1, 2, 3))
  expect_equal(quantile(dist, c(0.2, 2)), list(c(1, NaN), c(2, NaN), c(3, NaN)))
  expect_equal(quantile(dist, 0.5, tail = "upper"), c(1, 2, 3))
  expect_equal(density(dist, 2), c(0, 1, 0))
  expect_equal(density(dist, list(c(1, 1, 3)))[[1]], c(1, 0, 1))
  expect_equal(cdf(dist, 2), c(1, 1, 0))
  expect_equal(cdf(dist, 2, tail = "upper"), c(0, 0, 1))
  expect_equal(mean(dist), c(1, 2, 3))
  expect_equal(variance(dist), c(0, 0, 0))
  expect_equal(skewness(dist), rep(NA_real_, 3))
  expect_equal(kurtosis(dist), rep(NA_real_, 3))
  expect_equal(median(dist), c(1, 2, 3))

  gen <- generate(dist, 2)
  expect_equal(gen, list(c(1, 1), c(2, 2), c(3, 3)))

  supp <- support(dist)
  expect_equal(vctrs::vec_size(supp), 3L)
  expect_equal(vctrs::vec_proxy(support(dist)[2]), vctrs::vec_proxy(support(dist_degenerate(2))))
})

test_that("generate.dist_degenerate() recycles a scalar `times`", {
  x <- dist_degenerate(1:3)
  expect_equal(generate(x@x[[1]], times = 2), list(c(1L, 1L), c(2L, 2L), c(3L, 3L)))
  expect_equal(generate(x@x[[1]], times = c(1, 0, 2)), list(1L, integer(), c(3L, 3L)))
  expect_equal(generate(x, 2), generate(x@x[[1]], times = 2))
})

test_that("Degenerate distribution holds values of any type", {
  chr <- dist_degenerate(c("a", "b", NA))
  expect_equal(format(chr), c("a", "b", "NA"))
  expect_equal(median(chr), c("a", "b", NA))
  expect_equal(quantile(chr, 0.5), c("a", "b", NA))
  expect_equal(mean(chr), c("a", "b", NA))
  expect_equal(variance(chr), c(0, 0, 0))
  expect_equal(density(chr, "a"), c(1, 0, NA))
  expect_equal(generate(chr, 2)[[2]], c("b", "b"))
  expect_error(cdf(chr, "a"), "ordered")

  f <- factor(c("a", "b", NA))
  fd <- dist_degenerate(f)
  expect_equal(median(fd), f)
  expect_equal(quantile(fd, 0.5), f)
  expect_equal(mean(fd), f)
  expect_equal(variance(fd), c(0, 0, 0))
  expect_error(cdf(fd, f), "ordered")
  of <- factor(c("a", "b"), levels = c("a", "b"), ordered = TRUE)
  expect_equal(cdf(dist_degenerate(of), of[1]), c(1, 0))

  lgl <- dist_degenerate(c(TRUE, FALSE, NA))
  expect_equal(median(lgl), c(TRUE, FALSE, NA))
  expect_equal(mean(lgl), c(TRUE, FALSE, NA))

  d <- as.Date(c("2020-01-01", "2020-01-02", NA))
  dd <- dist_degenerate(d)
  expect_equal(median(dd), d)
  expect_equal(quantile(dd, 0.5), d)
  expect_equal(mean(dd), d)
  expect_equal(cdf(dd, as.Date("2020-01-01")), c(1, 0, NA))
})

test_that("Multivariate degenerate distribution", {
  pts <- list(c(a = 1, b = 4), c(a = 2, b = 5), c(NA, NA))
  m <- cbind(a = c(1, 2, NA), b = c(4, 5, NA))
  dist <- dist_degenerate(pts)

  expect_equal(length(dist), 3)
  expect_equal(variates(dist), c("a", "b"))
  expect_equal(format(dist), c("(1, 4)", "(2, 5)", "(NA, NA)"))
  expect_equal(format(dist_degenerate(list(1:8))), "Degen[8]")

  # round trip, including NA rows
  expect_equal(mean(dist), m)
  expect_equal(median(dist), m)
  expect_equal(mean(dist_degenerate(list(1:2, 3:4))), matrix(c(1, 3, 2, 4), 2))

  # stats
  expect_equal(variance(dist), `[<-`(m, TRUE, 0))
  expect_equal(covariance(dist), rep(list(matrix(0, 2, 2, dimnames = list(NULL, c("a", "b")))), 3))

  # density and cdf
  expect_equal(density(dist, cbind(1, 4)), c(1, 0, NA))
  expect_equal(density(dist, rbind(c(1, 4), c(2, 5), c(0, 0))), list(c(1, 0, 0), c(0, 1, 0), rep(NA_real_, 3)))
  expect_equal(cdf(dist, cbind(2, 4)), c(1, 0, NA))
  expect_equal(cdf(dist, cbind(2, 4), tail = "upper"), c(0, 1, NA))

  # quantile
  expect_equal(quantile(dist, 0.5), m)
  # The same value for every variate, which has all variates at or below it
  expect_equal(quantile(dist, 0.5, kind = "equicoordinate")[, "a"], c(4, 5, NA))
  expect_equal(quantile(dist, 0.5, kind = "equicoordinate")[, "b"], c(4, 5, NA))

  # generate
  g <- generate(dist, 3)
  expect_equal(unname(g[[2]]), matrix(c(2, 5), 3, 2, byrow = TRUE))
  expect_equal(dim(g[[1]]), c(3L, 2L))

  # support, subsetting and combining
  expect_s3_class(support(dist), "support_region")
  expect_equal(mean(dist[2]), m[2, , drop = FALSE])
  expect_equal(mean(c(dist, dist_degenerate(list(c(a = 7, b = 8)))))[4, ], c(a = 7, b = 8))
  # Points of different lengths are stored apart
  expect_identical(dist_degenerate(list(1:2, 1:3)), c(dist_degenerate(list(1:2)), dist_degenerate(list(1:3))))
})

test_that("Multivariate degenerate distribution holds any array type", {
  chr <- dist_degenerate(list(c(x = "a", y = "b"), c("c", NA)))
  expect_equal(variates(chr), c("x", "y"))
  expect_equal(format(chr), c("(a, b)", "(c, NA)"))
  expect_equal(mean(chr), matrix(c("a", "c", "b", NA), 2, dimnames = list(NULL, c("x", "y"))))
  expect_equal(unname(median(chr)), matrix(c("a", "c", "b", NA), 2))
  expect_equal(unname(quantile(chr, 0.5)), matrix(c("a", "c", "b", NA), 2))
  expect_equal(unname(variance(chr)), matrix(0, 2, 2))
  expect_equal(density(chr, cbind("a", "b")), c(1, NA))
  expect_equal(unname(generate(chr, 2)[[1]]), matrix(c("a", "b"), 2, 2, byrow = TRUE))
  expect_error(cdf(chr, cbind("a", "b")), "numeric or logical")

  # a common type is used
  expect_equal(unname(mean(dist_degenerate(list(1:2, c(1.5, 2))))), matrix(c(1, 1.5, 2, 2), 2))
  expect_type(mean(dist_degenerate(list(c(TRUE, FALSE)))), "logical")
  expect_error(dist_degenerate(list(c(1, 2), c("a", "b"))))

  # types that are not preserved in arrays
  expect_error(dist_degenerate(list(factor(c("a", "b")))), "logical, integer")
  expect_error(dist_degenerate(list(as.Date(c("2020-01-01", "2020-01-02")))), "logical, integer")
})

test_that("A matrix gives a multivariate dist_degenerate() for each row", {
  m <- matrix(1:6, 3, dimnames = list(NULL, c("a", "b")))
  dist <- dist_degenerate(m)
  expect_equal(length(dist), 3L)
  expect_identical(variates(dist), c("a", "b"))
  expect_identical(mean(dist), m)
  expect_identical(dist, dist_degenerate(list(c(a = 1L, b = 4L), c(2L, 5L), c(3L, 6L))))
  expect_null(variates(dist_degenerate(matrix(1:6, 3))))
  # Missing points
  expect_identical(is.na(dist_degenerate(list(c(1, 2), NA))), c(FALSE, TRUE))
  expect_error(dist_degenerate(array(1:8, c(2, 2, 2))), "3 dimensions")
})
