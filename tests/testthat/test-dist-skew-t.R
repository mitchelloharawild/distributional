test_that("Skew t distribution", {
  dist <- dist_skew_t(1, 2, 4, 6)

  # display
  expect_equal(format(dist), "ST(1, 2, 4, 6)")
  expect_equal(format(support(dist)), "R")

  # errors
  expect_error(dist_skew_t(0, 0, 1, 5), "positive")
  expect_error(dist_skew_t(0, 1, -Inf, 5), "finite")
  expect_error(dist_skew_t(0, 1, 1, 0), "positive")

  # Reference values from the sn package
  expect_equal(density(dist, c(0, 2, 5))[[1]], c(0.01195760, 0.3198184, 0.06402718), tolerance = 1e-6)
  expect_equal(cdf(dist, c(0, 2, 5))[[1]], c(0.003839896, 0.3689599, 0.9075801), tolerance = 1e-6)
  expect_equal(density(dist, 5, log = TRUE), log(density(dist, 5)))
  expect_equal(mean(dist), 2.782266, tolerance = 1e-6)
  expect_equal(variance(dist), 2.823529, tolerance = 1e-6)
  expect_equal(skewness(dist), 1.811961, tolerance = 1e-6)
  expect_equal(kurtosis(dist), 8.390625, tolerance = 1e-6)
  expect_equal(is_dist_symmetric(dist_skew_t(0, 1, c(0, 1), 5)), c(TRUE, FALSE))
})

test_that("Skew t includes the Student's t and skew normal distributions", {
  x <- c(-40, -1, 0, 0.5, 3)
  st <- dist_skew_t(1, 2, 0, c(0.5, 3, 10))
  ref <- dist_student_t(c(0.5, 3, 10), 1, 2)
  expect_equal(density(st, x), density(ref, x))
  expect_equal(cdf(st, x), cdf(ref, x), tolerance = 1e-12)
  expect_equal(quantile(st, c(0, 1e-5, 0.4, 1)), quantile(ref, c(0, 1e-5, 0.4, 1)), tolerance = 1e-8)
  expect_equal(mean(st), mean(ref))
  expect_equal(variance(st), variance(ref))

  st <- dist_skew_t(1, 2, c(-3, 1, 20), Inf)
  ref <- dist_skew_normal(1, 2, c(-3, 1, 20))
  expect_equal(density(st, x), density(ref, x))
  expect_equal(cdf(st, x), cdf(ref, x))
  expect_equal(c(mean(st), variance(st)), c(mean(ref), variance(ref)))
  expect_equal(skewness(st), skewness(ref))
  expect_equal(kurtosis(st), kurtosis(ref))
  set.seed(1)
  expect_equal(mean(generate(st[2], 1e5)[[1]]), mean(st[2]), tolerance = 0.02)
})

test_that("Skew t moments that don't exist", {
  d <- dist_skew_t(0, 1, 2, c(0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4, 4.5))
  expect_equal(is.na(mean(d)), c(TRUE, TRUE, rep(FALSE, 7)))
  expect_equal(variance(d)[1:4], c(NA, NA, Inf, Inf))
  expect_true(all(is.finite(variance(d)[5:9])))
  expect_equal(is.na(skewness(d)), rep(c(TRUE, FALSE), c(6, 3)))
  expect_equal(is.na(kurtosis(d)), rep(c(TRUE, FALSE), c(8, 1)))
})

test_that("Skew t cdf() has the closed form for df = 1", {
  # F(z) = (atan(z) + acos(delta / sqrt(1 + z^2))) / pi
  z <- c(-50, -1, 0, 0.2, 4)
  for (alpha in c(-3, 0.5, 10)) {
    delta <- alpha / sqrt(1 + alpha^2)
    expect_equal(
      cdf(dist_skew_t(0, 1, alpha, 1), z)[[1]],
      (atan(z) + acos(delta / sqrt(1 + z^2))) / pi, tolerance = 1e-10
    )
  }
})

test_that("Skew t quantile() inverts cdf()", {
  p <- c(1e-20, 1e-4, 0.3, 0.5, 0.9)
  for (df in c(0.5, 3, 50)) {
    d <- dist_skew_t(3, 2, c(-20, 0.3, 5), df)
    for (i in 1:3) {
      expect_equal(cdf(d[i], quantile(d[i], p)[[1]])[[1]] / p, rep(1, 5), tolerance = 1e-7)
      expect_equal(
        cdf(d[i], quantile(d[i], p, tail = "upper")[[1]], tail = "upper")[[1]] / p,
        rep(1, 5), tolerance = 1e-7
      )
    }
  }
})

test_that("Skew t arithmetic stays in the family", {
  d <- dist_skew_t(1:3, 2, c(-1, 0, 4), 5)
  expect_equal(format(1 - 2 * d), format(dist_skew_t(1 - 2 * (1:3), 4, c(1, 0, -4), 5)))
  expect_equal(unique(family(1 / d)), "transformed")
})

test_that("Skew t methods are vectorised over distributions", {
  x <- dist_skew_t(1:3, c(1, 2, 3), c(-2, 0, 5), c(8, 9, 12))
  n <- length(x)

  expect_length(support(x), n)
  expect_length(hdr(x), n)
  expect_equal(density(x, 2), vapply(seq_len(n), function(i) density(x[i], 2), numeric(1L)))
  expect_equal(cdf(x, 2), vapply(seq_len(n), function(i) cdf(x[i], 2), numeric(1L)))
  expect_equal(quantile(x, 0.3), vapply(seq_len(n), function(i) quantile(x[i], 0.3), numeric(1L)))

  set.seed(1)
  expect_equal(lengths(generate(x, list(c(2L, 0L, 5L)))), c(2L, 0L, 5L))
  draws <- generate(x, 1e5)
  expect_equal(vapply(draws, mean, 1), mean(x), tolerance = 0.02)
  expect_equal(vapply(draws, var, 1), variance(x), tolerance = 0.03)
})
