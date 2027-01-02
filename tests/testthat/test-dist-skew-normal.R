test_that("Skew normal distribution", {
  dist <- dist_skew_normal(1, 2, 4)

  # display
  expect_s3_class(dist, "distribution")
  expect_equal(format(dist), "SN(1, 2, 4)")

  # errors
  expect_error(dist_skew_normal(0, 0, 1), "positive")
  expect_error(dist_skew_normal(0, 1, Inf), "finite")

  # Reference values from the sn package
  expect_equal(density(dist, c(0, 2, 5))[[1]], c(0.008009533, 0.3440558, 0.05399097), tolerance = 1e-6)
  expect_equal(cdf(dist, c(0, 2, 5))[[1]], c(0.001424756, 0.3843497, 0.9544997), tolerance = 1e-6)
  expect_equal(density(dist, 2, log = TRUE), log(density(dist, 2)))

  # moments
  expect_equal(mean(dist), 2.548123, tolerance = 1e-6)
  expect_equal(variance(dist), 1.603314, tolerance = 1e-6)
  expect_equal(skewness(dist), 0.7844268, tolerance = 1e-6)
  expect_equal(kurtosis(dist), 0.6327848, tolerance = 1e-6)
  expect_equal(format(support(dist)), "R")
  expect_equal(is_dist_symmetric(dist_skew_normal(0, 1, c(0, 1))), c(TRUE, FALSE))
})

test_that("Skew normal without slant is the normal distribution", {
  x <- c(-9, -1, 0, 0.5, 3)
  expect_equal(density(dist_skew_normal(), x)[[1]], dnorm(x))
  expect_equal(cdf(dist_skew_normal(), x)[[1]], pnorm(x), tolerance = 1e-13)
  expect_equal(quantile(dist_skew_normal(), pnorm(x))[[1]], x, tolerance = 1e-9)
})

test_that("Skew normal cdf() has the closed form for alpha = 1", {
  # F(z) = Phi(z)^2, which is also accurate in the tails
  z <- c(-20, -5, -1, -1e-6, 0, 2, 8)
  d <- dist_skew_normal(0, 1, 1)
  expect_equal(cdf(d, z)[[1]] / pnorm(z)^2, rep(1, 7), tolerance = 1e-12)
  upper <- pnorm(z, lower.tail = FALSE) * (1 + pnorm(z))
  expect_equal(cdf(d, z, tail = "upper")[[1]] / upper, rep(1, 7), tolerance = 1e-12)
})

test_that("Skew normal cdf() matches the integrated density", {
  for (alpha in c(-30, -2, 0.1, 5, 1000)) {
    d <- dist_skew_normal(0, 1, alpha)
    for (z in c(-1.5, -0.01, 0.3, 2)) {
      parts <- sort(unique(c(-Inf, pmin(z, c(-0.1, 0, 0.1)), z)))
      p <- sum(mapply(function(a, b) {
        integrate(function(v) density(d, v)[[1]], a, b, rel.tol = 1e-10)$value
      }, parts[-length(parts)], parts[-1]))
      expect_equal(cdf(d, z), p, tolerance = 1e-8)
    }
  }
})

test_that("Skew normal quantile() inverts cdf()", {
  p <- c(1e-300, 1e-20, 1e-4, 0.3, 0.5, 0.9, 1 - 1e-8)
  for (alpha in c(-50, -1, 0, 0.3, 20)) {
    d <- dist_skew_normal(3, 2, alpha)
    expect_equal(cdf(d, quantile(d, p)[[1]])[[1]] / p, rep(1, length(p)), tolerance = 1e-8)
    expect_equal(
      cdf(d, quantile(d, p, tail = "upper")[[1]], tail = "upper")[[1]] / p,
      rep(1, length(p)), tolerance = 1e-8
    )
  }
  expect_equal(quantile(dist_skew_normal(0, 1, 2), c(0, 1, NA, 2))[[1]], c(-Inf, Inf, NA, NaN))
})

test_that("Skew normal arithmetic stays in the family", {
  d <- dist_skew_normal(1:3, 2, c(-1, 0, 4))
  expect_equal(format(-2 * d + 1), format(dist_skew_normal(1 - 2 * (1:3), 4, c(1, 0, -4))))
  expect_equal(format(1 - d), format(dist_skew_normal(1 - 1:3, 2, c(1, 0, -4))))
  expect_equal(format(d - 1), format(dist_skew_normal(0:2, 2, c(-1, 0, 4))))
  expect_equal(format(d / c(1, 2, 4)), format(dist_skew_normal(1:3 / c(1, 2, 4), 2 / c(1, 2, 4), c(-1, 0, 4))))
  expect_equal(format(-d), format(dist_skew_normal(-(1:3), 2, c(1, 0, -4))))

  # Other operations are transformations or convolutions
  expect_equal(unique(family(1 / d)), "transformed")
  expect_equal(unique(family(d^2)), "transformed")
  expect_equal(unique(family(0 * d)), "transformed")
  expect_equal(mean(d + d), 2 * mean(d))
  expect_equal(mean(d + dist_normal(1)), mean(d) + 1)
  expect_equal(mean(dist_normal(1) - d), 1 - mean(d))
})

test_that("Skew normal methods are vectorised over distributions", {
  x <- dist_skew_normal(1:3, c(1, 2, 3), c(-2, 0, 5))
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
  expect_equal(vapply(draws, var, 1), variance(x), tolerance = 0.02)
})
