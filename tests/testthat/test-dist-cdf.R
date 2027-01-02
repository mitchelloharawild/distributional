test_that("CDF distribution", {
  at <- seq(-3, 3, by = 0.1)
  p <- stats::pnorm(at)

  dist <- dist_cdf(list(at), list(p))

  expect_equal(format(dist), "cdf[61]")

  # cdf
  expect_equal(cdf(dist, 0), 0.5)
  expect_equal(cdf(dist, 1), stats::pnorm(1), tolerance = 1e-3)

  # quantiles
  expect_equal(quantile(dist, 0.6), stats::qnorm(0.6), tolerance = 1e-3)

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.6)), 0.6, tolerance = 1e-3)

  # stats
  expect_equal(mean(dist), 0, tolerance = 1e-3)
})

test_that("dist_cdf() describes the same distribution as dist_quantile()", {
  at <- seq(-3, 3, by = 0.1)
  p <- stats::pnorm(at)

  dist <- dist_cdf(list(at), list(p))
  qdist <- dist_quantile(list(at), list(p))

  # Linear interpolation is its own inverse, so specifying the values at a set
  # of probabilities and the probabilities at a set of values are equivalent.
  expect_equal(cdf(dist, at), cdf(qdist, at))
  expect_equal(quantile(dist, p), quantile(qdist, p))
  expect_equal(mean(dist), mean(qdist))
  expect_equal(support(dist), support(qdist))
})

test_that("CDF distributions with grids of different lengths", {
  x1 <- seq(-3, 3, by = 0.1)
  x2 <- c(0, 1, 2)
  dist <- dist_cdf(list(x1, x2), list(stats::pnorm(x1), c(0, 0.5, 1)))

  expect_equal(format(dist), c("cdf[61]", "cdf[3]"))
  expect_equal(cdf(dist, list(c(0, 1.5)))[[1]], c(0.5, 0.75))
  expect_equal(cdf(dist, 1, tail = "upper"), c(1 - stats::pnorm(1), 0.5))
  expect_equal(quantile(dist, list(c(0.5, 0.25)))[[1]], c(0, 0.5))
  expect_equal(mean(dist), c(0, 1), tolerance = 1e-3)
  expect_equal(mean(dist[2]), mean(dist)[2])

  set.seed(1)
  g <- generate(dist, list(c(5, 2)))
  expect_equal(lengths(g), c(5, 2))
  expect_true(all(g[[2]] >= 0 & g[[2]] <= 2))

  expect_equal(density(dist, 1)[2] > 0, TRUE)
  expect_equal(
    vctrs::field(support(dist), "lim"), list(c(-3, 3), c(0, 2))
  )
})

test_that("generate() of grid distributions gives the same draws as approx()", {
  # Different lengths, unsorted, tied and missing points, part of [0, 1], and
  # infinite values
  x <- list(c(1, 2, 4), c(5, -1, 2, 3), c(0, 1, 2, 3), c(0, 1, NA, 3), c(-Inf, 0, 1, Inf))
  p <- list(c(0, 0.3, 1), c(1, 0, 0.2, 0.7), c(0.1, 0.5, 0.5, 0.8), c(0, 0.4, 0.6, 1), c(0, 0.4, 0.6, 1))
  times <- c(20L, 10L, 0L, 5L, 10L)
  loop <- function(i) approx(p[[i]], x[[i]], runif(times[i], min(p[[i]]), max(p[[i]])), ties = mean)$y
  for (dist in list(dist_cdf(x, p), dist_quantile(x, p))) {
    set.seed(1)
    expect_warning(g <- generate(dist, list(times)), "tied points")
    set.seed(1)
    expect_equal(g, lapply(1:5, loop))
  }
  times[] <- 50L
  set.seed(1)
  g <- suppressWarnings(generate(dist_cdf(x, p), 50))
  set.seed(1)
  expect_equal(g, lapply(1:5, loop))

  # Draws beyond the points which aren't missing
  x <- c(0, 1, NA)
  p <- c(0, 0.5, 1)
  set.seed(1)
  g <- generate(dist_cdf(list(x), list(p)), 20)[[1]]
  set.seed(1)
  expect_equal(g, approx(p, x, runif(20))$y)
  expect_true(anyNA(g))

  expect_error(generate(dist_cdf(list(1), list(0.5)), 1), "At least two different points")
  expect_error(generate(dist_cdf(list(1:3), list(c(0, 1))), 1), "same length")
})

test_that("cdf() and quantile() of grid distributions are the same as approx()", {
  # Different lengths, unsorted, missing points, part of [0, 1], and infinite
  # values. The first two distributions are the same.
  x <- list(c(1, 2, 4), c(1, 2, 4), c(5, -1, 2, 3), c(0, 1, 2), c(0, 1, NA, 3), c(-Inf, 0, 1, Inf))
  p <- list(c(0, 0.3, 1), c(0, 0.3, 1), c(1, 0, 0.2, 0.7), c(0.1, 0.5, 0.8), c(0, 0.4, 0.6, 1), c(0, 0.4, 0.6, 1))
  q <- c(-Inf, -2, -1, 0, 0.5, 1, 2.2, 4, 5, Inf, NA)
  prob <- c(-0.1, 0, 0.1, 0.3, 0.33, 0.8, 1, 1.1, NA)
  for (dist in list(dist_cdf(x, p), dist_quantile(x, p))) {
    expect_equal(cdf(dist, q), lapply(1:6, function(i) approx(x[[i]], p[[i]], q)$y))
    expect_equal(quantile(dist, prob), lapply(1:6, function(i) approx(p[[i]], x[[i]], prob)$y))
    # One point for each distribution
    expect_equal(cdf(dist, list(1:6 / 2))[[1]], vapply(1:6, function(i) approx(x[[i]], p[[i]], i / 2)$y, 1))
    expect_equal(cdf(dist, NA), rep(NA_real_, 6))
    expect_equal(quantile(dist, 0.3, tail = "upper"), quantile(dist, 0.7))
  }

  # The first value of tied probabilities, and the mean of tied values
  tied <- dist_cdf(list(c(0, 1, 2, 2, 3)), list(c(0, 0.5, 0.5, 0.7, 1)))
  expect_equal(suppressWarnings(quantile(tied, c(0.25, 0.5))[[1]]), c(0.75, 1))
  expect_warning(expect_equal(cdf(tied, 2), 0.6), "tied points")
})

test_that("density() of grid distributions is the slope of the CDF", {
  # Different lengths and unsorted or missing points
  x <- list(c(1, 2, 4), c(5, -1, 2, 3), c(0, 1, NA, 3))
  p <- list(c(0, 0.3, 1), c(1, 0, 0.2, 0.7), c(0, 0.4, 0.6, 1))
  at <- c(-Inf, 0.5, 1, 1.5, 2, 3.5, 4, 5, NA)
  expected <- list(
    c(0, 0, 0.3, 0.3, 0.35, 0.35, 0.35, 0, NA),
    c(0, 0.2 / 3, 0.2 / 3, 0.2 / 3, 0.5, 0.15, 0.15, 0.15, NA),
    c(0, 0.4, 0.3, 0.3, 0.3, 0, 0, 0, NA)
  )
  for (dist in list(dist_cdf(x, p), dist_quantile(x, p))) {
    expect_equal(density(dist, at), expected)
    expect_equal(density(dist, 1.5), c(0.3, 0.2 / 3, 0.3))
    expect_equal(density(dist, list(c(3.5, 0.5, 1)))[[1]], c(0.35, 0.2 / 3, 0.3))
    expect_equal(density(dist, 1.5, log = TRUE), log(c(0.3, 0.2 / 3, 0.3)))
  }

  # No random numbers are used
  set.seed(1)
  u <- runif(1)
  set.seed(1)
  density(dist_cdf(x, p), at)
  expect_identical(runif(1), u)

  # Consistent with the CDF, and accurate for a fine grid
  at <- seq(-4, 4, by = 0.01)
  dist <- dist_cdf(list(at), list(pnorm(at)))
  mid <- at[-1] - 0.005
  expect_equal(sum(density(dist, mid)[[1]]) * 0.01, diff(pnorm(c(-4, 4))))
  expect_equal(density(dist, mid)[[1]], dnorm(mid), tolerance = 1e-4)

  # Point masses, no probability between points, and repeated points
  mass <- dist_cdf(list(c(0, 1, 1, 2, 2, 3, 3)), list(c(0, 0.2, 0.6, 0.6, 0.6, 0.9, 1)))
  expect_equal(density(mass, c(0.5, 1, 1.5, 2, 2.5, 3))[[1]], c(0.2, Inf, 0, 0.3, 0.3, Inf))
  expect_error(density(dist_cdf(list(1), list(0.5)), 1), "At least two different points")
})

test_that("Variance of a CDF distribution matches the quantile distribution", {
  x <- c(8.9, 9, 9.2)
  p <- c(0.1, 0.5, 0.9)
  expect_equal(variance(dist_cdf(list(x), list(p))), variance(dist_quantile(list(x), list(p))))
  expect_equal(variance(dist_cdf(list(c(2, 5)), list(c(0, 1)))), 9 / 12)
})
