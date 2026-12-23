# P(X + Y <= z) of independent continuous distributions by integration
integrated_cdf <- function(x, y, z) {
  vapply(z, function(z) {
    stats::integrate(function(t) cdf(x, z - t)[[1L]] * density(y, t)[[1L]], -Inf, Inf, rel.tol = 1e-8)$value
  }, numeric(1L))
}

test_that("sums of Poisson distributions are Poisson", {
  expect_equal(dist_poisson(1:2) + dist_poisson(3), dist_poisson(4:5))
  expect_equal(sum(dist_poisson(1:4)), dist_poisson(10))
  expect_equal(
    density(dist_poisson(1) + dist_poisson(3), 0:8),
    density(dist_convolved(dist_poisson(1), dist_poisson(3)), 0:8)
  )
  expect_equal(family(dist_poisson(1) - dist_poisson(3)), "convolved")
})

test_that("sums of (negative) binomial distributions with the same probability", {
  for (dist in list(dist_binomial, dist_negative_binomial)) {
    x <- dist(2:4, c(0.3, 0.3, 0.5)) + dist(3, 0.3)
    expect_equal(x[1:2], dist(5:6, 0.3))
    expect_equal(family(x)[3], "convolved")
    expect_equal(mean(x), mean(dist(2:4, c(0.3, 0.3, 0.5))) + mean(dist(3, 0.3)))
    expect_equal(density(x[1], 0:5), density(dist_convolved(dist(2, 0.3), dist(3, 0.3)), 0:5))
  }
})

test_that("near() compares parameters relative to their scale", {
  expect_true(near(1e6, 1e6 * (1 + 1e-14)))
  expect_false(near(1e6, 1e6 * (1 + 1e-3)))
  expect_false(near(1e6, 1e6 * (1 + 1e-9), tol = 1e-12))
  # An absolute floor keeps values near zero comparable
  expect_true(near(1e-12, 0))
  expect_false(near(0.1, 0))
  # Infinite values are only near each other when identical
  expect_true(near(Inf, Inf))
  expect_false(near(Inf, 0))
  expect_false(near(Inf, -Inf))
  expect_equal(near(c(1, 2, 1), 1), c(TRUE, FALSE, TRUE))
})
