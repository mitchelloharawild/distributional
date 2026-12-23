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
