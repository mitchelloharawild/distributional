
test_that("Censored distributions have point masses at their bounds", {
  dist <- c(
    dist_censored(dist_normal(), lower = 0), dist_censored(dist_normal()),
    dist_censored(dist_poisson(3), upper = 5)
  )
  expect_equal(is_dist_continuous(dist), c(FALSE, TRUE, FALSE))
  expect_equal(is_dist_discrete(dist), c(FALSE, FALSE, TRUE))
  # A mixture adds the mass of its components
  mix <- dist_mixture(dist[1], dist_normal(), weights = c(0.5, 0.5))
  expect_equal(cdf(mix, 0), 0.5)
  # The mass at 0 is denser than any of the continuous part
  region <- hilo(hdr(dist[1], 80))[[1]]
  expect_equal(region$lower, 0)
  expect_equal(region$upper, qnorm(0.8), tolerance = 1e-3)
})
