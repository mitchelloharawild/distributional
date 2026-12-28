test_that("Missing distribution", {
  dist <- dist_missing()

  expect_equal(format(dist), "NA")

  # quantiles
  expect_equal(quantile(dist, c(0.1, 0.9)), list(c(NA_real_, NA_real_)))

  # pdf
  expect_equal(density(dist, 1:2), list(c(NA_real_, NA_real_)))

  # cdf
  expect_equal(cdf(dist, 1:2), list(c(NA_real_, NA_real_)))

  # stats
  expect_equal(mean(dist), NA_real_)
  expect_equal(variance(dist), NA_real_)
})

test_that("Missing distributions give one result per distribution", {
  mv <- dist_multivariate_normal(list(c(0, 0)), list(diag(2)))
  x <- c(mv, dist_missing())
  expect_equal(density(x, cbind(0, 0)), c(density(mv, cbind(0, 0)), NA))
  expect_equal(cdf(x, cbind(0, 0)), c(cdf(mv, cbind(0, 0)), NA))
})

test_that("Families accept missing parameters", {
  skip_if_not_installed("actuar")
  skip_if_not_installed("evd")
  # The first distribution of each is missing a parameter
  dists <- list(
    dist_bernoulli(c(NA, 0.5)), dist_beta(c(NA, 1), 2), dist_binomial(5, c(NA, 0.5)),
    dist_binomial(c(NA, 5), 0.5), dist_burr(c(NA, 3), 2), dist_chisq(c(NA, 3)),
    dist_exponential(c(NA, 1)), dist_f(c(NA, 5), 5), dist_geometric(c(NA, 0.5)),
    dist_gev(0, c(NA, 1), 0.1), dist_gpd(0, c(NA, 1), 0.1), dist_gumbel(1, c(NA, 1)),
    dist_inverse_exponential(c(NA, 1)), dist_inverse_gamma(c(NA, 3), 1),
    dist_laplace(0, c(NA, 1)), dist_logarithmic(c(NA, 0.5)),
    dist_negative_binomial(5, c(NA, 0.5)), dist_pareto(c(NA, 3), 1),
    dist_poisson(c(NA, 1)), dist_student_t(c(NA, 3)), dist_uniform(0, c(NA, 1))
  )
  for (x in dists) {
    fam <- family(x)[1]
    expect_equal(is.na(density(x, 1)), c(TRUE, FALSE), info = fam)
    expect_equal(is.na(cdf(x, 1)), c(TRUE, FALSE), info = fam)
    expect_equal(is.na(quantile(x, 0.5)), c(TRUE, FALSE), info = fam)
    expect_equal(is.na(variance(x))[1], TRUE, info = fam)
  }

  # Invalid parameters are still found alongside missing ones
  expect_error(dist_poisson(c(NA, -1)), "non-negative")
})
