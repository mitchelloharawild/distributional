library(subvec, include.only = c("unfurl_longer", "furl", "subvalues"))

sigma2 <- matrix(c(1, 0.5, 0.5, 4), 2)
mvn2 <- dist_multivariate_normal(list(c(1, 2)), list(sigma2))
b <- bundle(dist_normal(0, 1), mvn2, dist_gamma(2, 1))

test_that("bundles are the joint distribution of independent components", {
  expect_identical(family(b), "bundle")
  expect_identical(n_variates(b), 4L)
  expect_match(format(b), "^N\\(0, 1\\) (x|\u00d7) MVN\\[2\\] (x|\u00d7) .*\\(2, 1\\)$")

  at <- cbind(0, 1, 2, 1)
  expect_equal(
    density(b, at),
    stats::dnorm(0) * density(mvn2, cbind(1, 2)) * stats::dgamma(1, 2, 1)
  )
  expect_equal(log_density(b, at), log(density(b, at)))
  expect_equal(
    cdf(b, at),
    stats::pnorm(0) * cdf(mvn2, cbind(1, 2)) * stats::pgamma(1, 2, 1)
  )
  expect_equal(cdf(b, at, tail = "upper"), 1 - cdf(b, at))
})

test_that("moments of bundles are those of their components", {
  expect_equal(mean(b), matrix(c(0, 1, 2, 2), 1))
  expect_equal(variance(b), matrix(c(1, 1, 4, 2), 1))
  cov <- matrix(0, 4, 4)
  cov[1, 1] <- 1
  cov[2:3, 2:3] <- sigma2
  cov[4, 4] <- 2
  expect_equal(covariance(b), list(cov))
  expect_equal(
    quantile(b, 0.9),
    matrix(c(stats::qnorm(0.9), stats::qnorm(0.9, 1:2, c(1, 2)), stats::qgamma(0.9, 2, 1)), 1)
  )
  expect_error(quantile(b, 0.9, kind = "equicoordinate"), "marginal")

  set.seed(1)
  g <- generate(b, 100)[[1]]
  expect_equal(dim(g), c(100L, 4L))
  expect_true(all(g[, 4] > 0))

  sup <- support(b)
  expect_equal(vctrs::field(sup, "lim")[[1]], rbind(c(-Inf, -Inf, -Inf, 0), Inf))
  expect_length(hilo(b), 4L)
})

test_that("bundles with different numbers of variates combine", {
  x <- c(bundle(dist_normal(1:2), dist_normal(3)), b)
  expect_identical(n_variates(x), c(2L, 2L, 4L))
  expect_equal(mean(x[1:2]), rbind(c(1, 3), c(2, 3)))
  expect_length(mean(x), 3L)
})

test_that("marginal distributions of bundles are those of their components", {
  m <- marginalise(b)
  expect_identical(n_variates(m), 4L)
  expect_equal(
    subvalues(unfurl_longer(m)),
    c(dist_normal(c(0, 1, 2), c(1, 1, 2)), dist_gamma(2, 1))
  )
})

test_that("some of the variates of a bundle can be furled", {
  v <- unfurl_longer(c(dist_normal(1, 2), b))
  # The univariate components have values of their own
  expect_equal(v[[2]], dist_normal(0, 1))
  expect_equal(furl(v[5]), dist_gamma(2, 1))
  expect_identical(v[[3]], v[3])
  expect_error(subvalues(v[3]), "Can't take variate 2")

  # A run of variates of one component gives that component
  expect_equal(format(furl(v[2:4])), format(bundle(dist_normal(0, 1), mvn2)))
  expect_equal(format(furl(v[c(5, 3, 4)])), format(bundle(dist_gamma(2, 1), mvn2)))
  expect_equal(furl(v[3:4]), mvn2)

  # Multivariate components need all of their variates, in order
  expect_error(furl(v[3]), "Can't furl variate 1 of `MVN\\[2\\]`")
  expect_error(furl(v[c(4, 3)]), "marginalise")
})
