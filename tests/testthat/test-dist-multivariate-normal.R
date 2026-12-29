test_that("Multivariate normal distribution", {
  mu <- c(1,2)
  sigma <- matrix(c(4,2,2,3), ncol=2)
  dist <- dist_multivariate_normal(mu = list(mu), sigma = list(sigma))
  variates(dist) <- c("a", "b")

  expect_equal(format(dist), "MVN[2]")

  # stats
  expect_equal(
    mean(dist),
    matrix(c(1,2), nrow = 1, dimnames = list(NULL, c("a", "b")))
  )
  expect_equal(covariance(dist), list(`colnames<-`(sigma, variates(dist))))

  # quantiles
  expect_equal(
    quantile(dist, 0.1, kind = "marginal"),
    matrix(c(qnorm(0.1, mu[1], sqrt(sigma[1,1])), qnorm(0.1, mu[2], sqrt(sigma[2,2]))),
           nrow = 1, dimnames = list(NULL, c("a", "b")))
  )

  skip_if_not_installed("mvtnorm")
  expect_equivalent(
    quantile(dist, 0.1, kind = "equicoordinate"),
    rep(mvtnorm::qmvnorm(0.1, mean = mu, sigma = sigma)$quantile, 2)
  )

  # pdf
  expect_equal(density(dist, cbind(1, 2)), mvtnorm::dmvnorm(c(1, 2), mean = mu, sigma = sigma))
  expect_equal(density(dist, cbind(-3, 4)), mvtnorm::dmvnorm(c(-3, 4), mean = mu, sigma = sigma))

  # cdf
  expect_equivalent(cdf(dist, cbind(1, 2)), mvtnorm::pmvnorm(upper = c(1,2), mean = mu, sigma = sigma))
  expect_equivalent(cdf(dist, cbind(-3, 4)), mvtnorm::pmvnorm(upper = c(-3, 4), mean = mu, sigma = sigma))

  # F(Finv(a)) ~= a
  # expect_equal(cdf(dist, list(as.numeric(quantile(dist, 0.53)))), 0.53, tolerance = 1e-3)
})

test_that("density() works with named multivariate normal parameters (#150)", {
  skip_if_not_installed("mvtnorm")
  dist <- dist_multivariate_normal(
    list(c(v1 = 0, v2 = 0)),
    list(rbind(v1 = c(v1 = 1, v2 = 0), v2 = c(v1 = 0, v2 = 1)))
  )
  expect_equal(
    density(dist, at = cbind(c(0, 1), c(1, 1))),
    list(mvtnorm::dmvnorm(cbind(c(0, 1), c(1, 1)), mean = c(0, 0), sigma = diag(2)))
  )
})

test_that("Multivariate normal methods are vectorised over distributions", {
  skip_if_not_installed("mvtnorm")
  mu <- list(c(0, 0), c(1, 1), c(2, 0))
  sigma <- list(diag(2), 2 * diag(2), matrix(c(1, .5, .5, 1), 2))
  dist <- dist_multivariate_normal(mu, sigma)

  expect_equal(format(dist), rep("MVN[2]", 3))
  expect_equal(mean(dist), do.call(rbind, mu))
  expect_equal(variance(dist), do.call(rbind, lapply(sigma, diag)))
  expect_equal(covariance(dist), sigma)
  expect_equal(quantile(dist, 0.25), rbind(
    qnorm(.25, c(0, 0), 1), qnorm(.25, c(1, 1), sqrt(2)), qnorm(.25, c(2, 0), 1)
  ))

  # Paired rows, and a single row shared by every distribution
  at <- rbind(c(0, 0), c(1, 0), c(2, 2))
  expect_equal(
    cdf(dist, list(at))[[1]],
    c(mvtnorm::pmvnorm(upper = at[1, ], mean = mu[[1]], sigma = sigma[[1]]),
      mvtnorm::pmvnorm(upper = at[2, ], mean = mu[[2]], sigma = sigma[[2]]),
      mvtnorm::pmvnorm(upper = at[3, ], mean = mu[[3]], sigma = sigma[[3]])),
    tolerance = 1e-4
  )
  expect_equal(
    density(dist, list(at))[[1]],
    vapply(1:3, function(i) mvtnorm::dmvnorm(at[i, ], mu[[i]], sigma[[i]]), 1)
  )
  expect_equal(
    density(dist, cbind(1, 0)),
    vapply(1:3, function(i) mvtnorm::dmvnorm(c(1, 0), mu[[i]], sigma[[i]]), 1)
  )

  # Draws are generated per distribution
  draws <- generate(dist, c(2, 3, 4))
  expect_equal(vapply(draws, nrow, 1L), c(2L, 3L, 4L))
  expect_equal(vapply(draws, ncol, 1L), c(2L, 2L, 2L))
})

test_that("Multivariate normal distributions can differ in dimensionality", {
  dist <- dist_multivariate_normal(
    list(c(0, 0), c(1, 2, 3)), list(diag(2), 2 * diag(3))
  )
  expect_equal(format(dist), c("MVN[2]", "MVN[3]"))
  # Each dimensionality is stored apart, as from c()
  expect_identical(dist, c(
    dist_multivariate_normal(c(0, 0), diag(2)),
    dist_multivariate_normal(c(1, 2, 3), 2 * diag(3))
  ))
  # Results of different dimensionality are listed
  expect_equal(mean(dist), list(rbind(c(0, 0)), rbind(c(1, 2, 3))))
  expect_equal(variance(dist), list(rbind(c(1, 1)), rbind(c(2, 2, 2))))
  expect_equal(covariance(dist), list(diag(2), 2 * diag(3)))
  expect_equal(quantile(dist, 0.5), list(rbind(c(0, 0)), rbind(c(1, 2, 3))))
  expect_equal(vapply(generate(dist, c(2, 5)), ncol, 1L), c(2L, 3L))
  expect_equal(vec_size(support(dist)), 2L)
})

test_that("quantiles of mixed univariate and multivariate vectors are not padded", {
  x <- c(dist_multivariate_normal(list(1:3), list(diag(3))), dist_normal())
  q <- quantile(x, c(.25, .75))
  expect_length(q, 2L)
  expect_equal(dim(q[[1]]), c(2L, 3L))
  expect_equal(q[[2]], quantile(x[2], c(.25, .75))[[1]])
})

test_that("moments of mixed univariate and multivariate vectors are not padded", {
  x <- c(dist_multivariate_normal(list(1:3), list(diag(3))), dist_normal())
  expect_equal(median(x), list(matrix(1:3, 1), 0))
  expect_equal(mean(x), list(matrix(1:3, 1), 0))
  expect_equal(variance(x)[[2]], 1)
  expect_equal(quantile(x, .5), list(matrix(1:3, 1), 0))
})

test_that("identity transformations of multivariate normals match the base", {
  m <- dist_multivariate_normal(list(1:3), list(diag(3)))
  t <- dist_transformed(m, identity, identity)
  at <- matrix(1:3, 1)

  expect_no_warning(q <- quantile(t, .5))
  expect_equal(q, quantile(m, .5))
  expect_equal(median(t), median(m))
  expect_equal(cdf(t, at), cdf(m, at))
  expect_equal(density(t, at), density(m, at))
  expect_equal(quantile(t, c(.25, .75)), quantile(m, c(.25, .75)))
})

test_that("dist_multivariate_normal() takes parameters as arrays or lists", {
  mu <- list(c(a = 0, b = 0), c(a = 1, b = 2), c(a = 3, b = 1))
  s <- matrix(c(1, 0.5, 0.5, 1), 2)
  sigma <- list(s, diag(2), 2 * s)
  dist <- dist_multivariate_normal(mu, sigma)
  expect_identical(variates(dist), c("a", "b"))
  expect_equal(mean(dist), rbind(a = NULL, c(a = 0, b = 0), c(a = 1, b = 2), c(a = 3, b = 1)))
  expect_equal(lapply(covariance(dist), unname), sigma)

  # Arrays have the distributions along the first dimension
  mu_array <- do.call(rbind, mu)
  sigma_array <- aperm(simplify2array(sigma), c(3, 1, 2))
  expect_identical(dist_multivariate_normal(mu_array, sigma_array), dist)
  # A vector or matrix is one distribution, recycled to the others
  expect_identical(dist_multivariate_normal(c(1, 2), diag(2)), dist_multivariate_normal(list(c(1, 2)), list(diag(2))))
  expect_equal(lapply(covariance(dist_multivariate_normal(mu, diag(2))), unname), rep(list(diag(2)), 3))
  expect_length(dist_multivariate_normal(), 1L)
  expect_identical(dim(mean(dist_multivariate_normal())), c(1L, 1L))

  # Parameters must agree in their variates
  expect_error(dist_multivariate_normal(list(c(0, 0))), "same number of variates")
  expect_error(dist_multivariate_normal(c(0, 0), matrix(1, 2, 3)), "same number of variates")
  v <- c("x", "y")
  expect_error(
    dist_multivariate_normal(c(a = 1, b = 2), matrix(c(1, 0, 0, 1), 2, dimnames = list(v, v))),
    "same variate names"
  )
  expect_identical(variates(dist_multivariate_normal(c(1, 2), matrix(c(1, 0, 0, 1), 2, dimnames = list(v, v)))), v)
  expect_error(dist_multivariate_normal(array(0, c(2, 2, 2))), "3 dimensions")
})

test_that("dist_multivariate_normal() takes empty and missing parameters", {
  expect_length(dist_multivariate_normal(list(), list()), 0L)
  dist <- dist_multivariate_normal(list(c(1, 2), NA, c(3, 4)), diag(2))
  expect_identical(is.na(dist), c(FALSE, TRUE, FALSE))
  expect_equal(mean(dist), rbind(c(1, 2), NA, c(3, 4)))
  expect_error(dist_multivariate_normal(list(c(1, 2), NULL), diag(2)), "NULL")
  expect_equal(parameters(dist)$mu, list(c(1, 2), NULL, c(3, 4)))
})

test_that("dist_multivariate_normal() recycles a single mu to the dimension of sigma (#181)", {
  s <- list(diag(2), 2 * diag(2))
  expect_identical(
    dist_multivariate_normal(sigma = diag(2)),
    dist_multivariate_normal(mu = c(0, 0), sigma = diag(2))
  )
  expect_identical(
    dist_multivariate_normal(sigma = s),
    dist_multivariate_normal(mu = rbind(c(0, 0), c(0, 0)), sigma = s)
  )
  expect_identical(
    dist_multivariate_normal(sigma = aperm(simplify2array(s), c(3, 1, 2))),
    dist_multivariate_normal(sigma = s)
  )
  expect_identical(dist_multivariate_normal(5, diag(2)), dist_multivariate_normal(c(5, 5), diag(2)))
  # One value for each distribution
  expect_identical(dist_multivariate_normal(list(1, 2), diag(2)), dist_multivariate_normal(rbind(c(1, 1), c(2, 2)), diag(2)))
  expect_identical(
    dist_multivariate_normal(list(1, c(1, 2, 3)), list(diag(2), diag(3))),
    dist_multivariate_normal(list(c(1, 1), c(1, 2, 3)), list(diag(2), diag(3)))
  )
  # A variate name belongs to one variate
  expect_error(dist_multivariate_normal(list(c(a = 1)), diag(2)), "same number of variates")
  # Different dimensions, and missing distributions
  dist <- dist_multivariate_normal(sigma = list(diag(2), NA, diag(3)))
  expect_identical(is.na(dist), c(FALSE, TRUE, FALSE))
  expect_identical(
    dist[c(1, 3)],
    dist_multivariate_normal(mu = list(c(0, 0), c(0, 0, 0)), sigma = list(diag(2), diag(3)))
  )
  expect_length(dist_multivariate_normal(sigma = list()), 0L)

  skip_if_not_installed("mvtnorm")
  expect_equal(
    density(dist_multivariate_normal(sigma = list(diag(2))), cbind(0, 0)),
    1 / (2 * pi)
  )
})

test_that("dist_multivariate_normal() recycles one sigma to every distribution", {
  s <- matrix(c(2, 1, 1, 2), 2)
  mu <- list(c(0, 0), c(1, 2), c(3, 1))
  dist <- dist_multivariate_normal(mu, list(s, s, s))
  expect_identical(dist_multivariate_normal(mu, s), dist)
  expect_identical(dist_multivariate_normal(mu, list(s)), dist)
  expect_identical(dist_multivariate_normal(do.call(rbind, mu), array(s, c(1, 2, 2))), dist)
  expect_error(dist_multivariate_normal(mu, list(s, s)), "recycle")
})
