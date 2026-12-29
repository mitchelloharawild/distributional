test_that("Multivariate t distribution", {
  df <- 5
  mu <- c(1, 2)
  sigma <- matrix(c(4, 2, 2, 3), ncol = 2)
  dist <- dist_multivariate_t(df = df, mu = list(mu), sigma = list(sigma))
  variates(dist) <- c("a", "b")

  expect_equal(format(dist), "MVT[2](5)")

  # stats
  expect_equal(
    mean(dist),
    matrix(c(1, 2), nrow = 1, dimnames = list(NULL, c("a", "b")))
  )
  
  # Covariance for multivariate t is df/(df-2) * sigma
  expected_cov <- df / (df - 2) * sigma
  expect_equal(covariance(dist), list(`colnames<-`(expected_cov, variates(dist))))

  # quantiles - marginal
  # For marginal t distribution: scale = sqrt(diag(sigma))
  expect_equal(
    quantile(dist, 0.1, kind = "marginal"),
    matrix(c(
      qt(0.1, df) * sqrt(sigma[1, 1]) + mu[1],
      qt(0.1, df) * sqrt(sigma[2, 2]) + mu[2]
    ),
    nrow = 1, dimnames = list(NULL, c("a", "b")))
  )

  skip_if_not_installed("mvtnorm")
  
  # quantiles - equicoordinate
  expect_equivalent(
    quantile(dist, 0.1, kind = "equicoordinate"),
    rep(mvtnorm::qmvt(0.1, delta = mu, sigma = sigma, df = df, type = "shifted")$quantile, 2),
    tolerance = 1e-3
  )

  # pdf
  expect_equal(
    density(dist, cbind(1, 2)),
    mvtnorm::dmvt(c(1, 2), delta = mu, sigma = sigma, df = df, log = FALSE)
  )
  expect_equal(
    density(dist, cbind(-3, 4)),
    mvtnorm::dmvt(c(-3, 4), delta = mu, sigma = sigma, df = df, log = FALSE)
  )

  # cdf
  expect_equivalent(
    cdf(dist, cbind(1, 2)),
    as.numeric(mvtnorm::pmvt(upper = c(1, 2), delta = mu, sigma = sigma, df = df, type = "shifted")),
    tolerance = 1e-3
  )
  expect_equivalent(
    cdf(dist, cbind(-3, 4)),
    as.numeric(mvtnorm::pmvt(upper = c(-3, 4), delta = mu, sigma = sigma, df = df, type = "shifted")),
    tolerance = 1e-3
  )
})

test_that("Multivariate t with df = 1 (Cauchy-like)", {
  df <- 1
  mu <- c(0, 0)
  sigma <- diag(2)
  dist <- dist_multivariate_t(df = df, mu = list(mu), sigma = list(sigma))

  # Mean is undefined for df <= 1
  expect_warning(mean(dist), "undefined")
  expect_true(all(is.na(suppressWarnings(mean(dist)))))
})

test_that("Multivariate t with df = 2", {
  df <- 2
  mu <- c(1, 2)
  sigma <- matrix(c(1, 0.5, 0.5, 1), ncol = 2)
  dist <- dist_multivariate_t(df = df, mu = list(mu), sigma = list(sigma))

  # Mean exists for df > 1
  expect_equal(mean(dist), matrix(mu, nrow = 1))
  
  # Covariance is undefined for df <= 2
  expect_warning(covariance(dist), "undefined")
  expect_true(all(is.na(suppressWarnings(covariance(dist))[[1]])))
})

test_that("Multivariate t with larger df approaches normal", {
  skip_if_not_installed("mvtnorm")
  
  df <- 100  # Large df
  mu <- c(1, 2)
  sigma <- matrix(c(4, 2, 2, 3), ncol = 2)
  
  dist_t <- dist_multivariate_t(df = df, mu = list(mu), sigma = list(sigma))
  dist_normal <- dist_multivariate_normal(mu = list(mu), sigma = list(sigma))
  
  # Densities should be similar for large df
  test_point <- cbind(1, 2)
  expect_equal(
    density(dist_t, test_point),
    density(dist_normal, test_point),
    tolerance = 0.01
  )
})

test_that("Multivariate t parameter validation", {
  expect_error(
    dist_multivariate_t(df = 0, mu = list(c(0, 0)), sigma = list(diag(2))),
    "positive"
  )
  
  expect_error(
    dist_multivariate_t(df = -5, mu = list(c(0, 0)), sigma = list(diag(2))),
    "positive"
  )
  
  # Valid inputs should not error
  expect_silent(
    dist_multivariate_t(df = 5, mu = list(c(0, 0)), sigma = list(diag(2)))
  )
})

test_that("Multivariate t generation", {
  skip_if_not_installed("mvtnorm")
  
  df <- 5
  mu <- c(1, 2)
  sigma <- matrix(c(4, 2, 2, 3), ncol = 2)
  dist <- dist_multivariate_t(df = df, mu = list(mu), sigma = list(sigma))
  
  set.seed(123)
  samples <- generate(dist, 100)
  
  # Check output structure - generate returns a list
  expect_true(is.list(samples))
  expect_equal(length(samples), 1)
  expect_true(is.matrix(samples[[1]]))
  expect_equal(ncol(samples[[1]]), 2)
  expect_equal(nrow(samples[[1]]), 100)
  
  # Sample mean should be close to theoretical mean (for df > 1)
  expect_equal(colMeans(samples[[1]]), mu, tolerance = 0.5)
})

test_that("Multivariate t with different dimensions", {
  # 3-dimensional
  df <- 10
  mu <- c(1, 2, 3)
  sigma <- diag(3)
  dist <- dist_multivariate_t(df = df, mu = list(mu), sigma = list(sigma))
  
  # Test the dim method on the unwrapped element
  expect_equal(dim.dist_mvt(distributional:::dist_elem(dist, 1)), 3)
  expect_equal(format(dist), "MVT[3](10)")
  
  # 1-dimensional (should still work)
  dist1d <- dist_multivariate_t(df = 5, mu = list(0), sigma = list(matrix(1)))
  expect_equal(dim.dist_mvt(distributional:::dist_elem(dist1d, 1)), 1)
  expect_equal(format(dist1d), "MVT[1](5)")
})

test_that("Multivariate t methods are vectorised over distributions", {
  skip_if_not_installed("mvtnorm")
  df <- c(3, 4, 5)
  mu <- list(c(0, 0), c(1, 1), c(2, 0))
  sigma <- list(diag(2), 2 * diag(2), matrix(c(1, .5, .5, 1), 2))
  dist <- dist_multivariate_t(df, mu, sigma)

  expect_equal(format(dist), c("MVT[2](3)", "MVT[2](4)", "MVT[2](5)"))
  expect_equal(mean(dist), do.call(rbind, mu))
  expect_equal(covariance(dist), Map(function(d, s) d / (d - 2) * s, df, sigma))
  expect_equal(variance(dist), do.call(rbind, Map(function(d, s) d / (d - 2) * diag(s), df, sigma)))
  expect_equal(quantile(dist, 0.25, kind = "marginal"), rbind(
    qt(.25, 3) * 1 + c(0, 0), qt(.25, 4) * sqrt(2) + c(1, 1), qt(.25, 5) * 1 + c(2, 0)
  ))

  at <- rbind(c(0, 0), c(1, 0), c(2, 2))
  expect_equal(
    density(dist, list(at))[[1]],
    vapply(1:3, function(i) mvtnorm::dmvt(at[i, ], mu[[i]], sigma[[i]], df[i], log = FALSE), 1)
  )
  expect_equal(
    density(dist, cbind(1, 0)),
    vapply(1:3, function(i) mvtnorm::dmvt(c(1, 0), mu[[i]], sigma[[i]], df[i], log = FALSE), 1)
  )

  draws <- generate(dist, c(2, 3, 4))
  expect_equal(vapply(draws, nrow, 1L), c(2L, 3L, 4L))
})

test_that("Multivariate t guards undefined moments per distribution", {
  dist <- dist_multivariate_t(c(1, 2, 5), list(c(0, 0), c(1, 1), c(2, 2)), list(diag(2), diag(2), diag(2)))
  expect_warning(m <- mean(dist), "undefined")
  expect_equal(m, rbind(c(NA, NA), c(1, 1), c(2, 2)))
  expect_warning(v <- variance(dist), "undefined")
  expect_equal(v, rbind(c(NA, NA), c(NA, NA), c(5 / 3, 5 / 3)))
})

test_that("Multivariate t distributions can differ in dimensionality", {
  dist <- dist_multivariate_t(c(3, 5), list(c(0, 0), c(1, 2, 3)), list(diag(2), diag(3)))
  expect_equal(format(dist), c("MVT[2](3)", "MVT[3](5)"))
  expect_equal(mean(dist), list(rbind(c(0, 0)), rbind(c(1, 2, 3))))
  expect_equal(vapply(generate(dist, c(2, 5)), ncol, 1L), c(2L, 3L))
  expect_identical(dist, c(
    dist_multivariate_t(3, c(0, 0), diag(2)),
    dist_multivariate_t(5, c(1, 2, 3), diag(3))
  ))
})

test_that("dist_multivariate_t() takes parameters as arrays or lists", {
  mu <- list(c(a = 0, b = 0), c(a = 1, b = 2))
  sigma <- list(matrix(c(2, 1, 1, 2), 2), diag(2))
  dist <- dist_multivariate_t(c(3, 5), mu, sigma)
  expect_identical(variates(dist), c("a", "b"))
  expect_identical(
    dist_multivariate_t(c(3, 5), do.call(rbind, mu), aperm(simplify2array(sigma), c(3, 1, 2))),
    dist
  )
  expect_equal(median(dist), rbind(c(a = 0, b = 0), c(a = 1, b = 2)))
  expect_equal(unname(variance(dist)), rbind(c(6, 6), c(5 / 3, 5 / 3)))
  # A vector and matrix are one distribution
  expect_length(dist_multivariate_t(3, c(1, 2), diag(2)), 1L)
  expect_identical(dim(mean(dist_multivariate_t(3, sigma = 1))), c(1L, 1L))
  expect_error(dist_multivariate_t(3), "sigma")
  expect_error(dist_multivariate_t(3, c(1, 2), diag(1)), "same number of variates")
  expect_error(dist_multivariate_t(-1, c(1, 2), diag(2)), "positive")
  # Missing distributions
  expect_identical(is.na(dist_multivariate_t(3, list(c(1, 2), NA), diag(2))), c(FALSE, TRUE))
})

test_that("cdf() and quantile() of the multivariate t agree with its density()", {
  skip_if_not_installed("mvtnorm")
  # Uncorrelated variates are each below `mu` with probability 1/4 together
  dist <- dist_multivariate_t(3, mu = list(c(3, -1)), sigma = list(diag(2)))
  expect_equal(cdf(dist, cbind(3, -1)), 0.25, tolerance = 1e-3)
  # The marginal distributions are univariate t distributions
  expect_equal(cdf(dist, cbind(2, Inf)), stats::pt(-1, 3), tolerance = 1e-3)

  # `cdf()` integrates the density
  f <- function(x, y) density(dist, cbind(x, y))
  p <- stats::integrate(Vectorize(function(y) {
    stats::integrate(Vectorize(function(x) f(x, y)), -Inf, 2, rel.tol = 1e-3)$value
  }), -Inf, -2, rel.tol = 1e-3)$value
  expect_equal(cdf(dist, cbind(2, -2)), p, tolerance = 5e-3)

  q <- quantile(dist, 0.6, kind = "equicoordinate")
  expect_equal(cdf(dist, q), 0.6, tolerance = 5e-3)
})

test_that("quantile() and hilo() of the multivariate t are marginal by default", {
  d <- dist_multivariate_t(mu = list(c(1, 2)), sigma = list(diag(c(4, 1))), df = 5)
  expect_equal(quantile(d, 0.1), quantile(d, 0.1, kind = "marginal"))
  h <- hilo(d, 80)
  expect_equal(h[[1]], hilo(dist_student_t(5, 1, 2), 80))
  expect_equal(h[[2]], hilo(dist_student_t(5, 2, 1), 80))
})

test_that("generate() of multivariate t draws in the same order as mvtnorm", {
  skip_if_not_installed("mvtnorm")
  s <- matrix(c(4, 2, 2, 3), 2)
  mu <- list(c(1, 2), c(0, 0), c(5, 5))
  sigma <- list(s, s * 2, s)
  df <- c(3, Inf, 8)
  times <- c(3, 2, 1)
  dist <- dist_multivariate_t(df, mu, sigma)
  set.seed(1)
  g <- generate(dist, list(times))
  set.seed(1)
  expect_equal(g, lapply(1:3, function(i) mvtnorm::rmvt(times[i], sigma[[i]], df[i], mu[[i]])))

  expect_equal(lapply(generate(dist, list(c(0, 2, 0))), dim), list(c(0L, 2L), c(2L, 2L), c(0L, 2L)))
})
