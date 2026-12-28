test_that("is.na() on <dist>[[1]] (#29)", {
  x <- c(dist_normal(0,1), NA)
  expect_equal(
    is.na(x),
    c(FALSE, TRUE)
  )

  expect_equal(
    is.na(x[[1]]),
    FALSE
  )

  expect_equal(
    is.na(x[[2]]),
    TRUE
  )
})

test_that("(log_)likelihood() uses the rows of multivariate samples (#178)", {
  # Expect the likelihood of `at` to be that of its rows' log densities `ld`
  expect_likelihood <- function(dist, at, ld) {
    expect_equal(log_likelihood(dist, list(at)), sum(ld))
    expect_equal(likelihood(dist, list(at), log = TRUE), sum(ld))
    expect_equal(likelihood(dist, list(at)), exp(sum(ld)))
  }

  prob <- c(0.3, 0.5, 0.2)
  at <- rbind(c(4, 0, 0), c(1, 1, 2), c(0, 3, 1))
  multinomial <- dist_multinomial(size = 4, prob = list(prob))
  expect_likelihood(multinomial, at, apply(at, 1, dmultinom, prob = prob, log = TRUE))
  # A single draw, no draws, and a draw outside of the support
  expect_likelihood(multinomial, at[1, , drop = FALSE], 4 * log(0.3))
  expect_likelihood(multinomial, at[0, ], 0)
  expect_likelihood(multinomial, rbind(at, c(1, 1, 1)), -Inf)

  # The values must be separated into draws
  for (bad in list(c(4, 0, 0), at[, 1:2], as.data.frame(at))) {
    expect_error(likelihood(multinomial, list(bad)), "matrix with 3 columns")
    expect_error(log_likelihood(multinomial, list(bad)), "matrix with 3 columns")
  }

  # A point mass
  expect_equal(likelihood(dist_degenerate(list(c(1, 2))), list(rbind(1:2, 1:2))), 1)

  skip_if_not_installed("mvtnorm")
  mu <- c(1, 2)
  sigma <- matrix(c(4, 2, 2, 3), 2)
  at <- rbind(c(1, 2), c(0, 5), c(-1, 1))
  normal <- dist_multivariate_normal(list(mu), list(sigma))
  ld <- mvtnorm::dmvnorm(at, mu, sigma, log = TRUE)
  expect_likelihood(normal, at, ld)
  expect_likelihood(dist_mixture(normal, normal, weights = c(0.4, 0.6)), at, ld)
  expect_likelihood(
    dist_multivariate_t(5, list(mu), list(sigma)), at,
    mvtnorm::dmvt(at, mu, sigma, df = 5, log = TRUE)
  )
  expect_identical(log_likelihood(normal, list(rbind(at, NA))), NA_real_)

  # Samples are paired with distributions of any number of variates
  dist <- c(
    dist_multivariate_normal(list(mu, c(3, 4)), list(sigma)),
    NA, multinomial, dist_normal()
  )
  expect_equal(
    log_likelihood(dist, list(at, at[1:2, ], at, rbind(c(4, 0, 0)), 1:3)),
    c(
      sum(ld), sum(mvtnorm::dmvnorm(at[1:2, ], c(3, 4), sigma, log = TRUE)),
      NA, 4 * log(0.3), sum(dnorm(1:3, log = TRUE))
    )
  )

  skip_if_not_installed("LaplacesDemon")
  # Dirichlet(1, 1, 1) is uniform, with density gamma(3)
  at <- rbind(c(0.2, 0.3, 0.5), c(0.1, 0.1, 0.8))
  expect_likelihood(dist_dirichlet(list(c(1, 1, 1))), at, rep(log(2), 2))
})

test_that("(log_)likelihood() uses the values of univariate samples (#178)", {
  # The values of a matrix are all draws, as they are for density()
  x <- matrix(1:4, 2)
  expect_equal(likelihood(dist_normal(), list(x)), prod(dnorm(1:4)))
  expect_equal(log_likelihood(dist_normal(), list(x)), sum(dnorm(1:4, log = TRUE)))

  # Only the density function is needed
  dfoo <- function(x, log = FALSE) dnorm(x, log = log)
  dist <- dist_wrap("foo", package = environment())
  expect_equal(likelihood(dist, list(1:3)), prod(dnorm(1:3)))
  expect_equal(log_likelihood(dist, list(1:3)), sum(dnorm(1:3, log = TRUE)))
})

test_that("the default `mu` is zero for each variate of `sigma` (#181)", {
  constructors <- list(
    dist_multivariate_normal,
    function(...) dist_multivariate_t(5, ...)
  )
  for (dist_mv in constructors) {
    expect_equal(dist_mv(sigma = 1), dist_mv(0, diag(1)))
    # `sigma` has no default
    expect_error(dist_mv(), "`sigma`")
    expect_error(dist_mv(mu = c(1, 2)), "`sigma`")
    # One distribution, from a list or matrix
    sigma <- matrix(c(4, 2, 2, 3), 2)
    expect_equal(dist_mv(sigma = list(sigma)), dist_mv(c(0, 0), sigma))
    expect_equal(dist_mv(sigma = sigma), dist_mv(c(0, 0), sigma))
    # Several distributions, with the same or different numbers of variates
    expect_equal(
      dist_mv(sigma = list(sigma, diag(2))),
      dist_mv(matrix(0, 2, 2), list(sigma, diag(2)))
    )
    expect_equal(
      dist_mv(sigma = list(sigma, NA, diag(3), 2)),
      dist_mv(list(c(0, 0), NA, c(0, 0, 0), 0), list(sigma, NA, diag(3), 2))
    )
    expect_length(dist_mv(sigma = list()), 0L)
    # The variate names of `sigma` are kept
    dimnames(sigma) <- list(c("a", "b"), c("a", "b"))
    expect_equal(mean(dist_mv(sigma = sigma)), cbind(a = 0, b = 0))
    # A `mu` which is given isn't expanded, even if it's the same as the default
    expect_error(dist_mv(mu = 0, sigma = diag(2)), "same number of variates")
  }
  # `sigma` is recycled over `df`
  expect_equal(
    dist_multivariate_t(3:4, sigma = diag(2)),
    dist_multivariate_t(3:4, c(0, 0), diag(2))
  )

  skip_if_not_installed("mvtnorm")
  expect_equal(
    density(dist_multivariate_normal(sigma = list(diag(2))), cbind(0, 0)),
    1 / (2 * pi)
  )
})
