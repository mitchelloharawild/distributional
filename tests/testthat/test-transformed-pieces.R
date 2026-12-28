no_inverse <- function(...) stop("The inverse isn't needed")
transformed <- function(dist, transform) dist_transformed(dist, transform, no_inverse)

test_that("transformations are split into monotonic pieces", {
  pieces <- transformed_pieces(dist_normal(c(0, 1)), function(x) x^2)
  expect_equal(pieces$piece_n, c(2, 2))
  expect_equal(pieces$x[pieces$end[c(1, 3)]], c(0, 0))
  expect_equal(pieces$mass, c(0.5, 0.5, pnorm(0, 1), pnorm(0, 1, lower.tail = FALSE)))
  expect_equal(pieces$unresolved, c(0, 0))

  # Turning points that are closer together than the initial grid
  pieces <- transformed_pieces(dist_uniform(0, 1), function(x) sin(2 * pi * 500 * x))
  expect_equal(pieces$piece_n, 1001)
  expect_equal(pieces$unresolved, 0)
  # Which can't all be found
  expect_gt(transformed_pieces(dist_normal(), function(x) sin(5000 * x))$unresolved, 0.1)
  expect_gt(transformed_pieces(dist_cauchy(0, 1), sin)$unresolved, 1e-5)

  # The limits of where the transformation is defined
  pieces <- transformed_pieces(dist_normal(1:2), log)
  expect_equal(pieces$undefined, pnorm(0, 1:2))
})

test_that("find_roots() finds roots together", {
  f <- function(x, i) (x - i)^3
  a <- c(-10, 0, 2.5)
  b <- c(5, 2.5, 100)
  expect_equal(find_roots(f, a, b, f(a, 1:3), f(b, 1:3))$x, 1:3, tolerance = 1e-5)
})

test_that("cdf() and density() of non-monotonic transformations are exact", {
  mu <- c(0, 0.5, 1, 2, 3)
  y <- c(1e-6, 0.01, 0.5, 1, 4, 20, 100)
  x <- dist_normal(mu, 1)^2
  for (i in seq_along(mu)) {
    expect_equal(cdf(x[i], y)[[1]], pchisq(y, 1, mu[i]^2), tolerance = 1e-10)
    expect_equal(
      cdf(x[i], y, tail = "upper")[[1]],
      pnorm(sqrt(y), mu[i], lower.tail = FALSE) + pnorm(-sqrt(y), mu[i]), tolerance = 1e-10
    )
    expect_equal(
      density(x[i], y)[[1]],
      (dnorm(sqrt(y), mu[i]) + dnorm(-sqrt(y), mu[i])) / (2 * sqrt(y)), tolerance = 1e-8
    )
  }
  expect_equal(cdf(dist_normal()^2, c(-1, 0))[[1]], c(0, 0))
  expect_equal(density(dist_normal()^2, c(-1, 0))[[1]], c(0, Inf))

  # Half-normal, and a Student t
  x <- abs(dist_normal())
  expect_equal(cdf(x, c(-1, 0, 1, 3))[[1]], c(0, 0, 2 * pnorm(c(1, 3)) - 1))
  expect_equal(density(x, c(-1, 0, 1, 3))[[1]], c(0, 2 * dnorm(c(0, 1, 3))), tolerance = 1e-8)
  # (with accurate probabilities in the upper tail)
  expect_equal(cdf(x, 10, tail = "upper") / (2 * pnorm(-10)), 1)
  expect_equal(density(abs(dist_student_t(3)), 2), 2 * dt(2, 3), tolerance = 1e-8)

  # Slow bases, and nested transformations
  expect_equal(cdf(dist_wrap("norm")^2, 1), pchisq(1, 1))
  x <- dist_transformed(dist_normal()^2, function(x) x - 1, function(x) x + 1)
  expect_equal(cdf(x, 1), pchisq(2, 1))
  expect_equal(cdf(dist_mixture(dist_normal(-1), dist_normal(1), weights = c(0.3, 0.7))^2, 2), pchisq(2, 1, 1))
})

test_that("cdf() and density() of difficult transformations", {
  # A pole, where changes of sign aren't crossings
  x <- transformed(dist_normal(), function(x) 1 / x)
  y <- c(-3, -0.2, 0, 0.2, 3)
  expect_equal(cdf(x, y)[[1]], c(pnorm(0) - pnorm(-1 / 3), pnorm(0) - pnorm(-5), 0.5, 1.5 - pnorm(5), 1.5 - pnorm(1 / 3)))
  expect_equal(density(x, c(-3, 0.2))[[1]], dnorm(c(-1 / 3, 5)) / c(9, 0.04), tolerance = 1e-8)

  # Points where it is undefined, but have no probability
  x <- transformed(dist_normal(), function(x) sin(x) / x)
  expect_equal(cdf(x, sin(1)), 2 * pnorm(-1), tolerance = 1e-10)
  x <- transformed(dist_normal(1.5, 0.3), function(x) sign(1 - x / 2) * abs(1 - x / 2)^-2)
  expect_equal(density(x, 19), dnorm(2 - 2 / sqrt(19), 1.5, 0.3) / 19^1.5, tolerance = 1e-8)

  # A jump, which is passed without being equal to 0
  x <- transformed(dist_normal(), function(x) ifelse(x > 0, x + 1, x - 1))
  expect_equal(cdf(x, c(-2, 0, 0.5, 2))[[1]], c(pnorm(-1), 0.5, 0.5, pnorm(1)))
  expect_equal(density(x, c(-2, 0, 2))[[1]], c(dnorm(1), 0, dnorm(1)), tolerance = 1e-8)

  # A flat section has a point mass
  x <- transformed(dist_normal(), function(x) pmax(abs(x), 1))
  mass <- pnorm(1) - pnorm(-1)
  expect_equal(cdf(x, c(0.99, 1, 2))[[1]], c(0, mass, pnorm(2) - pnorm(-2)))
  expect_equal(point_mass(x, c(0.99, 1, 2)), c(0, mass, 0))
  expect_equal(mean(x >= 1), 1)
  expect_equal(mean(x < 1), 0)
  # It has an infinite density, but not next to it
  expect_equal(density(x, c(0.5, 1, 1.001))[[1]], c(0, Inf, 2 * dnorm(1.001)), tolerance = 1e-8)

  # g'(x) = 0 without turning
  x <- transformed(dist_normal(), function(x) x^4 - x^3)
  expect_equal(cdf(x, 0), pnorm(1) - pnorm(0))

  # Rapid oscillation
  x <- transformed(dist_normal(), function(x) sin(200 * x))
  a <- (2 * pi * (-400:400) + pi / 6) / 200
  b <- (2 * pi * (-400:400) + 5 * pi / 6) / 200
  expect_equal(cdf(x, 0.5, tail = "upper"), sum(pnorm(b) - pnorm(a)))

  # Too rapid to be found
  expect_warning(p <- cdf(transformed(dist_normal(), function(x) sin(5000 * x)), 0.5), "accurately")
  expect_equal(p, NA_real_)
  # Point masses of the base distribution
  expect_warning(p <- cdf(abs(dist_inflated(dist_normal(), 0.2)), 1), "accurately")
  expect_equal(p, NA_real_)
})

test_that("the direction of transformations is checked in the tails", {
  expect_equal(cdf(dist_normal(2, 1)^2, 1), pnorm(1, 2) - pnorm(-1, 2))
  expect_equal(cdf(dist_normal(3, 1)^2, 0.01), pnorm(0.1, 3) - pnorm(-0.1, 3))
  # Beyond 4 standard deviations the error is negligible
  expect_equal(cdf(dist_normal(5, 1)^2, 16), pnorm(4, 5) - pnorm(-4, 5), tolerance = 3e-5)
})

test_that("monotonic transformations without an inverse", {
  expect_equal(cdf(abs(dist_normal(10, 1)), 9), pnorm(9, 10))
  expect_equal(density(abs(dist_normal(10, 1)), 9), dnorm(9, 10), tolerance = 1e-8)
  x <- floor(dist_normal())
  expect_equal(cdf(x, c(-1, 0, 0.5))[[1]], pnorm(c(0, 1, 1)))
  expect_equal(mean(x >= 0), 0.5)
  expect_equal(cdf(abs(dist_poisson(3)), 2), ppois(2, 3))
})

test_that("undefined values are consistent with the moments", {
  # Too likely to ignore, even if monotonic
  for (x in list(log(dist_normal(2, 1)), log(dist_normal())^2)) {
    expect_warning(p <- cdf(x, 0), "undefined with probability")
    expect_equal(p, NA_real_)
    expect_warning(d <- density(x, 0), "undefined with probability")
    expect_equal(d, NA_real_)
  }
  # Unlikely values are conditioned on, as with dist_truncated()
  g <- function(x) (sqrt(x) - 2)^2
  expect_warning(p <- cdf(transformed(dist_normal(4, 1), g), 0.01), "Ignoring")
  expect_equal(p, cdf(transformed(dist_truncated(dist_normal(4, 1), 0), g), 0.01))
  expect_equal(p, (pnorm(2.1^2, 4) - pnorm(1.9^2, 4)) / pnorm(4))
  # On the integers
  expect_warning(p <- cdf(log(dist_poisson(3) - 1)^2, 1), "undefined with probability")
  expect_equal(p, NA_real_)
  expect_warning(p <- cdf(sqrt(dist_poisson(10) - 1)^2, 12), "Ignoring")
  expect_equal(p, (ppois(13, 10) - ppois(0, 10)) / (1 - ppois(0, 10)))
})

test_that("vectors with non-monotonic transformations", {
  x <- c(dist_normal()^2, exp(dist_gamma(2, 1)), dist_missing(), (dist_poisson(3) - 3)^2, abs(dist_normal()), dist_normal(1)^2)
  expect_no_warning(p <- cdf(x, 2))
  expect_equal(p, c(pchisq(2, 1), pgamma(log(2), 2, 1), NA, sum(dpois(2:4, 3)), 2 * pnorm(2) - 1, pchisq(2, 1, 1)))
  expect_equal(cdf(x, c(1, 2))[[6]], pchisq(1:2, 1, 1))
  # Values paired with the distributions
  expect_equal(cdf(dist_normal(0:2)^2, list(1:3))[[1]], pchisq(1:3, 1, (0:2)^2))
  expect_equal(cdf(dist_normal()^2, c(1, NA))[[1]], c(pchisq(1, 1), NA))

  # One warning for different transformations
  x <- c(transformed(dist_normal(), function(x) sin(5000 * x)), log(dist_normal(2, 1)), sqrt(dist_normal()))
  expect_length(testthat::capture_warnings(cdf(x, c(0, 1))), 1L)
  expect_length(testthat::capture_warnings(x >= 0), 1L)
})

test_that("expensive work isn't repeated for each point", {
  evaluated <- 0
  count <- function(f) function(x) {
    evaluated <<- evaluated + length(x)
    f(x)
  }
  # Monotonic transformations are only checked for their direction
  x <- dist_transformed(dist_gamma(2, 1), count(exp), log)
  cdf(x, seq(1, 20, length.out = 500))
  expect_lt(evaluated, 100 + 500)
  # The pieces are computed once
  x <- transformed(dist_normal(), count(function(x) x^2))
  evaluated <- 0
  cdf(x, -1)
  once <- evaluated
  evaluated <- 0
  cdf(x, rep(-1, 500))
  # (other than finding the preimage of each point)
  expect_lt(evaluated, once + 2 * 500)
})
