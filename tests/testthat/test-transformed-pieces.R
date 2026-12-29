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
  expect_equal(point_mass_at(x, c(0.99, 1, 2)), c(0, mass, 0))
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
  expect_no_warning(p <- cdf(abs(dist_inflated(dist_normal(), 0.2)), 1))
  expect_equal(p, 0.2 + 0.8 * (2 * pnorm(1) - 1))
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

test_that("quantile() of non-monotonic transformations", {
  p <- c(1e-6, 0.01, 0.3, 0.5, 0.9, 0.999, 1 - 1e-9)
  expect_equal(quantile(dist_normal()^2, p)[[1]], qchisq(p, 1), tolerance = 1e-8)
  expect_equal(quantile(abs(dist_normal()), p)[[1]], qnorm((1 + p) / 2), tolerance = 1e-8)
  expect_equal(quantile(abs(dist_normal()), 1e-20, tail = "upper"), qnorm(5e-21, lower.tail = FALSE))
  expect_equal(quantile(dist_normal(2, 1)^2, c(0.001, 0.01))[[1]], qchisq(c(0.001, 0.01), 1, 4), tolerance = 1e-8)
  # Further into the tails than the direction is usually checked
  expect_equal(quantile(dist_normal(5, 1)^2, 1e-7), qchisq(1e-7, 1, 25), tolerance = 1e-6)
  # The limits of the support
  expect_equal(quantile(dist_normal()^2, c(0, 1))[[1]], c(0, Inf))
  expect_equal(quantile(dist_normal(10, 1)^2, c(0, 1))[[1]], c(0, Inf))
  expect_equal(quantile(sin(dist_normal()), c(0, 1), tail = "upper")[[1]], c(1, -1))

  # A point mass
  x <- transformed(dist_normal(), function(x) pmax(abs(x), 1))
  expect_equal(quantile(x, c(0.01, 0.68, 0.9))[[1]], c(1, 1, qnorm(0.95)))
  # Undefined values
  expect_equal(suppressWarnings(quantile(sqrt(dist_normal(4, 1)), 1e-6)),
    sqrt(qnorm(1e-6 * pnorm(4) + pnorm(-4), 4)), tolerance = 1e-6)
  expect_warning(q <- quantile(log(dist_normal()), 0.9), "undefined")
  expect_equal(q, NA_real_)
})

test_that("non-monotonic transformations are consistent", {
  set.seed(1)
  p <- c(0.02, 0.2, 0.5, 0.83, 0.99)
  xs <- list(
    transformed(dist_normal(), function(x) (x^2 - 1)^2),
    transformed(dist_gamma(2, 1), function(x) x^3 - 6 * x^2 + 9 * x),
    transformed(dist_normal(), function(x) 1 / x),
    transformed(dist_normal(), function(x) ifelse(x > 0.3, x - 2, x)),
    transformed(dist_normal(), function(x) x * sin(x)),
    transformed(dist_uniform(-1, 2), function(x) x^2),
    # An inverse Box-Cox transformation, with a pole at 2
    transformed(dist_normal(1.5, 0.3), function(x) sign(1 - x / 2) * abs(1 - x / 2)^-2)
  )
  for (x in xs) {
    q <- quantile(x, p)[[1]]
    expect_equal(cdf(x, q)[[1]], p)
    expect_equal(cdf(x, q, tail = "upper")[[1]], 1 - p)
    expect_equal(quantile(x, 1 - p, tail = "upper")[[1]], q)
    expect_lt(max(abs(ecdf(generate(x, 1e5)[[1]])(q) - p)), 0.01)
    mid <- quantile(x, c(0.6, 0.61))[[1]]
    expect_equal(integrate(function(at) density(x, at)[[1]], mid[1], mid[2])$value, 0.01, tolerance = 1e-5)
  }
  # All of the density, and the mean
  x <- dist_normal(1, 1)^2
  # (over the square root, as the density is infinite at 0)
  total <- function(f) integrate(function(r) 2 * r * f(r^2) * density(x, r^2)[[1]], 0, 12)$value
  expect_equal(total(function(y) 1), 1, tolerance = 1e-6)
  expect_equal(total(identity), mean(x), tolerance = 1e-6)
})

test_that("methods using quantiles of non-monotonic transformations", {
  x <- c(dist_normal()^2, exp(dist_gamma(2, 1)), dist_missing(), (dist_poisson(3) - 3)^2)
  expect_no_warning(m <- median(x))
  expect_equal(m, c(qchisq(0.5, 1), exp(qgamma(0.5, 2, 1)), NA, 1))
  expect_equal(hilo(dist_normal()^2), new_hilo(qchisq(0.025, 1), qchisq(0.975, 1), 95))
  # The most dense region of a distribution with a mode at 0
  h <- hdr(dist_normal()^2)
  expect_equal(field(h, "upper")[[1]], qchisq(0.95, 1), tolerance = 0.02)
  expect_lt(field(h, "lower")[[1]], 1e-5)
  # Two modes
  h <- hdr(sin(dist_normal(0, 3)), 50)
  expect_length(field(h, "upper")[[1]], 2L)
  # Only point masses
  expect_warning(h <- hdr(floor(dist_normal())), "point masses")
  expect_equal(field(h, "upper")[[1]], NA_real_)

  x <- c(transformed(dist_normal(), function(x) sin(5000 * x)), log(dist_normal()))
  expect_length(testthat::capture_warnings(hilo(x)), 1L)
  expect_length(testthat::capture_warnings(hdr(x)), 1L)
})

test_that("support() of non-monotonic transformations", {
  limits <- function(x) field(support(x), "lim")[[1]]
  expect_equal(limits(dist_normal()^2), c(0, Inf))
  expect_equal(limits((dist_normal() - 1)^2 + 2), c(2, Inf))
  expect_equal(limits(abs(dist_uniform(-2, 1))), c(0, 2))
  expect_equal(limits(sin(dist_normal())), c(-1, 1))
  expect_equal(limits(transformed(dist_normal(), function(x) 1 / x)), c(-Inf, Inf))
  expect_equal(limits((dist_poisson(3) - 3)^2), c(0, Inf))
  expect_equal(limits(-(dist_binomial(5, 0.5) - 3)^2), c(-9, 0))
  # Inf - Inf at the limit
  expect_equal(limits(transformed(dist_normal(), function(x) x^2 - x)), c(-0.25, Inf))
  # Limits are only included if they are reached
  x <- c(dist_normal()^2, transformed(dist_normal(), function(x) exp(-x^2)), abs(dist_uniform(-2, 1)))
  expect_equal(format(support(x)), c("[0,Inf)", "(0,1]", "[0,2]"))

  # Unknown
  expect_equal(limits(transformed(dist_normal(), function(x) x * sin(x))), c(NA_real_, NA_real_))
  expect_equal(limits(transformed(dist_normal(), function(x) sin(5000 * x))), c(NA_real_, NA_real_))
})

test_that("the search for pieces is shared by all distributions", {
  evaluated <- 0
  g <- function(x) {
    evaluated <<- evaluated + length(x)
    x^2
  }
  search_pieces(dist_normal(), g)
  once <- evaluated
  evaluated <- 0
  search <- search_pieces(dist_normal(seq(-1, 1, length.out = 1000)), g)
  expect_lt(evaluated, 5 * once)
  expect_equal(range(search$size), c(2, 2))

  # Distributions with different scales and locations
  mu <- c(0, 0.01, 1, -3, 1e4, 1e6, 0)
  sigma <- c(1, 1e-3, 20, 0.05, 1, 1e-2, 1e6)
  x <- dist_normal(mu, sigma)
  y <- (mu + sigma)^2
  expect_equal(diag(do.call(cbind, cdf(x^2, y))), pnorm(sqrt(y), mu, sigma) - pnorm(-sqrt(y), mu, sigma))
  # These are the same as for each distribution by itself
  x <- transformed(x[1:4], function(x) sin(3 * x) + x / 10)
  single <- function(f, ...) vapply(1:4, function(i) f(x[i], ...), numeric(1L))
  expect_equal(quantile(x, 0.3), single(quantile, 0.3))
  expect_equal(cdf(x, 0.2), single(cdf, 0.2))

  # Heavy tails, and different families
  x <- c(dist_cauchy(0, c(0.01, 1, 50)), dist_student_t(2), dist_gamma(2, 1), dist_beta(2, 3))
  p <- function(q) c(pcauchy(q, 0, c(0.01, 1, 50)), pt(q, 2), pgamma(q, 2, 1), pbeta(q, 2, 3))
  expect_equal(cdf(x^2, 0.49), p(0.7) - p(-0.7))
  # Those which are too wide to resolve don't prevent others
  expect_warning(p <- cdf(sin(dist_normal(0, c(1, 1e7))), 0.5), "accurately")
  expect_equal(p, c(cdf(sin(dist_normal()), 0.5), NA))

  # A point mass is only for the distributions that have it in their range
  x <- transformed(dist_normal(c(0, 100, 5), c(1, 1, 0.01)), function(x) pmax(abs(x), 1))
  expect_equal(density(x, 1), c(Inf, 0, 0))
  expect_equal(point_mass_at(x, 1), c(pnorm(1) - pnorm(-1), 0, 0))
})

test_that("density() and support() at the ends of the range", {
  # The point at -1 is the limit of a truncated distribution
  x <- dist_truncated(dist_normal(0.5), -1, 2)
  y <- 1 - 1e-6
  expect_equal(density(x^2, y), (density(x, -sqrt(y)) + density(x, sqrt(y))) / (2 * sqrt(y)), tolerance = 1e-6)
  expect_true(is.finite(density(x^2, 1)))
  limits <- function(x) field(support(x), "lim")[[1]]
  # The turning point or pole is in the far tails
  expect_equal(limits(dist_normal(20, 1)^2), c(0, Inf))
  expect_equal(limits(transformed(dist_normal(3, 0.2), function(x) 1 / x)), c(-Inf, Inf))
  # or further away
  x <- dist_normal(c(100, 1e4, -300), c(1, 0.1, 2))
  expect_equal(field(support(x^2), "lim"), rep(list(c(0, Inf)), 3))
  expect_equal(field(support(transformed(x, function(x) 1 / x)), "lim"), rep(list(c(-Inf, Inf)), 3))
  expect_equal(field(support(sin(x)), "lim"), rep(list(c(-1, 1)), 3))
  expect_equal(limits(dist_gamma(1e4, 1)^2), c(0, Inf))
})

test_that("density() at jumps and point masses of the limits", {
  # The pole is found exactly, so has an infinite value next to a finite one
  for (pole in c(1, 0.5, -1.19)) {
    x <- transformed(dist_normal(0.5, 0.4), function(x) 1 / (x - pole))
    y <- c(-5, -1, 0.7, 2)
    expect_equal(density(x, y)[[1]], dnorm(pole + 1 / y, 0.5, 0.4) / y^2, tolerance = 1e-6)
  }

  # Limits that are included, although they are from an infinite limit
  closed <- function(x) field(support(x), "closed")[[1]]
  x <- dist_transformed(dist_normal(), function(x) pmax(x, 0))
  expect_equal(density(x, c(-1, 0, 1))[[1]], c(0, Inf, dnorm(1)))
  expect_equal(closed(x), c(TRUE, FALSE))
  x <- dist_transformed(dist_poisson(3), function(x) pmin(x, 2))
  expect_equal(density(x, 1:3)[[1]], c(dpois(1, 3), ppois(1, 3, lower.tail = FALSE), 0))
  expect_equal(closed(x), c(TRUE, TRUE))
  # and those that aren't
  x <- dist_transformed(dist_normal(), exp)
  expect_equal(density(x, 0), 0)
  expect_equal(closed(x), c(FALSE, FALSE))
})

test_that("narrow components of mixtures are found", {
  narrow <- dist_normal(0.5, 1e-4)
  x <- dist_mixture(dist_normal(), narrow, weights = c(0.9, 0.1))
  f <- function(x) abs(x - 0.5)
  p <- function(q) 0.9 * (pnorm(0.5 + q) - pnorm(0.5 - q)) + 0.1 * (2 * pnorm(q, 0, 1e-4) - 1)
  y <- c(1e-5, 1e-4, 1)
  expect_equal(cdf(transformed(x, f), y)[[1]], p(y))
})

test_that("point masses are found for any family", {
  # Zero-inflated distributions with a point mass of `pi` at `at`
  env <- list2env(list(
    dzi = function(x, pi, at) pi * (x == at) + (1 - pi) * dnorm(x),
    pzi = function(q, pi, at) pi * (q >= at) + (1 - pi) * pnorm(q),
    qzi = function(p, pi, at) {
      below <- (1 - pi) * pnorm(at)
      x <- qnorm(pmin(ifelse(p <= below, p, pmax(p - pi, below)) / (1 - pi), 1))
      ifelse(p > below & p <= below + pi, at, x)
    },
    rzi = function(n, pi, at) ifelse(runif(n) < pi, at, rnorm(n))
  ))
  zi <- function(pi, at = 0) dist_wrap("zi", pi = pi, at = at, package = env)
  has_point_mass <- function(x) seq_along(x) %in% point_mass_parts(x)$id
  expect_equal(has_point_mass(zi(c(0, 0.001, 0.1, 0.9), 0.7)), c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(has_point_mass(zi(0.01, c(-3, -1, 0, 1.23, 50))), rep(TRUE, 5))

  # Continuous distributions, with kinks, poles, bounds and heavy tails
  x <- c(
    dist_normal(c(0, 1e6, 0), c(1, 1, 1e-12)), dist_uniform(0, 1), dist_laplace(0, 1),
    dist_gamma(c(0.05, 2), 1), dist_beta(c(0.5, 2), c(0.5, 0.33)), dist_cauchy(0, 1),
    dist_wrap("norm"), dist_truncated(dist_normal(), 5, 8), exp(dist_normal()),
    dist_missing(), dist_multivariate_normal(list(1:2), list(diag(2)))
  )
  expect_equal(has_point_mass(x), rep(FALSE, length(x)))
  x <- c(
    dist_normal(1, 0), dist_degenerate(c(0, 1.5)), dist_sample(list(rnorm(10))),
    exp(dist_poisson(3)), dist_transformed(dist_normal(), function(x) pmax(x, 0)),
    dist_mixture(dist_normal(), dist_degenerate(1e6), weights = c(0.99, 0.01)),
    dist_convolved(dist_inflated(dist_normal(), 0.1), dist_poisson(2))
  )
  expect_equal(has_point_mass(x), rep(TRUE, length(x)))
  # Distributions on the integers aren't split
  expect_false(has_point_mass(dist_poisson(3)))
  x <- dist_inflated(dist_normal(), 0.1)
  expect_equal(has_point_mass(c(x, dist_inflated(dist_normal(), 0))), c(TRUE, FALSE))
  expect_equal(has_point_mass(dist_truncated(x, c(-1, 1), 2)), c(TRUE, FALSE))
  expect_false(has_point_mass(dist_convolved(x, dist_exponential(1))))
  # A c.d.f. that is found numerically isn't smooth
  skip_if_not_installed("gk")
  expect_false(has_point_mass(dist_gk(0, 1, 0.5, 0.2)))

  # Non-monotonic transformations include this probability
  expect_equal(cdf((zi(0.1, 0.7) - 1)^2, 0.0901), 0.1 + 0.9 * (pnorm(1 + sqrt(0.0901)) - pnorm(1 - sqrt(0.0901))), tolerance = 1e-6)
  expect_equal(point_mass_at(x^2, 0), 0.1)
  skip_if_not_installed("tweedieDistr")
  expect_equal(point_mass_parts(dist_tweedie(c(1, 200), 1, 1.5))$p, cdf(dist_tweedie(c(1, 200), 1, 1.5), 0))
  expect_equal(cdf((dist_tweedie(1, 1, 1.5) - 1)^2, 1), cdf(dist_tweedie(1, 1, 1.5), 2), tolerance = 1e-6)
})
