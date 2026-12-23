test_that("dist_convolved: basic construction and format", {
  d <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2))
  expect_s3_class(d, "distribution")
  expect_match(format(d), "Gamma\\(2, 2\\) \\+ Gamma\\(2, 2\\)")
})

test_that("dist_convolved: density approximates the analytical result", {
  # Gamma(2,2) + Gamma(2,2) = Gamma(4,2) analytically
  d_conv  <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2))
  d_exact <- dist_gamma(4, 2)

  x <- c(0.5, 1, 2, 3, 4)
  approx_dens <- density(d_conv, x)
  exact_dens  <- density(d_exact, x)

  expect_equal(approx_dens, exact_dens, tolerance = 1e-3)
})

test_that("dist_convolved: CDF approximates the analytical result", {
  d_conv  <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2))
  d_exact <- dist_gamma(4, 2)

  q <- c(0.5, 1, 2, 3, 4)
  expect_equal(cdf(d_conv, q), cdf(d_exact, q), tolerance = 1e-3)
})

test_that("dist_convolved: quantile approximates the analytical result", {
  d_conv  <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2))
  d_exact <- dist_gamma(4, 2)

  p <- c(0.1, 0.25, 0.5, 0.75, 0.9)
  expect_equal(quantile(d_conv, p), quantile(d_exact, p), tolerance = 1e-2)
})

test_that("dist_convolved: generate returns correct length and type", {
  d <- dist_convolved(dist_gamma(2, 2), dist_exponential(1))
  # generate() on a distribution vector returns a list of length = length(d)
  samp <- generate(d, 100)
  expect_length(samp, 1L)       # 1 distribution in the vector
  expect_length(samp[[1]], 100L) # 100 samples from it
  expect_true(is.numeric(samp[[1]]))
})

test_that("dist_convolved: mean is exact sum of component means", {
  d <- dist_convolved(dist_gamma(2, 2), dist_exponential(3))
  # E[Gamma(2,2)] = 2/2 = 1; E[Exp(3)] = 1/3
  expect_equal(mean(d), 1 + 1/3, tolerance = 1e-10)
})

test_that("dist_convolved: variance is exact sum of component variances", {
  d <- dist_convolved(dist_gamma(2, 2), dist_exponential(3))
  # Var[Gamma(2,2)] = 2/4 = 0.5; Var[Exp(3)] = 1/9
  expect_equal(variance(d), 0.5 + 1/9, tolerance = 1e-10)
})

test_that("dist_convolved: normal sum via + uses closed-form, not convolution", {
  d <- dist_normal(0, 1) + dist_normal(0, 1)
  expect_s3_class(distributional:::dist_elem(d, 1), "dist_normal")
})

test_that("dist_convolved: + operator creates dist_convolved for other families", {
  d <- dist_gamma(2, 2) + dist_gamma(2, 3)
  expect_s3_class(distributional:::dist_elem(d, 1), "dist_convolved")
})

test_that("dist_convolved: subtraction via - works", {
  # X - Y = X + (-Y); test that it constructs without error
  d <- dist_normal(5, 1) - dist_normal(0, 1)
  # E[N(5,1) - N(0,1)] = 5; Var = 1 + 1 = 2
  # Using analytical result (normal - normal = normal)
  expect_s3_class(distributional:::dist_elem(d, 1), "dist_normal")
})

test_that("dist_convolved: subtraction of non-normal distributions", {
  # Gamma - Gamma is not analytically simple; should give a dist_convolved
  d <- dist_gamma(4, 1) - dist_gamma(2, 1)
  expect_s3_class(distributional:::dist_elem(d, 1), "dist_convolved")

  # Mean: E[Gamma(4,1)] - E[Gamma(2,1)] = 4 - 2 = 2
  expect_equal(mean(d), 2, tolerance = 1e-10)
})

test_that("dist_convolved: works with mixed distribution families", {
  skip_unless_r(">= 4.3.0")

  d <- dist_normal(0, 1) + dist_exponential(1)
  expect_s3_class(distributional:::dist_elem(d, 1), "dist_convolved")
  # Mean = 0 + 1 = 1
  expect_equal(mean(d), 1, tolerance = 1e-10)
})

test_that("dist_convolved: vectorises over pairs", {
  d <- dist_convolved(
    dist_gamma(c(2, 3), c(2, 1)),
    dist_gamma(c(2, 1), c(2, 1))
  )
  expect_length(d, 2L)
  expect_s3_class(d, "distribution")
})

test_that("dist_convolved: invalid arguments are rejected", {
  expect_error(dist_convolved(1, dist_normal()))
})

test_that("dist_convolved: family returns 'convolved'", {
  d <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2))
  expect_equal(family(d), "convolved")
  expect_equal(
    family(d, recursive = TRUE),
    list(list(family = "convolved", dist = list("gamma", "gamma")))
  )
})

test_that("dist_convolved: transformed distribution + distribution works", {
  skip_unless_r(">= 4.3.0")

  # dist_lognormal is a dist_transformed internally; adding another dist
  # should produce a dist_convolved
  d <- dist_lognormal(0, 1) + dist_exponential(1)
  expect_s3_class(distributional:::dist_elem(d, 1), "dist_convolved")
  # Mean of lognormal(0,1) = exp(0.5); mean of Exp(1) = 1
  expect_equal(mean(d), exp(0.5) + 1, tolerance = 1e-10)
})

# ---------------------------------------------------------------------------
# k-way convolution tests
# ---------------------------------------------------------------------------

test_that("dist_convolved: explicit 3-arg construction works", {
  d3 <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2), dist_gamma(2, 2))
  raw <- distributional:::dist_elem(d3, 1L)
  expect_s3_class(raw, "dist_convolved")
  expect_length(raw[["dist"]][[1L]], 3L)
})

test_that("dist_convolved: requires at least two distributions", {
  expect_error(dist_convolved(dist_gamma(2, 2)), "at least two")
})

test_that("dist_convolved: k-way chaining produces a flat dist_convolved", {
  d3 <- dist_gamma(2, 2) + dist_gamma(3, 1) + dist_lognormal(0, 1)
  raw <- distributional:::dist_elem(d3, 1L)
  expect_s3_class(raw, "dist_convolved")
  # Flattening happens at construction: 3 components, not a nested 2+1
  expect_length(raw[["dist"]][[1L]], 3L)
})

test_that("dist_convolved: k-way format lists all components", {
  d3 <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2), dist_gamma(2, 2))
  expect_match(format(d3), "Gamma\\(2, 2\\) \\+ Gamma\\(2, 2\\) \\+ Gamma\\(2, 2\\)")
})

test_that("dist_convolved: 3-way density matches Gamma(6,2) analytically", {
  # Gamma(2,2) + Gamma(2,2) + Gamma(2,2) = Gamma(6,2)
  d_conv  <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2), dist_gamma(2, 2))
  d_exact <- dist_gamma(6, 2)

  x <- c(1, 2, 3, 4, 5)
  expect_equal(density(d_conv, x), density(d_exact, x), tolerance = 1e-2)
})

test_that("dist_convolved: 3-way CDF matches Gamma(6,2) analytically", {
  d_conv  <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2), dist_gamma(2, 2))
  d_exact <- dist_gamma(6, 2)

  q <- c(1, 2, 3, 4, 5)
  expect_equal(cdf(d_conv, q), cdf(d_exact, q), tolerance = 1e-2)
})

test_that("dist_convolved: k-way mean is exact sum of all component means", {
  # E[Gamma(2,2)] = 1; three of them => mean = 3
  d3 <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2), dist_gamma(2, 2))
  expect_equal(mean(d3), 3, tolerance = 1e-10)

  skip_unless_r(">= 4.3.0")

  # 4-way with mixed families
  d4 <- dist_gamma(2, 2) + dist_exponential(2) + dist_normal(1, 1) + dist_gamma(3, 1)
  expected_mean <- 1 + 0.5 + 1 + 3  # 1 + 1/2 + 1 + 3/1
  expect_equal(mean(d4), expected_mean, tolerance = 1e-10)
})

test_that("dist_convolved: k-way variance is exact sum of component variances", {
  # Var[Gamma(2,2)] = 2/4 = 0.5; three of them => var = 1.5
  d3 <- dist_convolved(dist_gamma(2, 2), dist_gamma(2, 2), dist_gamma(2, 2))
  expect_equal(variance(d3), 1.5, tolerance = 1e-10)
})

test_that("dist_convolved: chaining is associative in output", {
  # (d1 + d2) + d3 vs d1 + (d2 + d3) should give the same mean and density
  d_left  <- (dist_gamma(2, 2) + dist_gamma(3, 1)) + dist_lognormal(0, 1)
  d_right <- dist_gamma(2, 2) + (dist_gamma(3, 1) + dist_lognormal(0, 1))

  expect_equal(mean(d_left), mean(d_right), tolerance = 1e-10)
  expect_equal(density(d_left, 3), density(d_right, 3), tolerance = 1e-3)
})

# ---------------------------------------------------------------------------
# Analytical convolution identities: FFT approximation accuracy
# ---------------------------------------------------------------------------

test_that("dist_convolved: Normal + Normal FFT approximates Normal(mu1+mu2, sqrt(s1^2+s2^2))", {
  # Force the FFT path by calling dist_convolved() directly.
  # N(1, 1) + N(2, 1.5) = N(3, sqrt(1 + 2.25)) = N(3, sqrt(3.25))
  d_conv  <- dist_convolved(dist_normal(1, 1), dist_normal(2, 1.5))
  d_exact <- dist_normal(3, sqrt(3.25))

  x <- c(0, 1, 3, 5, 7)
  expect_equal(density(d_conv, x), density(d_exact, x), tolerance = 1e-3)
  expect_equal(cdf(d_conv, x),     cdf(d_exact, x),     tolerance = 1e-3)

  p <- c(0.1, 0.25, 0.5, 0.75, 0.9)
  expect_equal(quantile(d_conv, p), quantile(d_exact, p), tolerance = 1e-2)
})

test_that("dist_convolved: Exponential + Exponential approximates Gamma(2, rate)", {
  # Exp(lambda) + Exp(lambda) = Gamma(shape = 2, rate = lambda)
  lambda  <- 3
  d_conv  <- dist_convolved(dist_exponential(lambda), dist_exponential(lambda))
  d_exact <- dist_gamma(2, lambda)

  # Avoid x values very close to 0 where density is small and relative error inflates
  x <- c(0.2, 0.4, 0.7, 1.0, 1.5)
  expect_equal(density(d_conv, x), density(d_exact, x), tolerance = 1e-2)
  expect_equal(cdf(d_conv, x),     cdf(d_exact, x),     tolerance = 1e-2)

  p <- c(0.1, 0.25, 0.5, 0.75, 0.9)
  expect_equal(quantile(d_conv, p), quantile(d_exact, p), tolerance = 1e-2)
})

test_that("dist_convolved: mass is preserved when component scales differ", {
  # The lognormal is narrow (sd ~ 0.01) relative to the grid step of the
  # uniform, so discretising densities rather than masses loses most of it.
  d <- dist_convolved(dist_lognormal(0, 0.01), dist_uniform(0, 1000))
  expect_warning(dens <- density(d, c(100, 500, 900)), "too coarse")
  expect_equal(dens, list(rep(1e-3, 3)), tolerance = 1e-2)
  expect_warning(expect_equal(cdf(d, 500), 0.4995, tolerance = 1e-2), "too coarse")
})

test_that("dist_convolved: Chi-squared + Chi-squared approximates Chi-squared(k1 + k2)", {
  # chi^2(k1) + chi^2(k2) = chi^2(k1 + k2)
  d_conv  <- dist_convolved(dist_chisq(4), dist_chisq(6))
  d_exact <- dist_chisq(10)

  x <- c(2, 5, 8, 12, 18)
  expect_equal(density(d_conv, x), density(d_exact, x), tolerance = 1e-3)
  expect_equal(cdf(d_conv, x),     cdf(d_exact, x),     tolerance = 1e-3)

  p <- c(0.1, 0.25, 0.5, 0.75, 0.9)
  expect_equal(quantile(d_conv, p), quantile(d_exact, p), tolerance = 1e-2)
})

# ---------------------------------------------------------------------------
# Support type: discrete and mixed convolutions
# ---------------------------------------------------------------------------

test_that("dist_convolved: sums of lattice distributions are exact", {
  # Poisson(2) + Poisson(3) = Poisson(5)
  d <- dist_convolved(dist_poisson(2), dist_poisson(3))
  expect_equal(density(d, 0:8), list(dpois(0:8, 5)))
  expect_equal(cdf(d, 0:8), list(ppois(0:8, 5)))
  expect_equal(quantile(d, c(0.1, 0.5, 0.9)), list(qpois(c(0.1, 0.5, 0.9), 5)))

  # Binomial(3, p) + Binomial(2, p) = Binomial(5, p)
  b <- dist_convolved(dist_binomial(3, 0.4), dist_binomial(2, 0.4))
  expect_equal(density(b, 0:5), list(dbinom(0:5, 5, 0.4)))
  expect_equal(cdf(b, 0:5), list(pbinom(0:5, 5, 0.4)))

  # Bernoulli(p) + Bernoulli(p) = Binomial(2, p)
  bb <- dist_convolved(dist_bernoulli(0.4), dist_bernoulli(0.4))
  expect_equal(density(bb, 0:2), list(dbinom(0:2, 2, 0.4)))
})

test_that("dist_convolved: lattice density is zero away from the lattice", {
  d <- dist_convolved(dist_poisson(2), dist_poisson(3))
  expect_equal(density(d, c(-1, 2.5, 4.5)), list(c(0, 0, 0)))
  # The cdf is a step function
  expect_equal(cdf(d, c(-0.5, 2.5)), list(c(0, ppois(2, 5))))
})

test_that("dist_convolved: k-way sums of lattice distributions are exact", {
  d <- dist_convolved(dist_poisson(1), dist_poisson(2), dist_poisson(3))
  expect_equal(density(d, 0:8), list(dpois(0:8, 6)))
})

test_that("dist_convolved: differences of lattice distributions are exact", {
  # Skellam distribution
  d <- dist_poisson(2) - dist_poisson(3)
  expect_equal(
    density(d, -1),
    sum(dpois(0:100, 2) * dpois(1:101, 3)),
    tolerance = 1e-8
  )
})

test_that("dist_convolved: mixed discrete and continuous sums are correct", {
  d <- dist_convolved(dist_poisson(3), dist_normal(0, 1))
  atoms <- 0:60
  expect_equal(
    cdf(d, 3), sum(dpois(atoms, 3) * pnorm(3 - atoms)),
    tolerance = 1e-5
  )
  expect_equal(
    density(d, 3), sum(dpois(atoms, 3) * dnorm(3 - atoms)),
    tolerance = 1e-5
  )
})

test_that("dist_convolved: discrete convolution doesn't warn about non-integers", {
  expect_no_warning(density(dist_convolved(dist_poisson(2), dist_poisson(3)), 5))
  expect_no_warning(cdf(dist_poisson(3) + dist_normal(0, 1), 3))
})

test_that("dist_convolved: support is derived from the components", {
  # Discrete support, unbounded above
  d <- dist_convolved(dist_poisson(2), dist_poisson(3))
  expect_equal(field(support(d), "lim")[[1]], c(0, Inf))
  expect_true(is.integer(field(support(d), "x")[[1]]))
  expect_equal(quantile(d, 1), Inf)

  # Discrete support, bounded
  b <- dist_convolved(dist_binomial(3, 0.4), dist_binomial(2, 0.4))
  expect_equal(field(support(b), "lim")[[1]], c(0, 5))
  expect_equal(quantile(b, 1), 5)

  # A continuous component makes the sum continuous
  m <- dist_convolved(dist_poisson(3), dist_normal(0, 1))
  expect_equal(field(support(m), "lim")[[1]], c(-Inf, Inf))
  expect_true(is.double(field(support(m), "x")[[1]]))

  # Support limits are the sum of the component limits, not the grid edge
  e <- dist_convolved(dist_exponential(1), dist_exponential(1))
  expect_equal(field(support(e), "lim")[[1]], c(0, Inf))
})

test_that("dist_convolved: lattice components off the integer lattice are approximated", {
  # The support of 0.5 * Pois(1) isn't on the integers, so the sum is
  # convolved on a grid (without first trying the integer lattice)
  d <- dist_convolved(0.5 * dist_poisson(1), dist_poisson(1))
  expect_no_warning(p <- cdf(d, 1.75))
  # Approximated on the grid, so accurate away from the atoms
  expect_equal(
    p,
    sum(outer(dpois(0:40, 1), dpois(0:40, 1))[outer(0.5 * (0:40), 0:40, `+`) <= 1.75]),
    tolerance = 1e-4
  )
})

test_that("dist_convolved: transformed components on a coarser integer lattice are exact", {
  # The atoms of 2 * Pois(1) are the even integers, which are on the lattice
  d <- dist_convolved(2 * dist_poisson(1), dist_poisson(1))
  expect_no_warning(p <- cdf(d, 3.5))
  pmf <- outer(dpois(0:40, 1), dpois(0:40, 1))
  k <- outer(2 * (0:40), 0:40, `+`)
  expect_equal(p, sum(pmf[k <= 3]))
  expect_equal(density(d, 3), sum(pmf[k == 3]))
})

test_that("dist_convolved: exponential sums are accurate in the tails", {
  # Exp(1) + Exp(1) = Gamma(2, 1)
  d <- dist_convolved(dist_exponential(1), dist_exponential(1))
  expect_equal(density(d, c(0.05, 1, 5)), list(dgamma(c(0.05, 1, 5), 2, 1)),
               tolerance = 1e-3)
  expect_equal(quantile(d, 1e-4), qgamma(1e-4, 2, 1), tolerance = 1e-2)
})

# ---------------------------------------------------------------------------
# Vectors of several convolutions
# ---------------------------------------------------------------------------

test_that("dist_convolved: vectors of convolutions pair components by position", {
  d <- dist_convolved(dist_gamma(c(2, 3, 4), 2), dist_gamma(2, c(2, 2, 2)))
  exact <- dist_gamma(c(4, 5, 6), 2)
  expect_length(d, 3L)
  expect_equal(format(d)[2], "Gamma(3, 2) + Gamma(2, 2)")

  expect_equal(density(d, 2), density(exact, 2), tolerance = 1e-3)
  expect_equal(cdf(d, c(1, 2, 3)), cdf(exact, c(1, 2, 3)), tolerance = 1e-3)
  expect_equal(cdf(d, 2, tail = "upper"), cdf(exact, 2, tail = "upper"), tolerance = 1e-3)
  expect_equal(quantile(d, 0.3), quantile(exact, 0.3), tolerance = 1e-2)
  expect_equal(mean(d), mean(exact))
  expect_equal(variance(d), variance(exact))

  # Mapped arguments
  expect_equal(density(d, c(1, 2)), density(exact, c(1, 2)), tolerance = 1e-3)
  expect_equal(quantile(d, c(0.2, 0.8)), quantile(exact, c(0.2, 0.8)), tolerance = 1e-2)
})

test_that("dist_convolved: vectors mixing components and lattice sums", {
  d <- c(
    dist_convolved(dist_poisson(2), dist_poisson(3)),
    dist_convolved(dist_gamma(2, 2), dist_exponential(1)),
    dist_convolved(dist_binomial(5, 0.5), dist_poisson(1), dist_binomial(3, 0.2))
  )
  expect_equal(density(d[1], 5), dpois(5, 5))
  expect_equal(density(d, 5)[1], dpois(5, 5))
  expect_equal(
    density(d, 3),
    c(density(d[1], 3), density(d[2], 3), density(d[3], 3))
  )
  expect_equal(
    cdf(d, list(c(4, 1, 6)))[[1]],
    c(cdf(d[1], 4), cdf(d[2], 1), cdf(d[3], 6))
  )
  expect_equal(
    quantile(d, 0.5),
    c(quantile(d[1], 0.5), quantile(d[2], 0.5), quantile(d[3], 0.5))
  )
  expect_equal(mean(d), c(5, 2, 4.1))
  expect_equal(vec_size(support(d)), 3L)
  expect_true(is.integer(vctrs::field(support(d), "x")[[1]]))
  expect_false(is.integer(vctrs::field(support(d), "x")[[2]]))

  samp <- generate(d, list(c(2, 3, 4)))
  expect_equal(lengths(samp), c(2L, 3L, 4L))
})
