test_that("Truncated Normal distributions", {
  dist <- dist_truncated(dist_normal(0, 1), -5, 5)

  # format
  expect_equal(format(dist), sprintf("%s[-5,5]", format(dist_normal(0,1))))

  # quantiles
  expect_equal(
    quantile(dist, 0.1),
    -1.28155025885944 #dput(extraDistr::qtnorm(0.1, 0, 1, -5, 5))
  )
  expect_equal(
    quantile(dist, 0.5),
    -1.39145821233588e-16 #dput(extraDistr::qtnorm(0.5, 0, 1, -5, 5))
  )

  # pdf
  expect_equal(
    density(dist, 0),
    0.398942509116427, #dput(extraDistr::dtnorm(0, 0, 1, -5, 5))
  )
  expect_equal(
    density(dist, 3),
    0.00443185095273209, #dput(extraDistr::dtnorm(3, 0, 1, -5, 5))
  )

  # cdf
  expect_equal(cdf(dist, 0), 0.5)
  expect_equal(
    cdf(dist, 3),
    0.998650387846205, #dput(extraDistr::ptnorm(3, 0, 1, -5, 5))
  )

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.3)), 0.3, tolerance = 1e-6)

  # stats
  # expect_equal(mean(dist), ???)
  # expect_equal(variance(dist), ???)
})

test_that("Truncated Binomial distributions", {
  dist <- dist_truncated(dist_binomial(100, 0.83), 76, 86)
  # extraDistr truncates to (a, b], so a = 75 gives the closed support [76, 86]

  # format
  expect_equal(format(dist), sprintf("%s[76,86]", format(dist_binomial(100,0.83))))

  # quantiles
  expect_equal(
    quantile(dist, 0.1),
    78 #dput(extraDistr::qtbinom(0.1, 100, 0.83, 75, 86))
  )
  expect_equal(
    quantile(dist, 0.5),
    82 #dput(extraDistr::qtbinom(0.5, 100, 0.83, 75, 86))
  )

  # pdf
  expect_equal(density(dist, 75), 0)
  expect_equal(density(dist, 87), 0)
  expect_equal(
    density(dist, 80),
    0.0918887156304038, #dput(extraDistr::dtbinom(80, 100, 0.83, 75, 86))
  )
  expect_equal(
    density(dist, 85),
    0.1204919038506, #dput(extraDistr::dtbinom(85, 100, 0.83, 75, 86))
  )

  # cdf
  expect_equal(cdf(dist, 0), 0)
  expect_equal(cdf(dist, 75), 0)
  expect_equal(cdf(dist, 76), density(dist, 76))
  expect_equal(cdf(dist, 86), 1)
  expect_equal(
    cdf(dist, 80),
    0.277016503848048, #dput(extraDistr::ptbinom(80, 100, 0.83, 75, 86))
  )

  # F(Finv(a)) >= a > F(Finv(a) - 1)
  expect_gte(cdf(dist, quantile(dist, 0.372)), 0.372)
  expect_lt(cdf(dist, quantile(dist, 0.372) - 1), 0.372)

  # stats
  # expect_equal(mean(dist), ???)
  # expect_equal(variance(dist), ???)
})

test_that("Truncated discrete distributions keep the mass at the lower bound", {
  # Zero-truncated Poisson
  dist <- dist_truncated(dist_poisson(3), lower = 1)
  expect_equal(
    density(dist, 1:5)[[1]],
    dpois(1:5, 3) / (1 - dpois(0, 3))
  )
  expect_equal(density(dist, 0), 0)
  expect_equal(sum(density(dist, 0:100)[[1]]), 1)
  expect_equal(cdf(dist, 0), 0)
  expect_equal(cdf(dist, 1), density(dist, 1))
  expect_equal(
    cdf(dist, 1:5)[[1]],
    (ppois(1:5, 3) - dpois(0, 3)) / (1 - dpois(0, 3))
  )
  expect_equal(quantile(dist, 0), 1)
  expect_equal(quantile(dist, 0.01), 1)
  expect_equal(quantile(dist, 0.1), 1)
  expect_equal(quantile(dist, 0.2), 2)

  # Non-integer lower bound
  dist <- dist_truncated(dist_poisson(3), lower = 0.5)
  expect_equal(sum(density(dist, 0:100)[[1]]), 1)
  expect_equal(quantile(dist, 0), 1)

  # Two-sided truncation
  dist <- dist_truncated(dist_poisson(3), lower = 2, upper = 4)
  expect_equal(sum(density(dist, 0:10)[[1]]), 1)
  expect_equal(
    density(dist, 2:4)[[1]],
    dpois(2:4, 3) / sum(dpois(2:4, 3))
  )
  expect_equal(cdf(dist, 2), density(dist, 2))
  expect_equal(cdf(dist, 4), 1)
  expect_equal(quantile(dist, 0), 2)
  expect_equal(quantile(dist, 1), 4)

  dist <- dist_truncated(dist_binomial(10, 0.5), lower = 3, upper = 7)
  expect_equal(sum(density(dist, 0:10)[[1]]), 1)
  expect_equal(cdf(dist, 3), density(dist, 3))
  expect_equal(quantile(dist, 0), 3)
})

test_that("Truncated continuous distributions are unaffected by the lower bound mass", {
  dist <- dist_truncated(dist_normal(0, 1), lower = 0)
  expect_equal(cdf(dist, 0), 0)
  expect_equal(density(dist, 1), 2 * dnorm(1))
  expect_equal(quantile(dist, 0.5), qnorm(0.75))

  dist <- dist_truncated(dist_normal(0, 1), upper = 0)
  expect_equal(cdf(dist, 0), 1)
  expect_equal(density(dist, -1), 2 * dnorm(-1))
})

test_that("Truncated zero-inflated discrete distributions keep the lower bound mass", {
  dist <- dist_truncated(dist_inflated(dist_poisson(3), 0.2), lower = 1)
  expect_equal(sum(density(dist, 0:100)[[1]]), 1)
  expect_equal(density(dist, 1:3), list(dpois(1:3, 3) / (1 - dpois(0, 3))))
  expect_equal(quantile(dist, 0), 1)
})

test_that("Truncated distributions are vectorised over mixed families", {
  # Truncated normals and poissons (a lattice) in one vector
  dist <- c(
    dist_truncated(dist_normal(0, 1), -1, 2),
    dist_truncated(dist_poisson(3), 1, 5),
    dist_truncated(dist_normal(2, 1), 0)
  )
  each <- function(f) unlist(lapply(seq_along(dist), function(i) f(dist[i])))

  expect_equal(format(dist), c("N(0, 1)[-1,2]", "Pois(3)[1,5]", "N(2, 1)[0,Inf)"))
  expect_equal(density(dist, 2), each(function(d) density(d, 2)))
  expect_equal(cdf(dist, 1), each(function(d) cdf(d, 1)))
  expect_equal(cdf(dist, 1, tail = "upper"), each(function(d) cdf(d, 1, tail = "upper")))
  expect_equal(quantile(dist, 0.3), each(function(d) quantile(d, 0.3)))
  expect_equal(quantile(dist, 0.3, tail = "upper"), each(function(d) quantile(d, 0.3, tail = "upper")))
  expect_equal(mean(dist), each(mean), tolerance = 1e-6)

  # Lists pair a value with each distribution
  expect_equal(
    cdf(dist, list(c(0, 3, 1)))[[1]],
    c(cdf(dist[1], 0), cdf(dist[2], 3), cdf(dist[3], 1))
  )
  expect_equal(
    density(dist, list(c(0, 3, 1)))[[1]],
    c(density(dist[1], 0), density(dist[2], 3), density(dist[3], 1))
  )

  # The lower bound mass is only kept for the lattice distribution
  expect_equal(density(dist[2], 1)[[1]], dpois(1, 3) / (ppois(5, 3) - dpois(0, 3)))
  expect_equal(quantile(dist, 0), c(-1, 1, 0))

  # Bounds that differ for the same distribution
  dist <- dist_truncated(dist_poisson(3), lower = c(0, 1, 2), upper = c(4, 5, Inf))
  expect_equal(
    cdf(dist, 2),
    c(ppois(2, 3) / ppois(4, 3),
      (ppois(2, 3) - dpois(0, 3)) / (ppois(5, 3) - dpois(0, 3)),
      dpois(2, 3) / (1 - ppois(1, 3)))
  )
  expect_equal(support(dist)[[1]], support(dist[1])[[1]])
  expect_equal(quantile(dist, 0), c(0, 1, 2))
  expect_equal(quantile(dist, 1), c(4, 5, Inf))

  # Sampling respects the bounds of each distribution
  set.seed(1)
  draws <- generate(c(dist_truncated(dist_normal(0, 1), -1, 2), dist_truncated(dist_poisson(3), 1, 5)), list(c(50, 20)))
  expect_length(draws[[1]], 50)
  expect_length(draws[[2]], 20)
  expect_true(all(draws[[1]] >= -1 & draws[[1]] <= 2))
  expect_true(all(draws[[2]] >= 1 & draws[[2]] <= 5))
})

test_that("Truncated mixed distributions keep the point mass at the lower bound", {
  # F(0^-) = F(0) - P(Y = 0) = 0.6 - 0.2, so the normalising constant is 0.6
  x <- dist_truncated(dist_inflated(dist_normal(), 0.2, 0), lower = 0)
  expect_equal(cdf(x, 0), 0.2 / (0.2 + 0.8 * 0.5))
  expect_equal(cdf(x, 0, tail = "upper"), 1 - 1 / 3)
  expect_equal(cdf(x, 1), (0.2 + 0.8 * (pnorm(1) - 0.5)) / 0.6)
  expect_equal(cdf(x, 1, tail = "upper"), 0.8 * pnorm(1, lower.tail = FALSE) / 0.6)
  expect_equal(density(x, 1), 0.8 * dnorm(1) / 0.6)
  expect_equal(point_mass_at(x, 0), 1 / 3)
  expect_equal(mean(x >= 0), 1)
  expect_equal(mean(x < 0), 0)
  expect_equal(quantile(x, c(0, 0.2, 1 / 3))[[1]], c(0, 0, 0))
  expect_equal(quantile(x, 0.5), qnorm(0.5 + 0.6 * (0.5 - 1 / 3) / 0.8))
  expect_equal(quantile(x, 0.5, tail = "upper"), qnorm(0.5 + 0.6 * (0.5 - 1 / 3) / 0.8))
  set.seed(1)
  draws <- generate(x, 1e4)[[1]]
  expect_true(all(draws >= 0))
  expect_equal(mean(draws == 0), 1 / 3, tolerance = 0.05)

  # A mixture with a discrete component, truncated at one of its atoms
  m <- dist_mixture(dist_normal(), dist_poisson(3), weights = c(0.5, 0.5))
  x <- dist_truncated(m, lower = 2)
  F_lwr <- 0.5 * pnorm(2) + 0.5 * ppois(1, 3)
  expect_equal(cdf(x, 2), (0.5 * pnorm(2) + 0.5 * ppois(2, 3) - F_lwr) / (1 - F_lwr))
  expect_equal(point_mass_at(x, 2), 0.5 * dpois(2, 3) / (1 - F_lwr))

  # The bound away from the atom is unaffected
  x <- dist_truncated(dist_inflated(dist_normal(), 0.2, 0), lower = 1)
  expect_equal(cdf(x, 2), (pnorm(2) - pnorm(1)) / pnorm(1, lower.tail = FALSE))
})

test_that("Moments of truncated discrete distributions are exact", {
  # Zero-truncated Poisson
  lambda <- c(0.1, 3, 200)
  x <- dist_truncated(dist_poisson(lambda), 1)
  mu <- lambda / (1 - exp(-lambda))
  expect_equal(mean(x), mu, tolerance = 1e-12)
  expect_equal(variance(x), mu * (1 + lambda - mu), tolerance = 1e-10)
  expect_equal(covariance(x), variance(x))

  # Truncated on both sides, with bounds that aren't integers
  x <- dist_truncated(dist_binomial(10, 0.3), 1.5, 6.2)
  p <- dbinom(2:6, 10, 0.3) / sum(dbinom(2:6, 10, 0.3))
  expect_equal(mean(x), sum(2:6 * p))
  expect_equal(variance(x), sum((2:6)^2 * p) - sum(2:6 * p)^2)

  # Mixed with continuous distributions
  x <- dist_truncated(c(dist_poisson(3), dist_normal(), dist_gamma(2, 1)), 1, 4)
  expect_equal(mean(x), c(mean(x[1]), mean(x[2]), mean(x[3])))
  expect_equal(variance(x), c(variance(x[1]), variance(x[2]), variance(x[3])))
  p <- dpois(1:4, 3) / sum(dpois(1:4, 3))
  expect_equal(mean(x)[1], sum(1:4 * p))
})

test_that("Moments of truncated discrete distributions with long tails (#175)", {
  exact <- function(density, k, ...) {
    p <- density(k, ...)
    mu <- sum(k * p) / sum(p)
    c(mu, sum((k - mu)^2 * p) / sum(p))
  }
  moments <- function(x) c(mean(x), variance(x))

  # Far from both 0 and the bounds
  x <- dist_truncated(dist_poisson(1e6), lower = 0)
  expect_equal(moments(x), c(1e6, 1e6), tolerance = 1e-9)

  # Bounds far into either tail
  x <- dist_truncated(dist_poisson(3), lower = 30)
  expect_equal(moments(x), exact(dpois, 30:100, 3), tolerance = 1e-9)
  x <- dist_truncated(dist_poisson(100), upper = 10)
  expect_equal(moments(x), exact(dpois, 0:10, 100), tolerance = 1e-9)

  # Most of the variance is from an unlikely tail
  x <- dist_truncated(dist_negative_binomial(1e-6, 0.01), lower = 0)
  expect_equal(moments(x), exact(dnbinom, 0:1e4, 1e-6, 0.01), tolerance = 1e-9)

  skip_if_not_installed("actuar", "2.0.0")
  for (lower in c(2, 100, 600)) {
    x <- dist_truncated(dist_logarithmic(0.95), lower = lower)
    expect_equal(
      moments(x), exact(actuar::dlogarithmic, lower:5000, 0.95),
      tolerance = 1e-9
    )
  }
  # The example of #175, which was 105.9721
  expect_equal(variance(dist_truncated(dist_logarithmic(0.95), lower = 2)), 107.4384975)

  # The 95% most likely points of a decreasing mass
  x <- dist_truncated(dist_logarithmic(0.95), lower = 100)
  p <- actuar::dlogarithmic(100:5000, 0.95)
  upper <- 99 + which(cumsum(p) >= 0.95 * sum(p))[1]
  expect_equal(unlist(vctrs::field(hdr(x), "upper")), upper)
})

test_that("Distributions truncated to a far tail keep their precision", {
  # Reflected about 0, so that each tail is used
  mass <- stats::pnorm(9, lower.tail = FALSE)
  for (s in c(1, -1)) {
    x <- if (s == 1) dist_truncated(dist_normal(), lower = 9) else dist_truncated(dist_normal(), upper = -9)
    tails <- if (s == 1) c("lower", "upper") else c("upper", "lower")
    p <- stats::pnorm(9.1, lower.tail = FALSE) / mass
    expect_equal(density(x, s * 9.1), stats::dnorm(9.1) / mass)
    expect_equal(cdf(x, s * 9.1, tail = tails[1]), 1 - p)
    expect_equal(cdf(x, s * 9.1, tail = tails[2]), p)
    expect_equal(quantile(x, 1 - p, tail = tails[1]), s * 9.1)
    expect_equal(quantile(x, p, tail = tails[2]), s * 9.1)
    expect_equal(mean(x), s * stats::dnorm(9) / mass)
    expect_true(all(is.finite(generate(x, 10)[[1]])))
  }

  k <- 30:80
  p <- stats::dpois(k, 3) / sum(stats::dpois(k, 3))
  x <- dist_truncated(dist_poisson(3), lower = 30)
  expect_equal(density(x, k)[[1]], p)
  expect_equal(cdf(x, 31), sum(p[1:2]))
  expect_equal(quantile(x, c(0.5, 0.95))[[1]], c(30, 31))

  # Alongside distributions which aren't truncated to a tail
  x <- dist_truncated(dist_normal(), lower = c(9, -1), upper = c(Inf, 1))
  expect_equal(cdf(x, 0), c(0, 0.5))
  expect_equal(cdf(x, 9.1), c(cdf(x[1], 9.1), 1))
  expect_equal(quantile(x, 0.5), c(quantile(x[1], 0.5), 0))
})

test_that("Truncated missing distributions are missing", {
  x <- dist_truncated(c(dist_missing(1), dist_normal()), -1, 1)
  expect_equal(mean(x), c(NA, 0))
  expect_equal(is.na(variance(x)), c(TRUE, FALSE))
  expect_equal(density(x, 0)[1], NA_real_)
})

test_that("Variance of truncated Normal distributions", {
  # Truncated far below the mean, at the mean, on both sides, and in the upper tail
  dist <- dist_truncated(dist_normal(c(100, 0, 0, 0)), c(0, 0, -1, 9), c(Inf, Inf, 2, Inf))
  both <- integrate(function(x) x^2 * dnorm(x), -1, 2)$value / diff(pnorm(c(-1, 2))) -
    mean(dist)[3]^2
  # The density above 9 is proportional to exp(-9 * z - z^2 / 2), where z = x - 9
  m <- vapply(0:2, function(r) {
    integrate(function(z) z^r * exp(-9 * z - z^2 / 2), 0, Inf, rel.tol = 1e-10)$value
  }, numeric(1L))
  upper <- m[3] / m[1] - (m[2] / m[1])^2
  expect_equal(variance(dist), c(1, 1 - 2 / pi, both, upper))
})

test_that("Moments of Normal distributions with narrow or far bounds", {
  # The moments of a uniform distribution, with the slope of the density at 1
  dist <- dist_truncated(dist_normal(), 1, 1 + c(1e-4, 1e-9))
  expect_equal(mean(dist) - 1, c(1e-4, 1e-9) / 2, tolerance = 1e-4)
  expect_equal(variance(dist) / c(1e-8, 1e-18), rep(1 / 12, 2), tolerance = 1e-6)

  # The probability above 40 underflows. The moments are from the asymptotic
  # series of the Mills ratio.
  a <- 40
  mills <- (1 - 1 / a^2 + 3 / a^4 - 15 / a^6 + 105 / a^8 - 945 / a^10) / a
  dist <- dist_truncated(dist_normal(c(0, 0, 5), c(1, 1, 2)), c(a, -Inf, 85), c(Inf, -a, Inf))
  expect_equal(mean(dist), c(1, -1, 2) / mills + c(0, 0, 5), tolerance = 1e-12)
  expect_equal(variance(dist), c(1, 1, 4) * (1 + a / mills - 1 / mills^2), tolerance = 1e-6)

  # The closed form and integration agree where the method changes
  at <- 4 + c(-1e-6, 1e-6)
  dist <- dist_truncated(dist_normal(), at)
  expect_equal(diff(mean(dist)), 0, tolerance = 1e-5)
  expect_equal(diff(variance(dist)), 0, tolerance = 1e-5)
  dist <- dist_truncated(dist_normal(), -0.3, 0.7 + c(-1e-9, 1e-9))
  expect_equal(diff(mean(dist)), 0, tolerance = 1e-8)
  expect_equal(diff(variance(dist)), 0, tolerance = 1e-8)

  expect_equal(mean(dist_truncated(dist_normal(NA), 0)), NA_real_)
  expect_equal(variance(dist_truncated(dist_normal(NA), 0)), NA_real_)
})

test_that("Moments of truncated distributions with a narrow peak (#193)", {
  dist <- dist_truncated(
    c(dist_student_t(10, 100, 1), dist_logistic(100, 1), dist_gamma(1e4, 100),
      dist_truncated(dist_logistic(100, 1), 0), dist_wrap("norm", mean = 100, sd = 1)),
    lower = 0
  )
  # The probabilities below 0 are negligible, except for the t distribution
  expect_equal(mean(dist), rep(100, 5), tolerance = 1e-7)
  expect_equal(variance(dist), c(1.25, pi^2 / 3, 1, pi^2 / 3, 1), tolerance = 1e-6)
})

test_that("Moments of truncated continuous distributions", {
  # Exponential distributions are memoryless
  dist <- dist_truncated(dist_exponential(2), c(0, 3, 50))
  expect_equal(mean(dist), c(0, 3, 50) + 0.5)
  expect_equal(variance(dist), rep(0.25, 3))

  # Compared to the density
  moments <- function(d, lower, upper) {
    int <- function(f) integrate(f, lower, upper, rel.tol = 1e-10)$value
    p <- int(d)
    m <- int(function(x) x * d(x)) / p
    c(m, int(function(x) (x - m)^2 * d(x)) / p)
  }
  dist <- dist_truncated(
    c(dist_gamma(2, 1), dist_beta(0.5, 3), dist_cauchy(0, 1), dist_student_t(2, 0, 1)),
    c(1, 0.1, -10, -1), c(4, 0.5, 30, 5)
  )
  expect_equal(
    unname(rbind(mean(dist), variance(dist))),
    cbind(
      moments(function(x) dgamma(x, 2, 1), 1, 4),
      moments(function(x) dbeta(x, 0.5, 3), 0.1, 0.5),
      moments(dcauchy, -10, 30),
      moments(function(x) dt(x, 2), -1, 5)
    ),
    tolerance = 1e-8
  )

  # The values of a sample within the bounds
  dist <- dist_truncated(dist_sample(list(c(1, 4, 5, 9, 20))), 2, 10)
  expect_equal(mean(dist), 6)
  expect_equal(variance(dist), var(c(4, 5, 9)))
})

test_that("Infinite and undefined moments of truncated distributions", {
  # The t distribution has infinite variance with 2 degrees of freedom, and
  # P(X > x) = x^-1.5 for the Pareto distribution
  dist <- dist_truncated(
    c(dist_cauchy(0, 1), dist_cauchy(0, 1), dist_student_t(2, 0, 1), dist_pareto(1.5, 1)),
    c(0, -Inf, 0, 2)
  )
  expect_equal(mean(dist), c(Inf, NA, sqrt(2), 6 + 2))
  expect_equal(variance(dist), c(NA, NA, Inf, Inf))
  # Finite with bounds on both sides
  dist <- dist_truncated(dist_cauchy(0, 1), 0, 100)
  expect_equal(mean(dist), log(1 + 100^2) / 2 / atan(100))
  expect_equal(variance(dist), 100 / atan(100) - 1 - mean(dist)^2)
})

test_that("Moments of truncated distributions with point masses", {
  # The mean and variance from the weights, means and variances of components
  mix <- function(w, m, v) {
    w <- w / sum(w)
    mu <- sum(w * m)
    c(mu, sum(w * (v + (m - mu)^2)))
  }
  moments <- function(x) c(mean(x), variance(x))

  x <- dist_truncated(dist_inflated(dist_normal(100, 1), 0.2, 0), lower = 0)
  expect_equal(moments(x), mix(c(0.2, 0.8), c(0, 100), c(0, 1)))
  # The point is at, inside and outside of the bounds
  for (at in c(0, 1, -1)) {
    x <- dist_truncated(dist_inflated(dist_normal(), 0.2, at), lower = 0)
    expect_equal(
      moments(x),
      mix(c(0.2 * (at >= 0), 0.4), c(at, 2 * dnorm(0)), c(0, 1 - 2 / pi))
    )
  }

  m <- dist_mixture(dist_exponential(1), dist_poisson(3), weights = c(0.5, 0.5))
  p <- dpois(2:60, 3)
  pois <- mix(p, 2:60, 0)
  expect_equal(
    moments(dist_truncated(m, lower = 2)),
    mix(c(exp(-2), sum(p)), c(3, pois[1]), c(1, pois[2]))
  )
  # Components outside of the bounds
  m <- dist_mixture(dist_uniform(0, 1), dist_uniform(5, 6), weights = c(0.5, 0.5))
  expect_equal(moments(dist_truncated(m, lower = 5)), c(5.5, 1 / 12))
})
