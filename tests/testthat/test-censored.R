test_that("Two-sided censored Normal distributions (Huberisation)", {
  a <- -1.345
  b <- 1.345
  dist <- dist_censored(dist_normal(0, 1), a, b)

  # format
  expect_equal(format(dist), sprintf("cens(%s)[-1.345,1.345]", format(dist_normal(0,1))))

  # pdf: masses at the bounds, base density between them
  expect_equal(density(dist, a), pnorm(a))
  expect_equal(density(dist, b), pnorm(b, lower.tail = FALSE))
  expect_equal(density(dist, c(-1, 0, 1))[[1]], dnorm(c(-1, 0, 1)))
  expect_equal(density(dist, c(-2, 2))[[1]], c(0, 0))

  # cdf
  expect_equal(cdf(dist, -2), 0)
  expect_equal(cdf(dist, a), pnorm(a))
  expect_equal(cdf(dist, 0.5), pnorm(0.5))
  expect_equal(cdf(dist, b), 1)
  expect_equal(cdf(dist, 2), 1)

  # quantiles
  expect_equal(quantile(dist, c(0, 0.05, pnorm(a)))[[1]], c(a, a, a))
  expect_equal(quantile(dist, c(0.95, 1))[[1]], c(b, b))
  expect_equal(quantile(dist, 0.3), qnorm(0.3))

  # F(Finv(p)) ~= p between the bounds
  p <- c(0.1, 0.3, 0.5, 0.7, 0.9)
  expect_equal(cdf(dist, quantile(dist, p)[[1]])[[1]], p)

  # stats (closed form for E(Y) and E(Y^2) of a censored standard Normal)
  P <- pnorm(b) - pnorm(a)
  m1 <- a * pnorm(a) + b * pnorm(b, lower.tail = FALSE) + dnorm(a) - dnorm(b)
  m2 <- a^2 * pnorm(a) + b^2 * pnorm(b, lower.tail = FALSE) +
    P + a * dnorm(a) - b * dnorm(b)
  expect_equal(mean(dist), m1)
  expect_equal(variance(dist), m2 - m1^2, tolerance = 1e-6)
  expect_equal(support(dist), support(dist_uniform(a, b)))

  # generate
  r <- generate(dist, 1000)[[1]]
  expect_true(all(r >= a & r <= b))
  expect_true(any(r == a) && any(r == b))
})

test_that("One-sided censored Normal distributions", {
  mu <- 2
  s <- 1.5
  a <- 1
  dist <- dist_censored(dist_normal(mu, s), lower = a)
  expect_equal(format(dist), sprintf("cens(%s)[1,Inf)", format(dist_normal(mu, s))))

  expect_equal(density(dist, a), pnorm(a, mu, s))
  expect_equal(density(dist, 3), dnorm(3, mu, s))
  expect_equal(density(dist, 0), 0)
  expect_equal(cdf(dist, 0.99), 0)
  expect_equal(cdf(dist, a), pnorm(a, mu, s))
  expect_equal(cdf(dist, 4), pnorm(4, mu, s))
  expect_equal(quantile(dist, 0.1), a)
  expect_equal(quantile(dist, 0.8), qnorm(0.8, mu, s))

  # Tobit mean and variance
  al <- (a - mu) / s
  m1 <- a * pnorm(al) + mu * (1 - pnorm(al)) + s * dnorm(al)
  m2 <- a^2 * pnorm(al) + mu^2 * (1 - pnorm(al)) + 2 * mu * s * dnorm(al) +
    s^2 * (1 - pnorm(al) + al * dnorm(al))
  expect_equal(mean(dist), m1)
  expect_equal(variance(dist), m2 - m1^2, tolerance = 1e-6)
  expect_equal(format(support(dist)), "[1,Inf)")

  # Upper censoring
  dist <- dist_censored(dist_normal(0, 1), upper = 0)
  expect_equal(density(dist, 0), 0.5)
  expect_equal(cdf(dist, -1), pnorm(-1))
  expect_equal(cdf(dist, 0), 1)
  expect_equal(quantile(dist, c(0.25, 0.75))[[1]], c(qnorm(0.25), 0))
  expect_equal(mean(dist), -dnorm(0))
  expect_equal(format(support(dist)), "(-Inf,0]")
})

test_that("Censored continuous distributions match numerical integration", {
  # Exponential(1) censored above at 2: E(min(X, 2)) = 1 - exp(-2)
  dist <- dist_censored(dist_exponential(1), upper = 2)
  expect_equal(density(dist, 2), exp(-2))
  expect_equal(mean(dist), 1 - exp(-2), tolerance = 1e-6)
  expect_equal(variance(dist), 2 * (1 - 3 * exp(-2)) - (1 - exp(-2))^2, tolerance = 1e-6)
  expect_equal(format(support(dist)), "[0,2]")

  # Gamma censored at both bounds
  dist <- dist_censored(dist_gamma(2, 1), 0.5, 4)
  clamp_moment <- function(k) {
    0.5^k * pgamma(0.5, 2) + 4^k * pgamma(4, 2, lower.tail = FALSE) +
      integrate(function(x) x^k * dgamma(x, 2), 0.5, 4)$value
  }
  expect_equal(mean(dist), clamp_moment(1), tolerance = 1e-6)
  expect_equal(variance(dist), clamp_moment(2) - clamp_moment(1)^2, tolerance = 1e-6)

  # Censoring a heavy tailed distribution on both sides gives finite moments
  dist <- dist_censored(dist_cauchy(0, 1), -10, 10)
  expect_equal(mean(dist), 0, tolerance = 1e-6)
  expect_true(is.finite(variance(dist)))
})

test_that("Censored discrete distributions include the mass at the bound", {
  # Right-censored Poisson
  dist <- dist_censored(dist_poisson(3), upper = 5)
  expect_equal(format(dist), sprintf("cens(%s)(-Inf,5]", format(dist_poisson(3))))
  expect_equal(density(dist, 0:4)[[1]], dpois(0:4, 3))
  # P(Y = 5) = P(X >= 5), including P(X = 5)
  expect_equal(density(dist, 5), ppois(4, 3, lower.tail = FALSE))
  expect_equal(density(dist, 6), 0)
  expect_equal(sum(density(dist, 0:10)[[1]]), 1)
  expect_equal(cdf(dist, 0:4)[[1]], ppois(0:4, 3))
  expect_equal(cdf(dist, 5), 1)
  expect_equal(quantile(dist, c(0, 0.5, 0.95, 1))[[1]], c(0, 3, 5, 5))
  expect_equal(support(dist), support(dist_binomial(5, 0.5)))

  y <- pmin(0:200, 5)
  expect_equal(mean(dist), sum(y * dpois(0:200, 3)))
  expect_equal(variance(dist), sum(y^2 * dpois(0:200, 3)) - sum(y * dpois(0:200, 3))^2)

  # Left-censored Poisson (infinitely many values between the bounds)
  dist <- dist_censored(dist_poisson(3), lower = 2)
  # P(Y = 2) = P(X <= 2), including P(X = 2)
  expect_equal(density(dist, 2), ppois(2, 3))
  expect_equal(density(dist, 0:1)[[1]], c(0, 0))
  expect_equal(density(dist, 3:6)[[1]], dpois(3:6, 3))
  expect_equal(cdf(dist, 1), 0)
  expect_equal(cdf(dist, 2), ppois(2, 3))
  expect_equal(quantile(dist, c(0, ppois(2, 3)))[[1]], c(2, 2))
  expect_equal(quantile(dist, 0.9), qpois(0.9, 3))
  y <- pmax(0:200, 2)
  expect_equal(mean(dist), sum(y * dpois(0:200, 3)))
  expect_equal(variance(dist), sum(y^2 * dpois(0:200, 3)) - sum(y * dpois(0:200, 3))^2)
  expect_equal(format(support(dist)), "{2,3,...,Inf}")

  # Two-sided censored Binomial
  dist <- dist_censored(dist_binomial(10, 0.4), 2, 7)
  expect_equal(density(dist, 2), pbinom(2, 10, 0.4))
  expect_equal(density(dist, 7), pbinom(6, 10, 0.4, lower.tail = FALSE))
  expect_equal(density(dist, 3:6)[[1]], dbinom(3:6, 10, 0.4))
  expect_equal(sum(density(dist, 0:10)[[1]]), 1)
  y <- pmin(pmax(0:10, 2), 7)
  expect_equal(mean(dist), sum(y * dbinom(0:10, 10, 0.4)))
  expect_equal(variance(dist), sum(y^2 * dbinom(0:10, 10, 0.4)) - sum(y * dbinom(0:10, 10, 0.4))^2)
  expect_equal(format(support(dist)), "{2,3,...,7}")

  # cdf/quantile round trip: F(Q(p)) >= p > F(Q(p) - 1)
  p <- c(0.05, 0.2, 0.5, 0.8, 0.99)
  q <- quantile(dist, p)[[1]]
  expect_true(all(cdf(dist, q)[[1]] >= p))
  expect_true(all(cdf(dist, q - 1)[[1]] < p))

  # generate
  r <- generate(dist, 1000)[[1]]
  expect_true(all(r >= 2 & r <= 7))
  expect_true(all(r == round(r)))
})

test_that("Censoring discrete distributions at non-integer bounds", {
  dist <- dist_censored(dist_poisson(3), lower = 1.5, upper = 4.5)
  expect_equal(density(dist, 1.5), ppois(1, 3))
  expect_equal(density(dist, 4.5), ppois(4, 3, lower.tail = FALSE))
  expect_equal(density(dist, c(1, 2, 4, 5))[[1]], c(0, dpois(c(2, 4), 3), 0))
  expect_equal(quantile(dist, c(0, 0.5, 1))[[1]], c(1.5, 3, 4.5))
  y <- pmin(pmax(0:200, 1.5), 4.5)
  expect_equal(mean(dist), sum(y * dpois(0:200, 3)))
  # No longer supported on the integers
  expect_equal(format(support(dist)), "[1.5,4.5]")
})

test_that("Censoring bounds outside the base support", {
  # Bounds outside the support do not change the distribution
  dist <- dist_censored(dist_uniform(0, 1), -1, 2)
  expect_equal(density(dist, c(-1, 0.5, 2))[[1]], c(0, 1, 0))
  expect_equal(mean(dist), 0.5)
  expect_equal(format(support(dist)), "[0,1]")

  # A bound beyond the support places all of the mass on it
  dist <- dist_censored(dist_uniform(0, 1), lower = 2, upper = 3)
  expect_equal(density(dist, 2), 1)
  expect_equal(mean(dist), 2)
  expect_equal(variance(dist), 0)
  expect_equal(format(support(dist)), "[2,2]")
})

test_that("Censoring a sample distribution", {
  y <- c(-3, -1, 0, 1, 2, 5)
  dist <- dist_censored(dist_sample(list(y)), -1, 2)
  expect_equal(mean(dist), mean(pmin(pmax(y, -1), 2)))
  expect_equal(variance(dist), var(pmin(pmax(y, -1), 2)))
})

test_that("dist_censored() recycles distributions and bounds", {
  dist <- dist_censored(dist_normal(0, 1:3), lower = c(-1, 0, 1))
  expect_length(dist, 3)
  expect_equal(cdf(dist, 0.5), c(pnorm(0.5), pnorm(0.5, 0, 2), 0))
  expect_equal(density(dist, 0), c(dnorm(0), 0.5, 0))
  expect_equal(quantile(dist, 0.01), c(-1, 0, 1))

  dist <- dist_censored(dist_poisson(c(2, 5)), upper = 3)
  expect_equal(density(dist, 3), ppois(2, c(2, 5), lower.tail = FALSE))
  expect_equal(format(dist), c("cens(Pois(2))(-Inf,3]", "cens(Pois(5))(-Inf,3]"))

  expect_length(dist_censored(dist_normal(), lower = c(-2, -1, 0), upper = 1), 3)

  expect_error(dist_censored(dist_normal(), 2, 1), "lower")
  expect_error(dist_censored(dist_normal(0, 1:2), c(0, 2), 1), "lower")
  expect_error(dist_censored(dist_normal(0, 1:3), c(-1, 0)))
})

test_that("Censoring with infinite bounds leaves the distribution unchanged", {
  dist <- dist_censored(dist_poisson(3))
  expect_equal(density(dist, 0:5)[[1]], dpois(0:5, 3))
  expect_equal(cdf(dist, 0:5)[[1]], ppois(0:5, 3))
  expect_equal(mean(dist), 3)
  expect_equal(variance(dist), 3)
  expect_equal(support(dist), support(dist_poisson(3)))
})

test_that("Censoring to a single point gives a degenerate distribution", {
  expect_identical(dist_censored(dist_normal(), 1, 1), dist_degenerate(1))
  expect_identical(dist_censored(dist_poisson(3), 2, 2), dist_degenerate(2))

  # Elementwise over recycled distributions and bounds
  dist <- dist_censored(dist_normal(0, 1:3), lower = c(1, 0, 2), upper = c(1, 1, 2))
  expect_length(dist, 3)
  expect_equal(dist[c(1, 3)], dist_degenerate(c(1, 2)))
  expect_equal(dist[2], dist_censored(dist_normal(0, 2), 0, 1))
  expect_equal(density(dist, 1), c(1, pnorm(1, 0, 2, lower.tail = FALSE), 0))
  expect_equal(mean(dist)[c(1, 3)], c(1, 2))
  expect_equal(variance(dist)[c(1, 3)], c(0, 0))

  dist <- dist_censored(dist_poisson(3), lower = 0:2, upper = 2)
  expect_equal(dist[3], dist_degenerate(2))
  expect_equal(format(dist[1:2]), c("cens(Pois(3))[0,2]", "cens(Pois(3))[1,2]"))
})

test_that("density() at a continuous censoring bound is the probability mass", {
  # The density with respect to Lebesgue measure plus counting measure at the
  # bounds, i.e. the likelihood of a censored observation (Tobit)
  dist <- dist_censored(dist_normal(1, 2), lower = 0, upper = 3)
  expect_equal(density(dist, 0), pnorm(0, 1, 2))
  expect_equal(density(dist, 3), pnorm(3, 1, 2, lower.tail = FALSE))
  expect_equal(density(dist, 0, log = TRUE), pnorm(0, 1, 2, log.p = TRUE))
  expect_equal(
    log_likelihood(dist, list(c(0, 1, 3))),
    pnorm(0, 1, 2, log.p = TRUE) + dnorm(1, 1, 2, log = TRUE) +
      pnorm(3, 1, 2, lower.tail = FALSE, log.p = TRUE)
  )
  # The masses plus the integral of the density between the bounds sum to one
  expect_equal(
    density(dist, 0) + density(dist, 3) +
      integrate(function(x) density(dist, x)[[1]], 0, 3)$value,
    1, tolerance = 1e-6
  )
})

test_that("Censored distributions are vectorised over mixed families", {
  dist <- dist_censored(
    c(dist_normal(), dist_poisson(3), dist_exponential(1)),
    lower = c(-1, 1, -Inf), upper = c(1, 4, 2)
  )
  each <- function(f) unlist(lapply(seq_along(dist), function(i) f(dist[i])))

  for (stat in list(mean, variance, median)) {
    expect_equal(stat(dist), each(stat))
  }
  expect_equal(density(dist, 1), each(function(d) density(d, 1)))
  expect_equal(cdf(dist, 1, tail = "upper"), 1 - cdf(dist, 1))
  expect_equal(quantile(dist, 0.9, tail = "upper"), quantile(dist, 0.1))
  expect_equal(distributional:::point_mass_at(dist, 1), c(pnorm(-1), ppois(1, 3), 0))
  expect_equal(lengths(generate(dist, 5)), c(5L, 5L, 5L))
})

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
