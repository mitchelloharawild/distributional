test_that("hilo of transformed distributions", {
  expect_identical(
    hilo(exp(dist_poisson(3))),
    exp(hilo((dist_poisson(3))))
  )
})

test_that("chains of transformations", {
  expect_identical(
    hilo(dist_student_t(5)),
    hilo(log(exp(dist_student_t(5))))
  )

  expect_output(
    print(exp(dist_student_t(5))-1),
    "t\\(t\\(5, 0, 1\\)\\)"
  )
})

test_that("handling of transformation arguments", {
  expect_identical(
    hilo(logb(dist_uniform(0, 100), base = 10)),
    logb(hilo(dist_uniform(0, 100)), base = 10)
  )

  expect_identical(
    hilo(10^logb(dist_uniform(0, 100), base = 10)),
    10^logb(hilo(dist_uniform(0, 100)), base = 10)
  )
})

test_that("LogNormal distributions", {
  dist <- dist_transformed(dist_normal(0, 0.5), exp, log)
  ln_dist <- dist_lognormal(0, 0.5)

  # Test exp() shortcut
  expect_identical(
    exp(dist_normal(0, 0.5)),
    ln_dist
  )
  expect_identical(
    log(ln_dist),
    dist_normal(0, 0.5)
  )

  # Test log() shortcut with different bases
  expect_equal(log(dist_lognormal(0, log(3)), base = 3), dist_normal(0, 1))
  expect_equal(log2(dist_lognormal(0, log(2))), dist_normal(0, 1))
  expect_equal(log10(dist_lognormal(0, log(10))), dist_normal(0, 1))

  # format
  expect_equal(format(dist), sprintf("t(%s)", format(dist_normal(0, 0.5))))

  # quantiles
  expect_equal(
    quantile(dist, c(0.1, 0.5)),
    quantile(ln_dist, c(0.1, 0.5))
  )

  # pdf
  expect_equal(
    density(dist, c(1, 20)),
    density(ln_dist, c(1, 20))
  )

  # cdf
  expect_equal(
    cdf(dist, c(4, 90)),
    cdf(ln_dist, c(4, 90))
  )

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.372)), 0.372, tolerance = 1e-3)

  # stats (computed by numerical integration)
  expect_equal(mean(dist), exp(0.25/2), tolerance = 1e-8)
  expect_equal(variance(dist), (exp(0.25) - 1)*exp(0.25), tolerance = 1e-8)
})

test_that("mean() of transformed distributions is E[g(X)]", {
  # Lognormal: E[exp(X)] = exp(mu + s^2/2), Var = (exp(s^2) - 1) exp(2mu + s^2)
  mu <- c(-1, 0, 1)
  s <- c(0.5, 1, 2)
  x <- dist_transformed(dist_normal(mu, s), exp, log)
  expect_equal(mean(x), exp(mu + s^2/2), tolerance = 1e-8)
  expect_equal(variance(x), (exp(s^2) - 1) * exp(2*mu + s^2), tolerance = 1e-8)

  # Squared normal: chi-squared(1) when standard
  expect_equal(mean(dist_normal()^2), 1)
  expect_equal(variance(dist_normal()^2), 2)
  expect_equal(mean(dist_normal(2, 3)^2), 2^2 + 3^2)

  # Linear transformations of distant/narrow distributions
  expect_equal(mean(2*dist_normal(1e6, 1) + 1), 2e6 + 1)
  expect_equal(variance(2*dist_normal(1e6, 1) + 1), 4)
  expect_equal(mean(exp(dist_normal(10, 0.01))), exp(10 + 0.01^2/2))

  # Other bases
  expect_equal(mean(exp(dist_uniform(0, 1))), exp(1) - 1)
  expect_equal(mean(1/dist_gamma(2, 1)), 1)
  expect_equal(mean(dist_student_t(3)^2), 3)
})

test_that("mean() of non-monotonic transformations", {
  # Non-monotonic transformations need no inverse
  expect_equal(mean(sin(dist_normal(1, 1))), sin(1)*exp(-1/2), tolerance = 1e-8)
  expect_equal(mean(abs(dist_normal())), sqrt(2/pi), tolerance = 1e-8)
  expect_equal(mean(dist_normal(0.5, 1)^2), 1.25)
  expect_equal(variance(abs(dist_normal())), 1 - 2/pi, tolerance = 1e-8)
})

test_that("mean() of transformed discrete distributions", {
  # Summed exactly over the support (Poisson MGF)
  expect_equal(mean(exp(dist_poisson(3))), exp(3*(exp(1) - 1)))
  expect_equal(mean(dist_poisson(3)^2), 3 + 3^2)
  expect_equal(variance(dist_poisson(3)^2), 309 - 12^2)
  expect_equal(variance(2*dist_poisson(3)), 12)
  # Finite support (binomial MGF)
  expect_equal(mean(exp(dist_binomial(5, 0.3))), (0.7 + 0.3*exp(1))^5)
  expect_equal(mean(3*dist_bernoulli(0.3)), 0.9)
  # Geometric MGF exists for t < -log(1 - p)
  expect_equal(mean(exp(dist_geometric(0.8))), 0.8/(1 - 0.2*exp(1)))
  expect_equal(mean(exp(dist_geometric(0.5))), Inf)
  # Mixed discrete/continuous base distributions
  expect_equal(
    mean(exp(dist_inflated(dist_poisson(2), 0.3, 0))),
    0.3 + 0.7*exp(2*(exp(1) - 1))
  )
  expect_equal(
    mean(exp(dist_inflated(dist_normal(), 0.3, 0))),
    0.3 + 0.7*exp(1/2), tolerance = 1e-6
  )
})

test_that("mean() of finite but numerically awkward transformations", {
  # Most of E[g(X)] comes from far in the tails of X, beyond the probabilities
  # that can be resolved near p = 1.
  s <- c(2, 3, 4, 5)
  x <- dist_transformed(dist_normal(0, s), exp, log)
  expect_equal(variance(x), (exp(s^2) - 1) * exp(s^2), tolerance = 1e-8)
  expect_equal(mean(exp(dist_normal(0, 8))), exp(8^2/2), tolerance = 1e-8)
  # Heavy (polynomial) tails that are only just integrable
  expect_equal(mean(dist_student_t(2.2)^2), 2.2/0.2, tolerance = 1e-8)
  expect_equal(variance(dist_student_t(2.5) + 0), 2.5/0.5, tolerance = 1e-8)
  expect_equal(mean(1/dist_gamma(1.1, 1)), 1/0.1, tolerance = 1e-8)
  expect_equal(mean(-log(dist_beta(1, 1))), 1, tolerance = 1e-8)
})

test_that("mean() of transformed mixtures", {
  x <- exp(dist_mixture(dist_normal(), dist_poisson(2), weights = c(0.5, 0.5)))
  expect_equal(mean(x), 0.5*exp(1/2) + 0.5*exp(2*(exp(1) - 1)))
  expect_equal(
    variance(x),
    0.5*exp(2) + 0.5*exp(2*(exp(2) - 1)) - mean(x)^2
  )
  # A component diverges, in one direction and in both
  x <- dist_mixture(dist_normal(), dist_cauchy(0, 1), weights = c(0.5, 0.5))
  expect_equal(mean(exp(x)), Inf)
  expect_equal(mean(x + 1), NA_real_)
})

test_that("mean() of divergent or undefined transformations", {
  # Diverges in one direction
  expect_equal(mean(exp(dist_cauchy(0, 1))), Inf)
  expect_equal(mean(-exp(dist_cauchy(0, 1))), -Inf)
  expect_equal(mean(dist_cauchy(0, 1)^2), Inf)
  expect_equal(mean(dist_student_t(2)^2), Inf)
  expect_equal(mean(1/dist_gamma(1, 1)), Inf)
  expect_equal(mean(1/dist_gamma(0.5, 1)), Inf)
  expect_equal(mean(1/dist_beta(1, 1)), Inf)
  expect_equal(mean(exp(exp(dist_normal()))), Inf)
  expect_equal(variance(dist_student_t(2) + 0), Inf)
  # Diverges in both directions
  expect_equal(mean(dist_cauchy(0, 1) + 1), NA_real_)
  expect_equal(
    mean(dist_transformed(dist_normal(), function(x) 1/x, function(x) 1/x)),
    NA_real_
  )
  # The variance is undefined when the mean is infinite
  expect_equal(variance(exp(dist_cauchy(0, 1))), NA_real_)
  # g(X) is undefined with positive probability
  expect_warning(m <- mean(log(dist_normal())), "undefined with probability 0.5")
  expect_equal(m, NA_real_)
})

test_that("mean() is accurate for vectors of transformed distributions", {
  # A mix of transformations and families, some of which are computed together
  # and some of which are integrated adaptively
  mu <- c(-1, 0, 2, 5)
  x <- c(
    dist_transformed(dist_normal(mu, 1), exp, log),
    abs(dist_normal(0, 1:2)),
    dist_transformed(dist_gamma(3, 2), log, exp),
    dist_transformed(dist_normal(mu, 2), function(x) x^2, sqrt),
    exp(dist_poisson(1)),
    dist_transformed(dist_normal(NA_real_, 1), exp, log)
  )
  expect_equal(
    mean(x),
    c(exp(mu + 1/2), 1:2*sqrt(2/pi), digamma(3) - log(2), mu^2 + 4, exp(exp(1) - 1), NA),
    tolerance = 1e-8
  )
  expect_equal(
    variance(x),
    c((exp(1) - 1)*exp(2*mu + 1), (1:2)^2*(1 - 2/pi), trigamma(3), 2*4*(4 + 2*mu^2),
      exp(exp(2) - 1) - exp(2*(exp(1) - 1)), NA),
    tolerance = 1e-8
  )
  expect_equal(mean(x[0]), numeric())
  expect_equal(variance(x[0]), numeric())
})

test_that("transformations unsuited to fixed quadrature are integrated adaptively", {
  # Jumps, including at or near the median (the centre of the fixed rules)
  at <- c(-2, -0.01, 0, 0.01, 0.6, 1, 3)
  for (a in at) {
    x <- dist_transformed(dist_normal(), function(x) as.numeric(x > a), function(x) x)
    expect_equal(mean(x), 1 - pnorm(a), tolerance = 1e-5)
  }
  # Kinks: E[max(X, a)]
  for (a in at) {
    x <- dist_transformed(dist_normal(), function(x) pmax(x, a), function(x) x)
    expect_equal(mean(x), a*pnorm(a) + dnorm(a), tolerance = 1e-7)
  }
  # Oscillation: E[sin(kX)] = sin(k mu) exp(-k^2 s^2/2)
  expect_equal(mean(sin(50 * dist_normal(1, 0.02))), sin(50)*exp(-1/2), tolerance = 1e-8)
})

test_that("mean() of transformations with a pole in the far tails", {
  # Inverse Box-Cox with lambda = -0.5, undefined `k` standard deviations above
  # the mean of the base distribution
  inv_bc <- function(x) ifelse(x < 2, (1 - x/2)^-2, NA)
  m <- 2*(1 - 100^-0.5)
  x <- function(k) dist_transformed(dist_normal(m, (2 - m)/k), inv_bc, function(x) 2*(1 - x^-0.5))
  # Delta method series for E[100 (1 - Z/k)^-2], which is asymptotic in 1/k
  series <- function(k) 100*sum((2*(0:8) + 1)*c(1, cumprod(2*(1:8) - 1))/k^(2*(0:8)))
  expect_equal(mean(x(30)), series(30), tolerance = 1e-8)
  expect_equal(mean(x(15)), series(15), tolerance = 1e-5)
  expect_equal(mean(x(8)), series(8), tolerance = 1e-2)
  # It is reached with a non-negligible probability
  expect_warning(out <- mean(x(3)), "undefined with probability 0.0013")
  expect_equal(out, NA_real_)
  expect_warning(out <- mean(c(x(3), x(30))), "for 1 of 2 distributions")
  expect_equal(out, c(NA, series(30)), tolerance = 1e-8)
  # It is infinite if this probability is ignored
  expect_warning(out <- mean(x(5)), "undefined with probability 2.9e-07")
  expect_equal(out, NA_real_)
})

test_that("mean() of transformed samples transforms the draws", {
  s <- list(c(0.3, -1.2, 2.5, 0.1), c(1, 2, 4))
  x <- dist_transformed(dist_sample(s), exp, log)
  expect_equal(mean(x), vapply(s, function(x) mean(exp(x)), numeric(1L)))
  expect_equal(variance(x), vapply(s, function(x) var(exp(x)), numeric(1L)))
})

test_that("mean() when g(X) overflows", {
  # Diverges, although g(x)f(x) overflows while it is still increasing
  expect_equal(mean(exp(dist_gamma(2, 1))), Inf)
  expect_equal(mean(exp(dist_exponential(1))), Inf)
  # Finite, but exp(x) overflows before the tail is negligible
  expect_warning(m <- mean(exp(dist_gamma(2, 1.01))), "Could not accurately compute")
  expect_equal(m, NA_real_)
})

test_that("mean() of transformed multivariate distributions is an error", {
  x <- dist_transformed(dist_multivariate_normal(list(1:2), list(diag(2))), exp, log)
  expect_error(mean(x), "multivariate")
})

test_that("mean() of nested transformations", {
  expect_equal(mean(exp(log(dist_gamma(2, 3)))), 2/3)
  expect_equal(mean(log(exp(dist_normal(1, 2)))), 1)
  # Directly nested dist_transformed(), with a non-monotonic inner transform
  x <- dist_transformed(
    dist_transformed(dist_normal(), function(x) x^2, sqrt),
    function(x) x + 1, function(x) x - 1
  )
  expect_equal(mean(x), 2)
  expect_equal(variance(x), 2)
})

test_that("inverses are applied automatically", {
  dist <- dist_gamma(1,1)
  log2dist <- log(dist, base = 2)
  log2dist_t <- dist_transformed(dist, log2, function(x) 2 ^ x)

  expect_equal(density(log2dist, 0.5), density(log2dist_t, 0.5))
  expect_equal(cdf(log2dist, 0.5), cdf(log2dist_t, 0.5))
  expect_equal(quantile(log2dist, 0.5), quantile(log2dist_t, 0.5))

  # test multiple transformations that get stacked together by dist_transformed
  explogdist <- exp(log(dist))
  expect_equal(density(dist, 0.5), density(explogdist, 0.5))
  expect_equal(cdf(dist, 0.5), cdf(explogdist, 0.5))
  expect_equal(quantile(dist, 0.5), quantile(explogdist, 0.5))

  # test multiple transformations created by operators (via Ops)
  explog2dist <- 2 ^ log2dist
  expect_equal(density(dist, 0.5), density(explog2dist, 0.5))
  expect_equal(cdf(dist, 0.5), cdf(explog2dist, 0.5))
  expect_equal(quantile(dist, 0.5), quantile(explog2dist, 0.5))

  # basic set of inverses
  expect_equal(density(sqrt(dist^2), 0.5), density(dist, 0.5))
  expect_equal(density(exp(log(dist)), 0.5), density(dist, 0.5))
  expect_equal(density(10^(log10(dist)), 0.5), density(dist, 0.5))
  expect_equal(density(expm1(log1p(dist)), 0.5), density(dist, 0.5))
  # (these are only defined between -1 and 1)
  unit <- dist_beta(2, 3)
  expect_equal(density(cos(acos(unit)), 0.5), density(unit, 0.5))
  expect_equal(density(sin(asin(unit)), 0.5), density(unit, 0.5))
  expect_equal(density(tan(atan(dist)), 0.5), density(dist, 0.5))
  expect_equal(density(cosh(acosh(dist + 1)) - 1, 0.5), density(dist, 0.5))
  expect_equal(density(sinh(asinh(dist)), 0.5), density(dist, 0.5))
  expect_equal(density(tanh(atanh(unit)), 0.5), density(unit, 0.5))

  expect_equal(density(dist + 1 - 1, 0.5), density(dist, 0.5))
  expect_equal(density(dist * 2 / 2, 0.5), density(dist, 0.5))

  # inverting a gamma distribution
  skip_if_not_installed("actuar")
  expect_equal(density(1/dist_gamma(4, 3), 0.5), density(dist_inverse_gamma(4, 1/3), 0.5))
  expect_equal(density(1/(1/dist_gamma(4, 3)), 0.5), density(dist_gamma(4, 3), 0.5))

})

test_that("transformed distributions' density is 0 outside of the support region", {
  dist <- dist_wrap('norm')
  expect_equal(density(exp(dist), 0)[[1]], 0)
  expect_equal(density(exp(dist), -1)[[1]], 0)

  dist <- dist_wrap('gamma', shape = 1, rate = 1)
  expect_equal(density(exp(dist), 0)[[1]], 0)
  expect_equal(density(exp(dist), 1)[[1]], 1)
})


test_that("transformed distributions' cdf is 0/1 outside of the support region", {
  dist <- dist_wrap('norm')
  expect_equal(cdf(exp(dist), 0)[[1]], 0)
  expect_equal(cdf(exp(dist), -1)[[1]], 0)
  expect_equal(cdf(-1*exp(dist), 0)[[1]], 1)
  expect_equal(cdf(-1*exp(dist), 2)[[1]], 1)
})

test_that("decreasing transformations swap the closedness of the limits", {
  # The Poisson has a closed lower limit at 0, which becomes a closed upper
  # limit at 0 once negated (so the atom there isn't clamped away).
  d <- -dist_poisson(3)
  expect_equal(field(support(d), "lim")[[1]], c(-Inf, 0))
  expect_equal(field(support(d), "closed")[[1]], c(FALSE, TRUE))
  expect_equal(density(d, 0), density(dist_poisson(3), 0))

  d <- -dist_exponential(1)
  expect_equal(field(support(d), "lim")[[1]], c(-Inf, 0))
  expect_equal(field(support(d), "closed")[[1]], c(FALSE, TRUE))
  expect_equal(density(d, -1), density(dist_exponential(1), 1))
})

test_that("unary negation operator works", {
  dist <- dist_normal(1,1)
  expect_equal(density(-dist, 0.5), density(dist, -0.5))

  dist <- dist_wrap('norm', mean = 1)
  expect_equal(density(-dist, 0.5), density(dist, -0.5))

  dist <- dist_student_t(3, mu = 1)
  expect_equal(density(-dist, 0.5), density(dist, -0.5))
})

test_that("transformed distributions pdf integrates to 1", {
  dist_names <- c('norm', 'gamma', 'beta', 'chisq', 'exp',
                  'logis', 't', 'unif', 'weibull')
  dist_args <- list(list(mean = 1, sd = 1), list(shape = 2, rate = 1),
                    list(shape1 = 3, shape2 = 5), list(df = 5),
                    list(rate = 1),
                    list(location = 1.5, scale = 1), list(df = 10),
                    list(min = 0, max = 1), list(shape = 3, scale = 1))
  names(dist_args) <- dist_names
  dist <- lapply(dist_names, function(x) do.call(dist_wrap, c(x, dist_args[[x]])))
  dist <- do.call(c, dist)
  dfun <- function(x, id, transform) density(get(transform)(dist[id]), x)[[1]]
  twoexp <- function(x) 2^x
  square <- function(x) x^2
  mult2 <- function(x) 2*x
  identity <- function(x) x
  tol <- 1e-5
  for (i in 1:length(dist)) {
    expect_equal(integrate(dfun, -Inf, Inf, id = i, transform = 'identity')$value, 1, tolerance = tol)
    expect_equal(integrate(dfun, -Inf, Inf, id = i, transform = 'exp')$value, 1, tolerance = tol)
    expect_equal(integrate(dfun, -Inf, Inf, id = i, transform = 'twoexp')$value, 1, tolerance = tol)
    expect_equal(integrate(dfun, -Inf, Inf, id = i, transform = 'mult2')$value, 1, tolerance = tol)
    lower_bound <- field(support(dist[[i]]), "lim")[[1]][1]
    if (near(lower_bound, 0)) {
      expect_equal(integrate(dfun, -Inf, 5, id = i, transform = 'log')$value, 1, tolerance = tol)
      expect_equal(integrate(dfun, -Inf, Inf, id = i, transform = 'square')$value, 1, tolerance = tol)
    }
  }
})


test_that("monotonically decreasing transformations (#100)", {
  dist <- dist_lognormal()

  expect_equal(
    quantile(-dist, 0.2), -quantile(dist, 1 - 0.2)
  )
  expect_equal(
    quantile(1/dist, 0.2), 1/quantile(dist, 1 - 0.2)
  )
  expect_equal(
    quantile(-1/dist, 0.7), -1/quantile(dist, 0.7)
  )

  expect_equal(
    cdf(-dist, -2), 1 - cdf(dist, 2)
  )
  expect_equal(
    cdf(1/dist, 2), 1 - cdf(dist, 1/2)
  )
  expect_equal(
    cdf(-1/dist, -2), cdf(dist, 1/2)
  )
})

test_that("transformed_dir() classifies transformation direction (#129)", {
  base <- function(m, s) distributional:::dist_elem(dist_normal(m, s), 1)
  expect_identical(transformed_dir(exp, base(2, 1)), 1L)
  expect_identical(transformed_dir(function(x) x^2, base(2.3, 0.45)), 1L)
  expect_identical(transformed_dir(function(x) x^2, base(0.5, 1)), 0L)
  expect_identical(transformed_dir(function(x) -x, base(0, 1)), -1L)
  expect_identical(transformed_dir(function(x) x^3, base(0, 1)), 1L)
  # identity shortcut used heavily by ggdist
  expect_identical(transformed_dir(function(x) x, base(0, 1)), 1L)
})

test_that("sqrt-scale transformed quantiles are ascending (fabletools#442)", {
  d <- dist_transformed(dist_normal(2.3, 0.45), function(x) x^2, function(x) sqrt(x))
  q <- unlist(quantile(d, c(0.001, 0.01, 0.5, 0.99, 0.999)))
  expect_false(is.unsorted(q))
})

test_that("support and cdf of x^2 over a Normal (#129)", {
  d <- dist_transformed(dist_normal(2.3, 0.45), function(x) x^2, function(x) sqrt(x))
  # Mapping the limits of the normal would give (Inf, Inf)
  expect_equal(field(support(distributional:::dist_elem(d, 1)), "lim")[[1]], c(0, Inf))
  expect_equal(unlist(cdf(d, c(1, 5, 10))), pnorm(sqrt(c(1, 5, 10)), 2.3, 0.45))
})

test_that("non-monotonic transformations of discrete distributions enumerate the support", {
  # (Y - 3)^2 >= 4 when Y <= 1 or Y >= 5
  x <- (dist_poisson(3) - 3)^2
  expect_equal(mean(x >= 4), ppois(1, 3) + ppois(4, 3, lower.tail = FALSE))
  expect_equal(mean(x > 4), ppois(0, 3) + ppois(5, 3, lower.tail = FALSE))
  expect_equal(mean(x < 4), ppois(4, 3) - ppois(1, 3))
  expect_equal(cdf(x, c(0, 1, 4, 4.5, -1))[[1]], c(
    dpois(3, 3), ppois(4, 3) - ppois(1, 3), ppois(5, 3) - ppois(0, 3),
    ppois(5, 3) - ppois(0, 3), 0
  ))
  expect_equal(cdf(x, 4, tail = "upper"), ppois(0, 3) + ppois(5, 3, lower.tail = FALSE))
  expect_equal(point_mass_at(x, c(0, 1, 2, 4)), c(dpois(3, 3), dpois(2, 3) + dpois(4, 3), 0, dpois(1, 3) + dpois(5, 3)))
  expect_equal(density(x, 4), dpois(1, 3) + dpois(5, 3))
  expect_equal(density(x, c(1, 2))[[1]], c(dpois(2, 3) + dpois(4, 3), 0))

  # Finite support is enumerated exactly, and vectors of distributions
  x <- (dist_binomial(10, c(0.5, 0.3)) - 5)^2
  expect_equal(cdf(x, 4), c(sum(dbinom(3:7, 10, 0.5)), sum(dbinom(3:7, 10, 0.3))))
  expect_equal(cdf(x, 4, tail = "upper"), 1 - c(sum(dbinom(3:7, 10, 0.5)), sum(dbinom(3:7, 10, 0.3))))
  expect_equal(cdf(x, 25), c(1, 1))

  # The far tails of an infinite support
  x <- abs(dist_poisson(1e7) - 1e7)
  expect_equal(cdf(x, 100), ppois(1e7 + 100, 1e7) - ppois(1e7 - 101, 1e7))

  # Too many support points to enumerate
  x <- abs(dist_poisson(1e13) - 1e13)
  expect_warning(p <- cdf(x, 100), "non-monotonic")
  expect_equal(p, NA_real_)
  expect_equal(suppressWarnings(mean(x >= 100)), NA_real_)

  expect_equal(point_mass_at((dist_normal() - 1)^2, 4), 0)
})

test_that("quantiles of non-monotonic transformations of discrete distributions", {
  # The smallest y with P(Y <= y) >= p, from the probabilities of each y
  expect_quantiles <- function(x, y, mass, p) {
    mass <- tapply(mass, y, sum)
    y <- as.numeric(names(mass))
    expect_equal(quantile(x, p)[[1]], vapply(p, function(p) y[which(cumsum(mass) >= p)[1]], 0))
    expect_equal(quantile(x, p, tail = "upper"), quantile(x, 1 - p))
  }
  p <- c(0.001, 0.1, 0.5, 0.77, 0.95, 0.999)
  expect_quantiles((dist_poisson(3) - 3)^2, (0:60 - 3)^2, dpois(0:60, 3), p)
  expect_quantiles(abs(dist_binomial(10, 0.3) - 4), abs(0:10 - 4), dbinom(0:10, 10, 0.3), p)
  expect_quantiles(-(dist_poisson(3) - 3)^2, -(0:60 - 3)^2, dpois(0:60, 3), p)
  expect_quantiles(sin(dist_poisson(3)), sin(0:60), dpois(0:60, 3), p)

  # The c.d.f. at a point gives the point, in both tails
  x <- (dist_poisson(3) - 3)^2
  expect_equal(quantile(x, cdf(x, (0:9)^2)[[1]])[[1]], (0:9)^2)
  expect_equal(quantile(x, cdf(x, (0:9)^2, tail = "upper")[[1]], tail = "upper")[[1]], (0:9)^2)
  # With small probabilities in the upper tail
  expect_equal(quantile(x, 1e-6, tail = "upper"), 121)

  # Limits of the support
  expect_equal(quantile(x, c(0, 1))[[1]], c(0, Inf))
  expect_equal(quantile(x, c(0, 1), tail = "upper")[[1]], c(Inf, 0))
  expect_equal(quantile(-x, c(0, 1))[[1]], c(-Inf, 0))
  expect_equal(quantile(abs(dist_binomial(10, 0.3) - 4), c(0, 1))[[1]], c(0, 6))
  # In the tail that isn't enumerated
  expect_warning(q <- quantile(x, 1e-13, tail = "upper"), "non-monotonic")
  expect_equal(q, NA_real_)

  # Methods using quantiles, for a vector which also has monotonic, continuous
  # and missing distributions
  expect_equal(median(x), 1)
  expect_equal(hilo(x), new_hilo(0, 16, 95))
  x <- c(x, dist_poisson(3)^2, dist_missing(), dist_gamma(2, 1)^2, x)
  expect_no_warning(m <- median(x))
  expect_equal(m, c(1, 9, NA, qgamma(0.5, 2, 1)^2, 1))

  # Too many points to enumerate, or an undefined transformation
  expect_warning(q <- median(abs(dist_poisson(1e13) - 1e13)), "non-monotonic")
  expect_equal(q, NA_real_)
  expect_warning(q <- median(sqrt((dist_poisson(3) - 3)^2 - 1)), "undefined")
  expect_equal(q, NA_real_)
})

test_that("Ops between unrelated non-transformed distributions error", {
  expect_error(dist_poisson(2) * dist_gamma(2, 1), "not supported")
  expect_error(dist_poisson(2) / dist_gamma(2, 1), "not supported")
})

test_that("Ops between a distribution and itself are independent (#198)", {
  x <- sqrt(dist_gamma(3, 1))
  y <- x
  z <- sqrt(dist_gamma(3, 1))
  for (other in list(x, y, z)) {
    expect_equal(variance(x + other), 2 * variance(x), tolerance = 1e-4)
    expect_equal(variance(x - other), 2 * variance(x), tolerance = 1e-4)
    for (op in list(`*`, `/`, `^`, `%%`, `%/%`)) {
      expect_error(op(x, other), "not supported")
    }
  }
  expect_error(x * x, "dist_transformed\\(\\)")
  expect_error(exp(x) / (1 + exp(x)), "not supported")
  n <- dist_normal(1, 1)
  expect_equal(n + n, dist_normal(2, sqrt(2)))

  # One random variable, used several times
  expect_equal(variance(dist_transformed(n, function(x) x + x)), 4)
  expect_equal(mean(dist_transformed(x, function(x) x * x)), 3)
  expect_equal(
    mean(dist_transformed(n, function(x) exp(x) / (1 + exp(x)))),
    mean(dist_transformed(n, stats::plogis, stats::qlogis))
  )

  # Draws of samples are paired
  s <- dist_sample(list(c(1, 2, 4)))
  expect_equal(s * s, dist_sample(list(c(1, 4, 16))))
})

test_that("transformed distributions are vectorised over n > 1 with one transform", {
  d <- dist_transformed(dist_normal(1:3, c(1, 2, 0.5)), exp, log)
  ref <- dist_lognormal(1:3, c(1, 2, 0.5))
  expect_equal(format(d), paste0("t(", format(dist_normal(1:3, c(1, 2, 0.5))), ")"))
  expect_equal(density(d, 2), density(ref, 2))
  expect_equal(cdf(d, 2), cdf(ref, 2))
  expect_equal(cdf(d, 2, tail = "upper"), cdf(ref, 2, tail = "upper"))
  expect_equal(quantile(d, 0.3), quantile(ref, 0.3))
  expect_equal(quantile(d, 0.3, tail = "upper"), quantile(ref, 0.3, tail = "upper"))
  # Paired and mapped arguments
  expect_equal(density(d, list(c(1, 2, 3)))[[1]], density(ref, list(c(1, 2, 3)))[[1]])
  expect_equal(density(d, c(1, 2)), density(ref, c(1, 2)))
  expect_equal(unlist(field(support(d), "lim")), rep(c(0, Inf), 3))
  # The transformation is shared, so there is a single group
  expect_equal(length(d@x), 1L)
  expect_equal(vapply(generate(d, times = 4), length, 1L), rep(4L, 3))
  expect_true(all(unlist(generate(d, 10)) > 0))
  expect_equal(mean(d), unlist(lapply(1:3, function(i) mean(d[i]))))
  expect_equal(variance(d), unlist(lapply(1:3, function(i) variance(d[i]))))
})

test_that("transformed distributions in one vector with different transforms", {
  d <- c(
    dist_transformed(dist_normal(0, 1), exp, log),
    dist_transformed(dist_normal(1, 2), function(x) -x, function(x) -x),
    dist_transformed(dist_normal(2, 1), exp, log),
    dist_transformed(dist_normal(3, 1), function(x) x + 1, function(x) x - 1)
  )
  one <- function(f, ...) unlist(lapply(seq_along(d), function(i) f(d[i], ...)))
  expect_equal(density(d, 1.5), one(density, 1.5))
  expect_equal(cdf(d, 1.5), one(cdf, 1.5))
  expect_equal(cdf(d, 1.5, tail = "upper"), one(cdf, 1.5, tail = "upper"))
  expect_equal(quantile(d, 0.2), one(quantile, 0.2))
  expect_equal(quantile(d, 0.2, tail = "upper"), one(quantile, 0.2, tail = "upper"))
  expect_equal(
    density(d, 1:4 / 2),
    lapply(1:4, function(i) density(d[i], 1:4 / 2)[[1]])
  )
  expect_equal(density(d, list(1:4 / 2))[[1]], vapply(1:4, function(i) density(d[i], i / 2), 0))
  expect_equal(median(d), one(median))
  expect_equal(mean(d), one(mean))
  expect_equal(variance(d), one(variance))
  expect_equal(vapply(generate(d, times = 3), length, 1L), rep(3L, 4))
  expect_equal(format(d), c("t(N(0, 1))", "t(N(1, 4))", "t(N(2, 1))", "t(N(3, 1))"))
  # Decreasing transform swaps tails alongside increasing ones
  expect_equal(cdf(d[2], 0), pnorm(0, 1, 2, lower.tail = FALSE))
  expect_equal(unlist(field(support(d), "lim")), c(0, Inf, -Inf, Inf, 0, Inf, -Inf, Inf))
})

test_that("transformed distributions of mixed inner families", {
  d <- dist_transformed(c(dist_normal(0, 1), dist_gamma(2, 1), dist_poisson(3)), function(x) 2 * x, function(x) x / 2)
  one <- function(f, ...) unlist(lapply(seq_along(d), function(i) f(d[i], ...)))
  expect_equal(cdf(d, 2), one(cdf, 2))
  expect_equal(quantile(d, 0.4), one(quantile, 0.4))
  expect_equal(density(d, 2), one(density, 2))
  expect_equal(format(d), c("t(N(0, 1))", "t(Gamma(2, 1))", "t(Pois(3))"))
  expect_equal(vapply(generate(d, times = 5), length, 1L), rep(5L, 3))
})

test_that("cdf of decreasing transformations of discrete distributions keeps the mass at the threshold", {
  prob <- function(x) mean(x)
  y <- -dist_poisson(3)
  # P(-Y <= -k) = P(Y >= k)
  expect_equal(cdf(y, -2), ppois(1, 3, lower.tail = FALSE))
  expect_equal(cdf(y, -2, tail = "upper"), ppois(1, 3))
  expect_equal(cdf(y, -(0:6))[[1]], ppois(-1:5, 3, lower.tail = FALSE))
  expect_equal(cdf(y, -(0:6), tail = "upper")[[1]], ppois(-1:5, 3))
  expect_equal(cdf(y, 0), 1)
  expect_equal(cdf(y, 0, tail = "upper"), 0)
  # Between the support points there is no mass
  expect_equal(cdf(y, -2.5), ppois(2, 3, lower.tail = FALSE))
  expect_equal(prob(y >= -2), ppois(2, 3))
  expect_equal(prob(y > -2), ppois(1, 3))
  expect_equal(prob(y < -2), ppois(2, 3, lower.tail = FALSE))
  expect_equal(prob(y <= -2), ppois(1, 3, lower.tail = FALSE))

  # Inexact inverses: -0.3 / -0.1 is 2.9999999999999996
  y <- -0.1 * dist_poisson(3)
  q <- -c(0, 0.1, 0.2, 0.3, 0.7)
  expect_equal(cdf(y, q)[[1]], ppois(c(0, 1, 2, 3, 7) - 1, 3, lower.tail = FALSE))
  expect_equal(prob(y >= q), ppois(c(0, 1, 2, 3, 7), 3))
  expect_equal(prob(y < q), ppois(c(0, 1, 2, 3, 7), 3, lower.tail = FALSE))

  # Other decreasing transformations, and those of mixed distributions
  expect_equal(cdf(1 / dist_poisson(3), 0.5), ppois(1, 3, lower.tail = FALSE))
  x <- -dist_inflated(dist_normal(), 0.2, 0)
  expect_equal(cdf(x, 0), 0.6)
  expect_equal(cdf(x, 0, tail = "upper"), 0.4)

  # The cdf of continuous distributions is unchanged
  expect_equal(cdf(-dist_normal(1), -0.5), pnorm(0.5, 1, lower.tail = FALSE))

  # Increasing and decreasing transformations in one vector, with rep()
  x <- rep(c(-dist_poisson(3), 2 * dist_poisson(3), -dist_normal()), 2)
  q <- c(-2, 4, 1, -3, 6, -1)
  expect_equal(
    cdf(x, list(q))[[1]],
    c(ppois(1, 3, lower.tail = FALSE), ppois(2, 3), pnorm(1),
      ppois(2, 3, lower.tail = FALSE), ppois(3, 3), pnorm(-1))
  )
  expect_equal(
    cdf(x, list(q), tail = "upper")[[1]],
    c(ppois(1, 3), ppois(2, 3, lower.tail = FALSE), pnorm(1, lower.tail = FALSE),
      ppois(2, 3), ppois(3, 3, lower.tail = FALSE), pnorm(-1, lower.tail = FALSE))
  )
  expect_equal(cdf(c(-dist_poisson(3), NA), -2), c(ppois(1, 3, lower.tail = FALSE), NA))
})

test_that("quantiles of transformed discrete distributions invert the cdf", {
  p <- c(0.01, 0.1, 0.3, 0.5, 0.7, 0.9, 0.99)
  # The smallest y with P(-Y <= y) >= p is -k for the largest k with P(Y >= k) >= p
  expect_equal(quantile(-dist_poisson(3), p)[[1]], -qpois(p, 3, lower.tail = FALSE))
  expect_equal(quantile(0.1 * dist_poisson(3), p)[[1]], 0.1 * qpois(p, 3))
  expect_equal(quantile(2 * dist_poisson(3), p)[[1]], 2 * qpois(p, 3))
  expect_equal(quantile(-dist_poisson(3), p, tail = "upper")[[1]], -qpois(p, 3))

  # At the probabilities of the support points, in both tails
  for (y in list(-dist_poisson(3), -0.1 * dist_poisson(3), 0.1 * dist_poisson(3), 2 * dist_poisson(3))) {
    pts <- unique(quantile(y, p)[[1]])
    expect_equal(quantile(y, cdf(y, pts)[[1]])[[1]], pts)
  }
  y <- -dist_poisson(3)
  pts <- -(0:8)
  expect_equal(quantile(y, cdf(y, pts, tail = "upper")[[1]], tail = "upper")[[1]], pts)
  expect_equal(quantile(y, ppois(1, 3, lower.tail = FALSE)), -2)
  expect_equal(quantile(y, ppois(1, 3), tail = "upper"), -2)
  expect_equal(quantile(y, c(0, 1))[[1]], c(-Inf, 0))
  expect_equal(quantile(-dist_normal(), 0.3), -qnorm(0.7))
})

test_that("density of transformed discrete distributions is the mass at the preimage", {
  y <- 2 * dist_poisson(3)
  expect_equal(density(y, 4), dpois(2, 3))
  expect_equal(density(y, c(0, 2, 3, 4, -2))[[1]], c(dpois(0:2, 3)[c(1, 2)], 0, dpois(2, 3), 0))
  expect_equal(density(0.1 * dist_poisson(3), c(0.1, 0.2, 0.3, 0.25))[[1]], c(dpois(1:3, 3), 0))
  expect_equal(density(-dist_poisson(3), -(0:3))[[1]], dpois(0:3, 3))
  expect_equal(density(exp(dist_poisson(3)), exp(2)), dpois(2, 3))
  expect_equal(density(dist_binomial(5, 0.4) + 0.5, 2.5), dbinom(2, 5, 0.4))
  expect_equal(log_density(y, 4), dpois(2, 3, log = TRUE))
  expect_equal(density(y, 4, log = TRUE), dpois(2, 3, log = TRUE))

  # The masses sum to 1 over the image of the support
  expect_equal(sum(density(0.1 * dist_poisson(3), (0:50) / 10)[[1]]), 1)

  # Continuous bases keep the Jacobian, also alongside discrete bases
  d <- dist_transformed(c(dist_normal(0, 1), dist_poisson(3)), function(x) 2 * x, function(x) x / 2)
  expect_equal(density(d, list(c(1, 4)))[[1]], c(dnorm(0.5) / 2, dpois(2, 3)))
  expect_equal(density(exp(dist_normal()), 2), dlnorm(2))

  # Vectors with rep(), missing distributions and other families
  x <- rep(c(2 * dist_poisson(3), dist_normal()), 2)
  expect_equal(density(x, list(c(4, 0, 3, 1)))[[1]], c(dpois(2, 3), dnorm(0), 0, dnorm(1)))
  expect_equal(density(c(2 * dist_poisson(3), NA), 4), c(dpois(2, 3), NA))

  # Likelihoods of transformed counts are those of the counts
  expect_equal(likelihood(y, list(c(2, 4, 6))), prod(dpois(1:3, 3)))
  expect_equal(likelihood(y, list(c(2, 4, 6)), log = TRUE), sum(dpois(1:3, 3, log = TRUE)))
  expect_equal(likelihood(y, list(c(2, 3))), 0)
})

test_that("hdr() of transformed distributions", {
  # The 95% HDR of exp(X), X ~ Gamma(2, 1), with density log(y) / y^2 for y > 1
  f <- function(y) log(y) / y^2
  ends <- function(a) {
    c(stats::uniroot(function(y) f(y) - a, c(1, exp(0.5)), tol = 1e-12)$root,
      stats::uniroot(function(y) f(y) - a, c(exp(0.5), 1e8), tol = 1e-12)$root)
  }
  a <- stats::uniroot(function(a) diff(pgamma(log(ends(a)), 2)) - 0.95, c(1e-6, f(exp(0.5)) - 1e-6), tol = 1e-14)$root
  x <- hdr(exp(dist_gamma(2, 1)), n = 1e4)
  expect_equal(c(hilo(x)[[1]]$lower, hilo(x)[[1]]$upper), ends(a), tolerance = 0.01)

  # A transformed discrete distribution has the HDR of the base, transformed
  x <- hdr(2 * dist_poisson(3))
  y <- hdr(dist_poisson(3))
  expect_equal(hilo(x)[[1]]$lower, hilo(y)[[1]]$lower * 2)
  expect_equal(hilo(x)[[1]]$upper, hilo(y)[[1]]$upper * 2)

  # Vectors of transformed and other distributions
  x <- hdr(c(2 * dist_poisson(3), exp(dist_gamma(2, 1)), dist_normal()))
  expect_length(x, 3)
  expect_equal(hilo(x)[[3]]$upper, qnorm(0.975))
})

test_that("support() of transformed discrete distributions", {
  sup <- function(x) list(
    x = vctrs::field(support(x), "x")[[1]],
    lim = vctrs::field(support(x), "lim")[[1]],
    closed = vctrs::field(support(x), "closed")[[1]]
  )
  # Integers are mapped to integers
  expect_equal(sup(-dist_poisson(3)), list(x = integer(), lim = c(-Inf, 0), closed = c(FALSE, TRUE)))
  expect_equal(format(support(-dist_poisson(3))), "{...,-1,0}")
  expect_equal(sup(-dist_binomial(4, 0.5)), list(x = integer(), lim = c(-4, 0), closed = c(TRUE, TRUE)))
  expect_equal(sup(2 * dist_poisson(3))$x, integer())
  expect_equal(sup(dist_poisson(3)^2)$x, integer())
  expect_equal(sup(dist_geometric(0.3) - 5), list(x = integer(), lim = c(-5, Inf), closed = c(TRUE, FALSE)))

  # Integers aren't mapped to integers
  expect_equal(sup(0.1 * dist_poisson(3)), list(x = double(), lim = c(0, Inf), closed = c(TRUE, FALSE)))
  expect_equal(sup(dist_poisson(3) + 0.5)$x, double())
  expect_equal(sup(sqrt(dist_poisson(3)))$x, double())
  expect_equal(sup(exp(dist_poisson(3)))$x, double())
  expect_equal(format(support(0.1 * dist_poisson(3))), "[0,Inf)")

  # Logical support is kept only for 0 and 1
  expect_equal(sup(1 - dist_bernoulli(0.3))$x, logical())
  expect_equal(sup(2 * dist_bernoulli(0.3))$x, integer())
  expect_equal(sup(0.5 * dist_bernoulli(0.3))$x, double())

  # Truncating a transformed count off the integers
  x <- dist_truncated(0.1 * dist_poisson(3), lower = 0.25)
  expect_equal(cdf(x, 0.3), dpois(3, 3) / ppois(2, 3, lower.tail = FALSE))
  expect_equal(cdf(x, 0.45), (ppois(4, 3) - ppois(2, 3)) / ppois(2, 3, lower.tail = FALSE))
  expect_equal(quantile(x, 0.01), 0.3)
  expect_equal(density(x, 0.4), dpois(4, 3) / ppois(2, 3, lower.tail = FALSE))
})

test_that("odd integer powers are invertible for negative values", {
  for (k in c(3, 5)) {
    y <- dist_normal()^k
    at <- c(-2, -1, -0.5, 0.5, 1, 2)
    root <- sign(at) * abs(at)^(1/k)
    expect_equal(unlist(cdf(y, at)), pnorm(root), tolerance = 1e-6)
    expect_equal(unlist(density(y, at)), dnorm(root) * abs(at)^(1/k - 1) / k, tolerance = 1e-4)
  }
  y <- dist_normal()^3
  expect_equal(density(y, -1), dnorm(-1) / 3, tolerance = 1e-6)
  expect_equal(cdf(y, -1), pnorm(-1))
  expect_no_error(hdr(y))
})

test_that("odd roots of a normal use R's x^(1/3) forward transform", {
  y <- dist_normal(5, 1)^(1/3)
  expect_equal(cdf(y, 1.7), pnorm(1.7^3, 5, 1))
  expect_equal(density(y, 1.7), dnorm(1.7^3, 5, 1) * 3 * 1.7^2, tolerance = 1e-5)
})

test_that("mean() distinguishes slowly converging and divergent tails", {
  # E[T^2] = v / (v - 2) for v > 2
  for (v in c(2.001, 2.01, 2.05)) {
    expect_equal(mean(dist_student_t(v)^2), v / (v - 2), tolerance = 1e-6)
  }
  for (v in c(1.5, 1.95, 1.999, 2)) {
    expect_equal(mean(dist_student_t(v)^2), Inf)
  }
  # exp(x) overflows before the sum converges, so it isn't known to be finite
  p <- 0.64
  expect_warning(m <- mean(exp(dist_geometric(p))), "Could not accurately compute")
  expect_equal(m, NA_real_)
  expect_equal(mean(exp(dist_geometric(0.66))), 0.66 / (1 - 0.34 * exp(1)), tolerance = 1e-8)
  expect_equal(mean(exp(dist_geometric(0.63))), Inf)
})

test_that("mean() ignores small probabilities of an undefined transformation", {
  above_0 <- function(mu, f) {
    integrate(function(x) f(x) * dnorm(x, mu), 0, mu + 20, rel.tol = 1e-10)$value / pnorm(mu)
  }
  expect_warning(m <- mean(sqrt(dist_normal(5, 1))), "have probability 2.9e-07")
  expect_equal(m, above_0(5, sqrt), tolerance = 1e-8)
  expect_warning(v <- variance(sqrt(dist_normal(5, 1))), "variance ignores")
  expect_equal(v, 5 + dnorm(5) / pnorm(5) - m^2, tolerance = 1e-7)
  expect_warning(m <- mean(log(dist_normal(4, 1))), "dist_truncated")
  expect_equal(m, above_0(4, log), tolerance = 1e-7)
  # The same as truncating, which doesn't warn
  expect_no_warning(m2 <- mean(log(dist_truncated(dist_normal(4, 1), lower = 0))))
  expect_equal(m, m2, tolerance = 1e-8)
  # In the upper tail, both tails, and of a nested transformation
  expect_warning(m <- mean(sqrt(5 - dist_normal())), "ignores")
  expect_equal(m, above_0(5, sqrt), tolerance = 1e-8)
  expect_warning(m <- mean(dist_transformed(dist_normal(), function(x) sqrt(25 - x^2), identity)), "5.7e-07")
  expect_equal(m, integrate(function(x) sqrt(25 - x^2) * dnorm(x), -5, 5, rel.tol = 1e-10)$value / (1 - 2 * pnorm(-5)), tolerance = 1e-7)
  x <- dist_transformed(dist_transformed(dist_normal(5, 1), sqrt, function(x) x^2), function(x) x + 1, function(x) x - 1)
  expect_warning(m <- mean(x), "ignores")
  expect_equal(m, above_0(5, sqrt) + 1, tolerance = 1e-8)
  # Of a discrete distribution
  g <- function(x) ifelse(x < 1, NA, x)
  expect_warning(m <- mean(dist_transformed(dist_poisson(12), g, identity)), "6.1e-06")
  expect_equal(m, 12 / (1 - exp(-12)))

  # Negligible probabilities are ignored silently
  expect_no_warning(m <- mean(sqrt(dist_normal(6, 1))))
  expect_equal(m, above_0(6, sqrt), tolerance = 1e-8)
  for (z in c(7.02, 7.0318, 7.04)) {
    expect_no_warning(v <- variance(sqrt(dist_normal(z, 1))))
    expect_false(is.na(v))
  }
  for (mu in c(25, 30)) {
    expect_no_warning(m <- mean(dist_transformed(dist_poisson(mu), g, identity)))
    expect_equal(m, mu)
  }
  # Larger probabilities, and those between defined values, aren't
  expect_warning(m <- mean(sqrt(dist_normal(3, 1))), "is `NA`, as the transformation is undefined with probability 0.0013")
  expect_equal(m, NA_real_)
  gap <- function(x) ifelse(abs(x) < 0.5, NA, x)
  expect_warning(m <- mean(dist_transformed(dist_normal(), gap, identity)), "is `NA`")
  expect_equal(m, NA_real_)
})

test_that("mean() gives one warning for a vector of transformed distributions", {
  x <- sqrt(dist_normal(c(0, 2, 5, 4.5, 10), 1))
  w <- testthat::capture_warnings(m <- mean(x))
  expect_length(w, 1L)
  expect_match(w, "is `NA` for 2 of 5 distributions.*up to 0.5")
  expect_match(w, "ignores.* for 2 of 5 distributions.*up to 3.4e-06")
  expect_equal(is.na(m), c(TRUE, TRUE, FALSE, FALSE, FALSE))
  # Including components of mixtures
  x <- sqrt(dist_mixture(dist_normal(5, 1), dist_normal(4.5, 1), weights = c(0.5, 0.5)))
  w <- testthat::capture_warnings(m <- mean(c(x, x)))
  expect_length(w, 1L)
})

test_that("mean() of vectors of transformed discrete distributions", {
  # Several families and transformations, including those without finite moments
  k <- c(0.5, 3, 200)
  x <- c(
    dist_transformed(dist_poisson(k), function(x) x^2, sqrt),
    dist_transformed(dist_binomial(5, 0.3), exp, log),
    2 * dist_poisson(1e6) + 1,
    dist_transformed(dist_geometric(c(0.5, 0.8)), exp, log),
    dist_transformed(dist_poisson(NA), exp, log),
    dist_transformed(dist_poisson(2), log, exp)
  )
  expect_equal(mean(x), c(
    k + k^2, (0.7 + 0.3 * exp(1))^5, 2e6 + 1, Inf, 0.8 / (1 - 0.2 * exp(1)), NA, -Inf
  ))
  expect_equal(variance(x), c(
    4 * k^3 + 6 * k^2 + k, (0.7 + 0.3 * exp(2))^5 - (0.7 + 0.3 * exp(1))^10, 4e6,
    NA, Inf, NA, NA
  ))
  expect_equal(mean(x), vapply(seq_along(x), function(i) mean(x[i]), numeric(1L)))
  # With undefined values
  g <- function(x) ifelse(x < 1, NA, x)
  expect_warning(
    m <- mean(dist_transformed(dist_poisson(c(1, 12, 40)), g, identity)),
    "`NA` for 1 of 3 distributions.*ignores.* for 1 of 3 distributions"
  )
  expect_equal(m, c(NA, 12 / (1 - exp(-12)), 40))
})

test_that("limits of the support aren't from limits which contradict the transformation", {
  x <- dist_normal(10, 1)^2
  expect_equal(field(support(x), "lim")[[1]], c(0, Inf))
  expect_equal(cdf(x, 81), pnorm(9, 10))
  expect_equal(density(x, 81), dnorm(9, 10) / 18, tolerance = 1e-6)
  # Both limits are 0
  x <- dist_transformed(dist_normal(10, 1), function(x) 1 / x, function(x) 1 / x)
  expect_equal(cdf(x, 0.1), 0.5)
  expect_equal(density(x, 0.1), dnorm(0) * 100, tolerance = 1e-6)
  # Limits which are in order are kept
  expect_equal(field(support(dist_uniform(1, 2)^2), "lim")[[1]], c(1, 4))
  expect_equal(field(support(-dist_uniform(1, 2)), "lim")[[1]], c(-2, -1))
})

test_that("transformations of missing distributions", {
  x <- c(
    dist_transformed(dist_missing(1), exp, log),
    dist_transformed(dist_missing(1), function(x) x^2, sqrt),
    exp(dist_normal())
  )
  expect_no_warning({
    expect_equal(density(x, 1), c(NA, NA, dlnorm(1)))
    expect_equal(cdf(x, 1), c(NA, NA, 0.5))
    expect_equal(field(support(x), "lim"), list(c(NA_real_, NA_real_), c(NA_real_, NA_real_), c(0, Inf)))
  })
})

test_that("inverses which are for another part of the transformation", {
  # sqrt() is positive
  x <- dist_normal(-10, 1)^2
  expect_equal(cdf(x, 81), pnorm(-9, -10, lower.tail = FALSE))
  expect_equal(cdf(x, 81, tail = "upper"), pnorm(-9, -10))
  expect_equal(density(x, 81), dnorm(-9, -10) / 18, tolerance = 1e-6)
  expect_equal(quantile(x, 0.3), qnorm(0.7, -10)^2)
  expect_equal(cdf(dist_normal(c(-10, 10), 1)^2, 81), pnorm(c(-1, -1)))
  # asin() and atan() are the nearest to 0
  x <- dist_normal(3, 0.1)
  expect_equal(cdf(sin(x), 0.1), pnorm(pi - asin(0.1), 3, 0.1, lower.tail = FALSE))
  expect_equal(cdf(tan(x), -0.1), pnorm(pi - atan(0.1), 3, 0.1))
  # On the integers
  x <- (dist_poisson(2) - 30)^2
  expect_equal(cdf(x, 28^2), ppois(1, 2, lower.tail = FALSE))
  expect_equal(density(x, c(28, 29)^2)[[1]], dpois(2:1, 2))
})

test_that("linear transformations with different constants are computed together", {
  calls <- 0
  a <- c(1, -2, 0.5, 100)
  b <- c(2, -3, 0.1, 1)
  x <- (dist_student_t(5) * b + a) / 2
  group <- function(x) transformed_by_group(x@x[[1]], function(dist, tf, inv, idx) {
    calls <<- calls + 1
    seq_along(idx)
  })
  expect_equal(group(x), 1:4)
  expect_equal(calls, 1)

  # The same as each distribution on its own, and as the exact values
  q <- c(0, 1, 0.3, 50)
  z <- (2 * q - a) / b
  expect_equal(cdf(x, list(q))[[1]], pt(z * sign(b), 5))
  expect_equal(density(x, list(q))[[1]], dt(z, 5) * 2 / abs(b))
  expect_equal(quantile(x, 0.9), (qt(0.9, 5) * abs(b) + a) / 2)
  y <- dist_exponential(1) * b + a
  expect_equal(field(support(y), "lim"), list(c(1, Inf), c(-Inf, -2), c(0.5, Inf), c(100, Inf)))
  expect_equal(field(support(y), "closed"), list(c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, FALSE), c(TRUE, FALSE)))
  for (i in 1:4) {
    expect_equal(support(y[i]), support(y)[i])
    expect_equal(density(y[i], a[i]), density(y, list(a))[[1]][i])
  }
  g <- generate(y, list(c(2, 0, 3, 1)))
  expect_equal(lengths(g), c(2, 0, 3, 1))
  expect_true(all(g[[1]] >= 1) && all(g[[3]] >= 0.5) && g[[4]] >= 100)

  # Discrete distributions, where decreasing transformations include the mass
  k <- dist_poisson(3) * c(2, -1, 0.1) + c(0, 5, 0)
  expect_equal(cdf(k, list(c(4, 3, 0.3)))[[1]], c(ppois(2, 3), 1 - ppois(1, 3), ppois(3, 3)))
  expect_equal(density(k, list(c(3, 3, 0.3)))[[1]], c(0, dpois(2, 3), dpois(3, 3)))
  expect_equal(vapply(field(support(k), "x"), typeof, ""), c("integer", "integer", "double"))

  # In order with other transformations, and with missing distributions
  mixed <- c(exp(dist_normal(1)), y[1:2], dist_missing(1), y[3:4])
  expect_equal(quantile(mixed, 0.5), c(exp(1), quantile(y, 0.5)[1:2], NA, quantile(y, 0.5)[3:4]))
})

test_that("other transformations with different constants are computed together", {
  k <- c(0.5, 2, 3, 1.5)
  base <- dist_gamma(2, 1:4)
  calls <- 0
  groups <- function(x) {
    calls <<- 0
    transformed_by_group(x@x[[1]], function(dist, tf, inv, idx) {
      calls <<- calls + 1
      idx
    })
    calls
  }
  cases <- list(
    log(base + k), exp(k * base), log(base + k, base = 2), k / base, sqrt(base * k + 1)^3,
    k^base, exp(-base)^2 * k, base^(k / 4), base^(2 * k + 0.1),
    dist_poisson(1:4)^2 * k, tanh(dist_normal(0, 1) - k)
  )
  for (x in cases) {
    expect_equal(groups(x), 1)
    # The same as each distribution on its own
    each <- function(f, ...) unlist(lapply(1:4, function(i) f(x[i], ...)))
    p <- c(0.2, 1e-6, 0.999999, 1)
    expect_equal(quantile(x, 0.3), each(quantile, 0.3))
    expect_equal(quantile(x, list(p))[[1]], vapply(1:4, function(i) quantile(x[i], p[i]), 1))
    at <- quantile(x, 0.4)
    expect_equal(cdf(x, list(at))[[1]], vapply(1:4, function(i) cdf(x[i], at[i]), 1))
    expect_equal(density(x, list(at))[[1]], vapply(1:4, function(i) density(x[i], at[i]), 1))
    expect_equal(support(x), vec_c(!!!lapply(1:4, function(i) support(x[i]))))
    expect_equal(mean(x), each(mean))
  }
  expect_equal(cdf(log(base + k), 1.2), pgamma(exp(1.2) - k, 2, 1:4))

  # Different directions, including some that aren't monotonic
  x <- dist_normal(1, 1)^c(1, 2, 3, 4)
  expect_equal(cdf(x, 4), c(pnorm(3), pchisq(4, 1, 1), pnorm(4^(1 / 3) - 1), pnorm(sqrt(2) - 1) - pnorm(-sqrt(2) - 1)))
  expect_equal(quantile(x, 0.1)[2], qchisq(0.1, 1, 1))
  expect_equal(field(support(x), "lim"), list(c(-Inf, Inf), c(0, Inf), c(-Inf, Inf), c(0, Inf)))
  x <- (dist_normal(0, 1) - c(0, 1))^2
  expect_equal(density(x, 2), dchisq(2, 1, c(0, 1)))

  # Draws are paired with the constants
  g <- generate(log(dist_uniform(0, 1) + c(1, 100)), list(c(3, 2)))
  expect_true(all(g[[1]] <= log(2)) && all(g[[2]] >= log(100)))
})

test_that("fn_parts() finds functions that can be evaluated together", {
  k <- 3
  x <- c(0.1, 0.5, 2.5)
  scale <- function(v, by = 2) v * by
  for (f in list(
    exp, function(x) x, function(x) 2 * (x - k) / 4, function(x) {-x + k}, function(x) x * x,
    function(v) scale(v - 1), function(v) scale(by = k, v), function(x) log(x, base = k),
    function(x) round(x / 3, 1), function(x) (x > 1) * x, function(x) x + pi
  )) {
    p <- fn_parts(f)
    expect_equal(fn_combine(list(p))(x), f(x))
  }
  for (f in list(
    function(x) if (x > 1) x else 0, function(x) x + c(1, 2), function(x, y) x + 1, function(x) 1,
    function(x) cumsum(x), function(x) x / sum(x), function(x) x + unknown, function(x) x + rnorm(1),
    function(x) rev(x), cumsum, function(x) x[1]
  )) expect_null(fn_parts(f))
  `+` <- function(e1, e2) if (e1 > 0) e1 else e2
  expect_null(fn_parts(function(x) x + 1))
})
