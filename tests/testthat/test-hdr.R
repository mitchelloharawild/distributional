hdr_ends <- function(x) {
  int <- hilo(x)[[1]]
  list(lower = int$lower, upper = int$upper)
}

# The smallest set of the points `k` (with masses `p`) with probability at
# least `size`%
hdr_set <- function(k, p, size) {
  o <- order(p, decreasing = TRUE)
  sort(k[o[seq_len(which(cumsum(p[o]) >= size / 100)[1])]])
}

test_that("hdr() of discrete distributions is the smallest set of points", {
  # {0, ..., 6} has probability 0.9665
  expect_equal(hdr_set(0:100, dpois(0:100, 3), 95), 0:6)
  expect_equal(hdr_ends(hdr(dist_poisson(3))), list(lower = 0, upper = 6))
  expect_equal(hdr_ends(hdr(dist_poisson(3), 80)), list(lower = 1, upper = 5))
  expect_equal(range(hdr_set(0:100, dpois(0:100, 3), 80)), c(1, 5))

  # The result doesn't depend on `n`
  expect_equal(hdr(dist_poisson(3), n = 10), hdr(dist_poisson(3)))
  expect_equal(hdr(dist_poisson(3), n = 1e4), hdr(dist_poisson(3)))

  # Binomial distributions (also when symmetric)
  expect_equal(range(hdr_set(0:10, dbinom(0:10, 10, 0.3), 95)), c(1, 6))
  expect_equal(hdr_ends(hdr(dist_binomial(10, 0.3))), list(lower = 1, upper = 6))
  expect_equal(range(hdr_set(0:10, dbinom(0:10, 10, 0.5), 95)), c(2, 8))
  expect_equal(hdr_ends(hdr(dist_binomial(10, 0.5))), list(lower = 2, upper = 8))
  # Points tied with the last one needed are kept: 3 and 7 are equally likely
  expect_equal(hdr_ends(hdr(dist_binomial(10, 0.5), 80)), list(lower = 3, upper = 7))

  # Negative binomial, truncated and inflated distributions
  expect_equal(
    hdr_ends(hdr(dist_negative_binomial(3, 0.4))),
    as.list(stats::setNames(range(hdr_set(0:200, dnbinom(0:200, 3, 0.4), 95)), c("lower", "upper")))
  )
  p <- dpois(2:8, 3) / sum(dpois(2:8, 3))
  expect_equal(range(hdr_set(2:8, p, 95)), c(2, 6))
  expect_equal(hdr_ends(hdr(dist_truncated(dist_poisson(3), 2, 8))), list(lower = 2, upper = 6))
  p <- 0.8 * dpois(0:100, 3) + 0.2 * (0:100 == 0)
  expect_equal(range(hdr_set(0:100, p, 95)), c(0, 6))
  expect_equal(hdr_ends(hdr(dist_inflated(dist_poisson(3), 0.2))), list(lower = 0, upper = 6))

  # Logical support
  expect_equal(hdr_ends(hdr(dist_bernoulli(0.3))), list(lower = 0, upper = 1))
  expect_equal(hdr_ends(hdr(dist_bernoulli(0.3), 50)), list(lower = 0, upper = 0))

  # Vectors of discrete and continuous distributions
  x <- hdr(c(dist_poisson(3), dist_poisson(10), dist_normal()))
  expect_equal(hdr_ends(x[1])$upper, 6)
  expect_equal(unlist(hdr_ends(x[2]), use.names = FALSE), range(hdr_set(0:100, dpois(0:100, 10), 95)))
  expect_equal(hdr_ends(x[3])$upper, qnorm(0.975))
})

test_that("hdr() of multimodal discrete distributions has gaps", {
  # A mixture of Poisson(2) and Poisson(15)
  k <- 0:200
  p <- 0.5 * dpois(k, 2) + 0.5 * dpois(k, 15)
  set <- hdr_set(k, p, 80)
  expect_equal(set, c(0:4, 11:18))
  x <- hdr(dist_mixture(dist_poisson(2), dist_poisson(15), weights = c(0.5, 0.5)), 80)
  expect_equal(hdr_ends(x), list(lower = c(0, 11), upper = c(4, 18)))
  x <- hdr(dist_mixture(dist_poisson(2), dist_poisson(15), weights = c(0.5, 0.5)), 80, n = 1e4)
  expect_equal(hdr_ends(x), list(lower = c(0, 11), upper = c(4, 18)))
})

test_that("hdr() of transformed discrete distributions enumerates their points", {
  # (Y - 3)^2 for Y ~ Poisson(3) has points 0, 1, 4, 9, ... with masses
  # P(Y = 3), P(Y = 2) + P(Y = 4), P(Y = 1) + P(Y = 5), ...
  y <- 0:100
  g <- (y - 3)^2
  p <- tapply(dpois(y, 3), g, sum)
  k <- as.numeric(names(p))
  expect_equal(hdr_set(k, p, 95), c(0, 1, 4, 9))
  expect_equal(hdr_ends(hdr((dist_poisson(3) - 3)^2)), list(lower = 0, upper = 9))
  # Without 0: {1, 4}
  expect_equal(hdr_set(k, p, 60), c(1, 4))
  expect_equal(hdr_ends(hdr((dist_poisson(3) - 3)^2, 60)), list(lower = 1, upper = 4))

  # |Y - 5| for Y ~ Binomial(10, 0.5) is most likely 1 (not 0), so its 40% HDR
  # is {1}, and its 70% HDR is {0, 1, 2}
  y <- 0:10
  p <- tapply(dbinom(y, 10, 0.5), abs(y - 5), sum)
  expect_equal(hdr_set(0:5, p, 40), 1)
  expect_equal(hdr_ends(hdr(abs(dist_binomial(10, 0.5) - 5), 40)), list(lower = 1, upper = 1))
  expect_equal(hdr_set(0:5, p, 70), 0:2)
  expect_equal(hdr_ends(hdr(abs(dist_binomial(10, 0.5) - 5), 70)), list(lower = 0, upper = 2))
})

test_that("hdr() of multivariate distributions is their joint region", {
  sigma <- matrix(c(4, 1, 1, 1), 2)
  mvn <- dist_multivariate_normal(c(x = 1, y = 2), sigma)
  mvt <- dist_multivariate_t(3, c(1, 2), sigma)
  expect_covers <- function(d, size) {
    h <- hdr(d, size)
    expect_s3_class(h, "hdr")
    expect_length(h, 1L)
    y <- density(d, generate(d, 5000)[[1]], log = TRUE)[[1]]
    expect_equal(mean(y >= h$log_threshold - 1e-10), size / 100, tolerance = 0.03)
  }
  set.seed(1)
  for (d in list(mvn, mvt, dist_dirichlet(c(1, 2, 3)))) {
    expect_covers(d, 80)
  }

  # The exact thresholds are the log density at the radius of the region
  root <- t(chol(sigma))
  at <- function(r) t(c(1, 2) + root %*% c(r, 0))
  expect_equal(hdr(mvn, 80)$log_threshold, density(mvn, at(sqrt(qchisq(0.8, 2))), log = TRUE))
  expect_equal(hdr(mvt, 80)$log_threshold, density(mvt, at(sqrt(2 * qf(0.8, 2, 3))), log = TRUE))
  expect_equal(
    hdr(dist_multivariate_t(Inf, c(1, 2), sigma), 80)$log_threshold,
    hdr(mvn, 80)$log_threshold
  )

  # The threshold doesn't underflow with many variates
  h <- hdr(dist_multivariate_normal(numeric(1000), diag(1000)))
  expect_true(is.finite(h$log_threshold))
  expect_equal(exp(h$log_threshold), 0)

  # Variate names, several distributions, and several sizes
  d <- dist_multivariate_normal(rbind(c(x = 1, y = 2), c(3, 4)), sigma)
  h <- hdr(d, c(50, 80))
  expect_length(h, 2L)
  expect_equal(h[[2]]$level, c(50, 80))
  expect_equal(variates(h[[2]]$dist), c("x", "y"))
  expect_equal(h[[2]]$dist, d[c(2, 2)])
  expect_equal(h[[1]]$log_threshold, h[[2]]$log_threshold)

  # The regions of several sizes share their draws, so are always nested
  d <- dist_dirichlet(c(1, 2, 3))
  h <- hdr(d, c(80, 80, 81), times = 100)[[1]]$log_threshold
  expect_equal(h[1], h[2])
  expect_lte(h[3], h[1])

  # Points of equal mass are included
  d <- dist_multinomial(1, c(0.5, 0.5))
  expect_equal(hdr(d, 50)$log_threshold, log(0.5))
  expect_equal(hdr(dist_degenerate(list(c(1, 2))))$log_threshold, 0)

  # No density
  expect_warning(
    h <- hdr(dist_multivariate_normal(c(0, 0), matrix(1, 2, 2))),
    "not positive definite"
  )
  expect_true(is.na(h))
  expect_error(hdr(dist_sample(list(matrix(1:6, 3)))), "not yet implemented")
})

test_that("record_marginals() gives the distribution of each variate", {
  sigma <- matrix(c(4, 1, 1, 1), 2)
  expect_margins <- function(d, ...) {
    m <- record_marginals(dist_elem(d, 1L), seq_len(...length()))
    expect_equal(hilo(m, 80), hilo(c(...), 80))
  }
  expect_margins(dist_multivariate_normal(c(1, 2), sigma), dist_normal(1, 2), dist_normal(2, 1))
  expect_margins(
    dist_multivariate_t(3, c(1, 2), sigma), dist_student_t(3, 1, 2), dist_student_t(3, 2, 1)
  )
  expect_margins(
    dist_multinomial(4, c(0.3, 0.5, 0.2)),
    dist_binomial(4, 0.3), dist_binomial(4, 0.5), dist_binomial(4, 0.2)
  )
  expect_margins(dist_dirichlet(c(1, 2, 3)), dist_beta(1, 5), dist_beta(2, 4), dist_beta(3, 3))
  expect_margins(dist_degenerate(list(c(1, 2))), dist_degenerate(1), dist_degenerate(2))
  draws <- cbind(1:5, c(2, 3, 5, 7, 11))
  expect_margins(
    dist_sample(list(draws)), dist_sample(list(draws[, 1])), dist_sample(list(draws[, 2]))
  )
})

test_that("hdr() of unfurled variates is the region of each variate", {
  sigma <- matrix(c(4, 1, 1, 1), 2)
  d <- dist_multivariate_normal(c(1, 2), sigma)
  v <- subvec::unfurl_longer(d)
  expect_length(hdr(d), 1L)
  expect_equal(hdr(v, 80), hdr(c(dist_normal(1, 2), dist_normal(2, 1)), 80))
  expect_equal(hdr(subvec::furl(v), 80), hdr(d, 80))
})

test_that("hilo() and hdr() of distributions with different numbers of variates", {
  mvn <- dist_multivariate_normal(c(1, 2), diag(2))
  d <- c(dist_normal(), mvn, dist_multivariate_normal(1:3, diag(3)))
  expect_equal(hilo(d), list(hilo(dist_normal()), hilo(mvn), hilo(d[3])))
  expect_equal(hilo(d, c(50, 80))[[1]], hilo(dist_normal(), c(50, 80))[[1]])

  # Regions are always a vector
  h <- hdr(d)
  expect_s3_class(h, "hdr")
  expect_equal(h$log_threshold, c(hdr(d[1])$log_threshold, hdr(d[2])$log_threshold, hdr(d[3])$log_threshold))
  expect_equal(format(h), c("[-1.959964, 1.959964]95", "{MVN[2]}95", "{MVN[3]}95"))
  expect_equal(hdr(d, c(50, 80))[[2]]$log_threshold, hdr(mvn, c(50, 80))[[1]]$log_threshold)
})

test_that("quantile() uses the `kind` of multivariate distributions", {
  # The largest of two counts summing to 4 is 2, 3 or 4, with mass 6, 8, and 2 of 16
  d <- dist_multinomial(4, c(0.5, 0.5))
  q <- quantile(d, c(0, 0.375, 0.376, 0.875, 0.9, 1), kind = "equicoordinate")[[1]]
  expect_equal(q, matrix(c(0, 2, 3, 3, 4, 4), 6, 2))
  d <- dist_multinomial(7, c(0.2, 0.3, 0.5))
  q <- 3:7
  expect_equal(
    quantile(d, vapply(q, function(q) cdf(d, cbind(q, q, q)), 1), kind = "equicoordinate")[[1]][, 1],
    q
  )
  expect_equal(
    quantile(d, 0.2, kind = "equicoordinate", tail = "upper"),
    quantile(d, 0.8, kind = "equicoordinate")
  )

  draws <- cbind(c(1, 5, 2, 8, 3), c(2, 3, 5, 7, 11))
  d <- dist_sample(list(draws))
  expect_equal(quantile(d, 0.5, kind = "equicoordinate"), matrix(5, 1, 2))
  expect_equal(quantile(d, 0.5), matrix(c(3, 5), 1))

  expect_error(quantile(dist_dirichlet(1:3), 0.5, kind = "equicoordinate"), "not supported")
  expect_error(quantile(d, 0.5, kind = "other"), "should be one of")
})

test_that("hdr() of a multivariate family with one variate is supported", {
  d <- dist_multivariate_normal(mu = list(1), sigma = list(matrix(4)))
  expect_equal(hdr(d)$log_threshold, hdr(dist_normal(1, 2))$log_threshold)
  expect_equal(hdr_ends(hdr(d)), hdr_ends(hdr(dist_normal(1, 2))))
})

test_that("hdr() of point masses is the point", {
  # Their skewness is undefined, so symmetry can't be found from it
  expect_equal(hdr_ends(hdr(dist_degenerate(2))), list(lower = 2, upper = 2))
  expect_equal(hdr_ends(hdr(dist_degenerate(2), size = 80)), list(lower = 2, upper = 2))
  expect_equal(hilo(hdr(dist_degenerate(c(2, 5))))[[2]], new_hilo(5, 5, 95))
  expect_equal(hdr_ends(hdr(dist_sample(list(c(3, 3, 3))))), list(lower = 3, upper = 3))

  # Regions are numeric
  expect_error(hdr(dist_degenerate("a")), "<character>")
  expect_error(hdr(dist_degenerate(as.Date("2020-01-01"))), "<Date>")
  expect_warning(h <- hdr(floor(dist_normal())), "only point masses")
  expect_true(is.na(h))
})

test_that("hdr() of missing distributions is missing", {
  expect_na <- function(h, size = 95) {
    expect_true(all(is.na(h)))
    expect_equal(h$level, size)
    expect_equal(hilo(h)[[1]], new_hilo(NA_real_, NA_real_, size[1]))
  }
  expect_na(hdr(dist_missing(1)))
  expect_na(hdr(dist_missing(2)), c(95, 95))
  expect_na(hdr(dist_missing(1), size = c(50, 80))[[1]], c(50, 80))
  # Including missing values and parameters
  expect_na(hdr(dist_degenerate(NA)))
  expect_na(hdr(dist_gamma(NA, 1)))
  expect_na(suppressWarnings(hdr(dist_multivariate_normal(list(c(NA, 1)), list(diag(2))))))

  h <- hdr(c(dist_normal(0, 1), dist_degenerate(2), dist_missing(1)))
  expect_equal(is.na(h), c(FALSE, FALSE, TRUE))
  expect_equal(format(h), format(c(hdr(dist_normal(0, 1)), hdr(dist_degenerate(2)), hdr(dist_missing(1)))))
})

test_that("hdr() of distributions with undefined skewness", {
  # The density is decreasing, so the region starts from the lower limit of 0
  h <- hdr(dist_f(2, 4), n = 4096)
  expect_equal(hdr_ends(h), list(lower = 0, upper = qf(0.95, 2, 4)), tolerance = 1e-3)
})

test_that("hdr() with several sizes", {
  # Symmetric, continuous, discrete, and a mix of families
  for (d in list(dist_normal(1:2), dist_gamma(c(2, 5), 1), dist_poisson(c(2, 5)), c(dist_normal(), dist_poisson(3)))) {
    expect_equal(
      hdr(d, c(50, 80)),
      lapply(1:2, function(i) c(hdr(d[i], 50), hdr(d[i], 80)))
    )
  }
})

test_that("hdr() of symmetric distributions which are least dense in the centre", {
  bounds <- function(x, size) {
    h <- hdr_ends(hdr(x, size))
    cbind(h$lower, h$upper)
  }

  # U-shaped, so the densest half is the outer quarter of each side
  q <- stats::qbeta(c(0.25, 0.75), 0.5, 0.5)
  expect_equal(bounds(dist_beta(0.5, 0.5), 50), rbind(c(0, q[1]), c(q[2], 1)), tolerance = 1e-3)

  # Distributions which are densest in the centre have exact limits
  expect_equal(bounds(dist_beta(2, 2), 50), t(stats::qbeta(c(0.25, 0.75), 2, 2)))
})

test_that("hilo() of regions with equally dense points has their size", {
  expect_ends <- function(x, size, lower, upper) {
    int <- hilo(hdr(x, size))[[1]]
    expect_equal(int$lower, lower, tolerance = 1e-6)
    expect_equal(int$upper, upper, tolerance = 1e-6)
    expect_equal(sum(int$level), size, tolerance = 1e-6)
  }
  unif <- dist_uniform(0, 1)
  # The central points are used if all are equally dense
  expect_ends(unif, 95, 0.025, 0.975)
  expect_ends(unif, 50, 0.25, 0.75)
  expect_ends(unif, 100, 0, 1)
  expect_equal(format(hdr(unif)), "[0.025, 0.975]95")
  # The region has all of them
  expect_equal(hdr(unif)$log_threshold, 0)

  # Linear transformations are flat, others are not
  expect_ends(2 * unif + 1, 95, 1.05, 2.95)
  expect_ends(dist_transformed(unif, identity, identity), 95, 0.025, 0.975)
  expect_ends(exp(unif), 95, 1, exp(0.95))

  # Points beside denser points are used first
  step <- dist_mixture(unif, dist_uniform(0, 4), weights = c(0.5, 0.5))
  expect_ends(step, 50, 0.1, 0.9)
  expect_ends(step, 80, 0, 2.4)
  expect_ends(4 - step, 80, 1.6, 4)
  valley <- dist_mixture(unif, dist_uniform(2, 3), dist_uniform(0, 3), weights = c(0.3, 0.3, 0.4))
  expect_ends(valley, 95, c(0, 1.6875), c(1.3125, 3))

  # A threshold which isn't tied is not adjusted
  expect_equal(hdr_ends(new_hdr(dist_normal(), dnorm(1, log = TRUE), 50)), list(lower = -1, upper = 1))
})

test_that("hilo() of univariate regions has their size", {
  mix <- dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.3, 0.7))
  for (d in list(mix, dist_gamma(2, 1), dist_gumbel(0, 1), dist_beta(2, 5), dist_weibull(1.5, 2))) {
    for (size in c(50, 95, 99.9)) {
      h <- hdr_ends(hdr(d, size))
      p <- sum(unlist(cdf(d, h$upper)) - unlist(cdf(d, h$lower)))
      expect_equal(p, size / 100, tolerance = 5e-4)
      # The density is the same at each limit
      y <- unlist(density(d, c(h$lower, h$upper), log = TRUE))
      expect_equal(diff(range(y)), 0, tolerance = 1e-6)
    }
  }

  # Each of several intervals has its own probability
  h <- hilo(hdr(mix))
  expect_type(h, "list")
  expect_s3_class(h[[1]], "hilo")
  expect_length(h[[1]], 2L)
  expect_equal(sum(h[[1]]$level), 95, tolerance = 1e-3)
  expect_equal(h[[1]]$level, 100 * (cdf(mix, h[[1]]$upper)[[1]] - cdf(mix, h[[1]]$lower)[[1]]))
  expect_equal(hilo(hdr(dist_gamma(2, 1)))[[1]]$level, 95)
  h <- hilo(hdr(dist_mixture(dist_poisson(2), dist_poisson(15), weights = c(0.5, 0.5)), 80))[[1]]
  p <- 0.5 * dpois(0:18, 2) + 0.5 * dpois(0:18, 15)
  expect_equal(h$level, 100 * c(sum(p[1:5]), sum(p[12:19])))

  # Gaps in the support, and regions of the whole support
  gap <- dist_mixture(dist_uniform(0, 1), dist_uniform(2, 3), weights = c(0.5, 0.5))
  expect_equal(hdr_ends(hdr(gap)), list(lower = c(0.025, 2.025), upper = c(0.975, 2.975)))
  expect_equal(hdr_ends(hdr(dist_normal(), 100)), list(lower = -Inf, upper = Inf))
  expect_equal(hdr_ends(hdr(dist_poisson(3), 100)), list(lower = 0, upper = Inf))

  expect_equal(hilo(new_hdr()), hilo(hdr(dist_normal()[0])))
  mvn <- dist_multivariate_normal(c(1, 2), diag(2))
  expect_error(hilo(hdr(mvn)), "can't be given as intervals")
})

test_that("new_hdr()", {
  h <- new_hdr(dist_normal(), dnorm(1, log = TRUE), 68)
  expect_equal(hdr_ends(h), list(lower = -1, upper = 1))
  expect_equal(format(h), "[-1, 1]68")
  expect_equal(h$dist, dist_normal())
  expect_length(c(h, h), 2L)
  expect_error(new_hdr(1, 1, 50), "must be a distribution")
  expect_error(new_hdr(dist_normal(), 0, 101), "between")
  expect_error(h + 1, "not supported")
  expect_error(exp(h), "Cannot compute")
})

test_that("hdr() of unimodal distributions is the shortest interval", {
  for (d in list(
    dist_gamma(2, 1), dist_lognormal(0, 1), dist_gumbel(0, 1), dist_beta(2, 5),
    dist_weibull(20, 1), dist_inverse_gaussian(2, 3), dist_truncated(dist_gamma(3, 1), 1, 9)
  )) {
    for (size in c(5, 50, 99)) {
      h <- hdr_ends(hdr(d, size))
      expect_equal(cdf(d, h$upper)[[1]] - cdf(d, h$lower)[[1]], size / 100, tolerance = 1e-8)
      y <- density(d, c(h$lower, h$upper), log = TRUE)[[1]]
      if (h$lower > quantile(d, 0)) expect_equal(y[1], y[2], tolerance = 1e-8)
    }
  }
  # Monotonic densities
  expect_equal(hdr_ends(hdr(dist_exponential(2))), list(lower = 0, upper = qexp(0.95, 2)))
  expect_equal(hdr_ends(hdr(dist_gamma(0.5, 1))), list(lower = 0, upper = qgamma(0.95, 0.5)))
  expect_equal(hdr_ends(hdr(dist_beta(5, 1))), list(lower = qbeta(0.05, 5, 1), upper = 1))

  # The same as a general search
  d <- dist_gamma(2, 1)
  expect_equal(
    hdr_ends(hdr(d)), hdr_ends(hdr(dist_mixture(d, d, weights = c(0.5, 0.5)), n = 4096)),
    tolerance = 1e-4
  )
  # A limit too far in the tail to be found directly
  expect_gt(hdr_ends(hdr(dist_lognormal(0, 3)))$lower, 0)

  # Identity transformations use the base distribution
  id <- dist_transformed(d, identity, identity)
  expect_equal(hdr_ends(hdr(id)), hdr_ends(hdr(d)))
  expect_equal(hdr(id)$dist, id)
})

test_that("derivative() is the same as numDeriv", {
  x <- c(-30, -2, 0, 1e-6, 0.5, 3, 200)
  for (f in list(identity, exp, function(x) x^3, function(x) 1 / (x + 0.1))) {
    expect_identical(derivative(f, x), vapply(x, numDeriv::jacobian, numeric(1L), func = f))
  }
})
