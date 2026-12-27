hdr_ends <- function(x) {
  list(
    lower = vctrs::field(x, "lower")[[1]],
    upper = vctrs::field(x, "upper")[[1]]
  )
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
  expect_equal(vctrs::field(x, "upper")[[1]], 6)
  expect_equal(
    c(vctrs::field(x, "lower")[[2]], vctrs::field(x, "upper")[[2]]),
    range(hdr_set(0:100, dpois(0:100, 10), 95))
  )
  expect_equal(vctrs::field(x, "upper")[[3]], qnorm(0.975))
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

test_that("hdr() of multivariate distributions has a region for each variate (#179)", {
  sigma <- matrix(c(4, 1, 1, 1), 2)
  expect_margins <- function(d, ...) {
    margins <- list(...)
    h <- hdr(d, 80)
    expect_s3_class(h, "data.frame")
    expect_equal(dim(h), c(1L, length(margins)))
    for (j in seq_along(margins)) {
      expect_equal(h[[j]], hdr(margins[[j]], 80))
      expect_equal(hdr(d, 80, kind = "marginal")[[j]], h[[j]])
    }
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

  # Variate names, several distributions, and several sizes
  d <- dist_multivariate_normal(rbind(c(x = 1, y = 2), c(3, 4)), sigma)
  h <- hdr(d)
  expect_named(h, c("x", "y"))
  expect_equal(h$y, hdr(dist_normal(c(2, 4), 1)))
  expect_equal(hdr(d, c(50, 80))[[2]]$x, hdr(dist_normal(3, 2), c(50, 80))[[1]])

  # Families without marginal distributions
  mvn <- dist_multivariate_normal(c(1, 2), sigma)
  for (d in list(
    dist_mixture(mvn, mvn, weights = c(0.5, 0.5)),
    dist_truncated(mvn, lower = 0),
    dist_transformed(mvn, exp, log)
  )) {
    expect_error(hdr(d), "not\\s+yet\\s+supported")
    expect_error(hdr(d, kind = "equicoordinate"), "not\\s+supported")
  }
})

test_that("hilo() and hdr() of distributions with different numbers of variates", {
  mvn <- dist_multivariate_normal(c(1, 2), diag(2))
  d <- c(dist_normal(), mvn, dist_multivariate_normal(1:3, diag(3)))
  for (f in list(hilo, hdr)) {
    expect_equal(f(d), list(f(dist_normal()), f(mvn), f(d[3])))
    expect_equal(f(d, c(50, 80))[[1]], f(dist_normal(), c(50, 80))[[1]])
  }
})

test_that("equicoordinate hdr() is the region of the largest variate", {
  skip_if_not_installed("mvtnorm")
  equi <- function(d, size = 80) {
    h <- hdr(d, size, kind = "equicoordinate")
    for (j in seq_along(h)) expect_equal(h[[j]], h[[1]])
    hdr_ends(h[[1]])
  }
  # The largest of independent variates has density 2 * dnorm(x) * pnorm(x)
  p <- function(q) pnorm(q)^2
  f <- function(x) 2 * dnorm(x) * pnorm(x)
  h <- equi(dist_multivariate_normal(c(0, 0), diag(2)))
  expect_equal(p(h$upper) - p(h$lower), 0.8, tolerance = 1e-3)
  expect_equal(f(h$upper), f(h$lower), tolerance = 1e-3)
  h <- equi(dist_multivariate_normal(c(0, 0, 0), diag(3)), 95)
  expect_equal(pnorm(h$upper)^3 - pnorm(h$lower)^3, 0.95, tolerance = 1e-3)

  # Correlated variates, from the c.d.f.
  sigma <- matrix(c(4, 1, 1, 1), 2)
  d <- dist_multivariate_normal(c(1, 2), sigma)
  h <- equi(d)
  expect_equal(cdf(d, cbind(h$upper, h$upper)) - cdf(d, cbind(h$lower, h$lower)), 0.8, tolerance = 1e-3)
  hl <- hilo(d, 80, kind = "equicoordinate")[[1]]
  expect_lt(h$upper - h$lower, hl$upper - hl$lower)
  d <- dist_multivariate_t(3, c(0, 0), sigma)
  h <- equi(d)
  expect_equal(cdf(d, cbind(h$upper, h$upper)) - cdf(d, cbind(h$lower, h$lower)), 0.8, tolerance = 1e-3)

  # A variate which is always the largest, and perfectly correlated variates
  expect_equal(equi(dist_multivariate_normal(c(0, 100), diag(2))), hdr_ends(hdr(dist_normal(100), 80)), tolerance = 1e-4)
  expect_equal(
    equi(dist_multivariate_normal(c(0, 0), matrix(1, 2, 2))), hdr_ends(hdr(dist_normal(), 80)),
    tolerance = 1e-3
  )

  # Several modes: a narrow variate at 0, exceeded by a wide one
  h <- equi(dist_multivariate_normal(c(0, 5), diag(c(0.01, 9))))
  expect_length(h$lower, 2L)
  p <- function(q) pnorm(q, 0, 0.1) * pnorm(q, 5, 3)
  expect_equal(sum(p(h$upper) - p(h$lower)), 0.8, tolerance = 2e-3)

  # Other families
  draws <- cbind(c(1, 5, 2, 8, 3), c(2, 3, 5, 7, 11))
  expect_equal(equi(dist_sample(list(draws))), hdr_ends(hdr(dist_sample(list(pmax(draws[, 1], draws[, 2]))), 80)))
  expect_equal(equi(dist_degenerate(list(c(1, 2)))), list(lower = 2, upper = 2))
  # The largest of two counts summing to 4 is 2, 3 or 4, with mass 6, 8, and 2 of 16
  expect_equal(equi(dist_multinomial(4, c(0.5, 0.5))), list(lower = 2, upper = 3))

  # Missing parameters, and the random numbers aren't changed
  expect_equal(equi(dist_multivariate_normal(c(0, NA), diag(2))), list(lower = NA_real_, upper = NA_real_))
  set.seed(1)
  seed <- .Random.seed
  equi(dist_multivariate_normal(c(0, 0, 0), diag(3)))
  expect_identical(.Random.seed, seed)
})

test_that("quantile() uses the `kind` of multivariate distributions", {
  # The largest of two counts summing to 4 is 2, 3 or 4, with mass 6, 8, and 2 of 16
  d <- dist_multinomial(4, c(0.5, 0.5))
  q <- quantile(d, c(0, 0.375, 0.376, 0.875, 0.9, 1), kind = "equicoordinate")[[1]]
  expect_equal(q, matrix(c(0, 2, 3, 3, 4, 4), 6, 2))
  d <- dist_multinomial(7, c(0.2, 0.3, 0.5))
  q <- 3:7
  expect_equal(
    quantile(d, pmin(vapply(q, function(q) cdf(d, cbind(q, q, q)), 1), 1), kind = "equicoordinate")[[1]][, 1],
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
  expect_equal(
    unlist(vctrs::vec_data(hdr(d))),
    unlist(vctrs::vec_data(hdr(dist_normal(1, 2)))),
    tolerance = 0.01
  )
})

test_that("hdr() of point masses is the point", {
  # Their skewness is undefined, so `has_symmetry()` is missing
  expect_equal(hdr(dist_degenerate(2)), new_hdr(list(2), list(2), 95))
  expect_equal(hdr(dist_degenerate(2), size = 80), new_hdr(list(2), list(2), 80))
  expect_equal(hdr(dist_degenerate(c(2, 5))), new_hdr(list(2, 5), list(2, 5), 95))
  expect_equal(hdr(dist_sample(list(c(3, 3, 3)))), new_hdr(list(3), list(3), 95))

  # Regions are numeric
  expect_error(hdr(dist_degenerate("a")), "<character>")
  expect_error(hdr(dist_degenerate(as.Date("2020-01-01"))), "<Date>")
})

test_that("hdr() of missing distributions is missing", {
  na <- list(NA_real_)
  expect_equal(hdr(dist_missing(1)), new_hdr(na, na, 95))
  expect_equal(hdr(dist_missing(2)), new_hdr(c(na, na), c(na, na), 95))
  expect_equal(
    hdr(dist_missing(1), size = c(50, 80)),
    list(new_hdr(c(na, na), c(na, na), c(50, 80)))
  )
  # Including missing values and parameters
  expect_equal(hdr(dist_degenerate(NA)), new_hdr(na, na, 95))
  expect_equal(hdr(dist_gamma(NA, 1)), new_hdr(na, na, 95))

  expect_equal(
    hdr(c(dist_normal(0, 1), dist_degenerate(2), dist_missing(1))),
    c(hdr(dist_normal(0, 1)), hdr(dist_degenerate(2)), hdr(dist_missing(1)))
  )
})

test_that("hdr() of distributions with undefined skewness", {
  # The density is decreasing, so the region starts from the lower limit of 0
  h <- hdr(dist_f(2, 4), n = 4096)
  expect_equal(field(h, "lower")[[1]], 0, tolerance = 1e-3)
  expect_equal(field(h, "upper")[[1]], qf(0.95, 2, 4), tolerance = 1e-2)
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
    h <- hdr(x, size)
    cbind(vctrs::field(h, "lower")[[1]], vctrs::field(h, "upper")[[1]])
  }

  # U-shaped, so the densest half is the outer quarter of each side
  q <- stats::qbeta(c(0.25, 0.75), 0.5, 0.5)
  expect_equal(bounds(dist_beta(0.5, 0.5), 50), rbind(c(0, q[1]), c(q[2], 1)), tolerance = 1e-3)

  # Distributions which are densest (or as dense) in the centre are unchanged
  expect_equal(bounds(dist_beta(2, 2), 50), t(stats::qbeta(c(0.25, 0.75), 2, 2)))
  expect_equal(bounds(dist_uniform(0, 1), 50), cbind(0.25, 0.75))
})
