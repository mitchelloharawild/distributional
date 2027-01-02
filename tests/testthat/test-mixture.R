test_that("Mixture of Normals", {
  dist <- dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.5, 0.5))

  # format
  expect_equal(format(dist), "mixture(0.5*N(0, 1), 0.5*N(10, 16))")

  # quantiles
  expect_equal(quantile(dist, 0.5), 2, tolerance = 1e-5)
  expect_equal(quantile(dist, 0.1), -0.854, tolerance = 1e-3)

  # pdf
  expect_equal(density(dist, 0), 0.5 * dnorm(0) + 0.5 * dnorm(0, 10, 4))
  expect_equal(density(dist, 3), 0.5 * dnorm(3) + 0.5 * dnorm(3, 10, 4))

  # cdf
  expect_equal(cdf(dist, 0), 0.5 * pnorm(0) + 0.5 * pnorm(0, 10, 4))
  expect_equal(cdf(dist, 3), 0.5 * pnorm(3) + 0.5 * pnorm(3, 10, 4))

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.5)), 0.5, tolerance = 1e-6)

  expect_equal(mean(dist), 5)
  expect_equal(variance(dist), 33.5)
})

test_that("Mixture of different distributions", {
  dist <- dist_mixture(dist_normal(0, 1), dist_student_t(10), weights = c(0.3, 0.7))

  # format
  expect_equal(format(dist), "mixture(0.3*N(0, 1), 0.7*t(10, 0, 1))")

  # quantiles
  expect_equal(quantile(dist, 0.5), 0, tolerance = 1e-5)
  expect_equal(quantile(dist, 0.1), -1.343, tolerance = 1e-3)

  # pdf
  expect_equal(density(dist, 0), 0.3 * dnorm(0) + 0.7 * dt(0, 10))
  expect_equal(density(dist, 3), 0.3 * dnorm(3) + 0.7 * dt(3, 10))

  # cdf
  expect_equal(cdf(dist, 0), 0.3 * pnorm(0) + 0.7 * pt(0, 10))
  expect_equal(cdf(dist, 3), 0.3 * pnorm(3) + 0.7 * pt(3, 10))

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.5)), 0.5, tolerance = 1e-6)

  expect_equal(mean(dist), 0)
  expect_equal(variance(dist), 1.175)
})

test_that("Mixture of point masses", {
  dist <- dist_mixture(dist_degenerate(1), dist_degenerate(2), dist_degenerate(3), weights = c(0.1, 0.2, 0.7))

  # format
  expect_equal(format(dist, width = 10), "mixture(n=3)")
  expect_equal(format(dist), "mixture(0.1*1, 0.2*2, 0.7*3)")

  # quantiles
  expect_equal(quantile(dist, c(0, 0.1, 0.3, 1))[[1]], c(1, 1:3), tolerance = .Machine$double.eps^0.25)

  # pmf
  expect_equal(density(dist, 1:3)[[1]], c(0.1, 0.2, 0.7))

  # cdf
  expect_equal(cdf(dist, 1:3)[[1]], c(0.1, 0.3, 1))

  # mean
  expect_equal(mean(dist), 2.6)
})

test_that("Mixture of multivariate distributions", {
  mu1 <- c(0, 0)
  mu2 <- c(1, 2)
  mu3 <- c(-10, -10)
  mu4 <- c(10, 10)
  sigma1 <- diag(2)
  sigma2 <- matrix(c(4, 2, 2, 3), 2, 2)
  w1 <- 0.3
  w2 <- 1 - w1
  w3 <- 0.5
  w4 <- 1 - w3
  # Two mixtures of bivariate normals
  dist <- c(
    dist1 = dist_mixture(
      dist_multivariate_normal(mu = list(mu1), sigma = list(sigma1)),
      dist_multivariate_normal(mu = list(mu2), sigma = list(sigma2)),
      weights = c(w1, w2)
    ),
    dist2 = dist_mixture(
      dist_multivariate_normal(mu = list(mu3), sigma = list(sigma1)),
      dist_multivariate_normal(mu = list(mu4), sigma = list(sigma1)),
      weights = c(w3, w4)
    )
  )
  # Mean
  expect_equal(mean(dist), rbind(w1 * mu1 + w2 * mu2, w3 * mu3 + w4 * mu4))
  # Quantile
  expect_error(quantile(dist, 0.5))
  # CDF
  at <- matrix(rnorm(4), 2, 2)
  cdf_dist <- cdf(dist, q = at)
  expect_equal(length(cdf_dist), 2L)
  expect_equal(lengths(cdf_dist), c(2L, 2L))
  # Density
  skip_if_not_installed("mvtnorm")
  expect_equal(
    density(dist, at),
    list(
      c(w1 * mvtnorm::dmvnorm(at, mean = mu1, sigma = sigma1) +
        w2 * mvtnorm::dmvnorm(at, mean = mu2, sigma = sigma2)),
      c(w3 * mvtnorm::dmvnorm(at, mean = mu3, sigma = sigma1) +
        w4 * mvtnorm::dmvnorm(at, mean = mu4, sigma = sigma1))
    )
  )
  expect_equal(density(dist, at, log = TRUE), lapply(density(dist, at), log))
  # Mixture equivalent to multivariate normal
  dist <- dist_multivariate_normal(mu = list(mu2), sigma = list(sigma2))
  mdist <- dist_mixture(dist, dist, weights = c(w1, w2))
  expect_equal(mean(dist), mean(mdist))
  expect_equal(covariance(dist), covariance(mdist))
  expect_equal(unname(density(dist, rbind(mu1))), density(mdist, rbind(mu1)))
  set.seed(1)
  expect_equal(cdf(dist, rbind(c(0, 0))), cdf(mdist, rbind(c(0, 0))),
    tolerance = 0.001
  )
})

test_that("Mixture with bad weights",{

  expect_error(
    dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.6, 0.5))
  )

  expect_error(
    dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.4, 0.5))
  )

  dist <- dist_mixture(dist_normal(0, 1),
               dist_normal(10, 4),
               dist_normal(5, 2),
               weights = c(0.2177682569661155698,
                           0.0491619687405063024,
                           0.7330697742933780514))
  expect_s3_class(dist, "distribution")

})

test_that("Quantile mixture of two normals (equal weights)", {
  # Q(p) = 0.5*qnorm(p) + 0.5*qnorm(p,10,4) = 2.5*qnorm(p) + 5 = N(5, 2.5^2)
  dist <- dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.5, 0.5), type = "quantile")

  # format
  expect_equal(format(dist), "mixture<q>(0.5*N(0, 1), 0.5*N(10, 16))")

  # quantile is the weighted average of component quantiles
  expect_equal(quantile(dist, 0.5), 0.5 * qnorm(0.5) + 0.5 * qnorm(0.5, 10, 4))
  expect_equal(quantile(dist, 0.1), 0.5 * qnorm(0.1) + 0.5 * qnorm(0.1, 10, 4), tolerance = 1e-6)
  expect_equal(quantile(dist, c(0.1, 0.5, 0.9))[[1]], c(
    0.5 * qnorm(0.1) + 0.5 * qnorm(0.1, 10, 4),
    0.5 * qnorm(0.5) + 0.5 * qnorm(0.5, 10, 4),
    0.5 * qnorm(0.9) + 0.5 * qnorm(0.9, 10, 4)
  ), tolerance = 1e-6)

  # cdf inverts quantile
  expect_equal(cdf(dist, quantile(dist, 0.3)), 0.3, tolerance = 1e-5)
  expect_equal(cdf(dist, quantile(dist, 0.7)), 0.7, tolerance = 1e-5)

  # mean equals weighted sum of component means
  expect_equal(mean(dist), 0.5 * 0 + 0.5 * 10)

  # variance: for normals, Var = (sum(w_i * sigma_i))^2 = (0.5*1 + 0.5*4)^2 = 6.25
  expect_equal(variance(dist), 6.25, tolerance = 0.01)

  # density matches N(5, 2.5)
  expect_equal(density(dist, 5), dnorm(5, 5, 2.5), tolerance = 0.001)
})

test_that("Quantile mixture of different distributions", {
  dist <- dist_mixture(dist_normal(0, 1), dist_student_t(10), weights = c(0.3, 0.7), type = "quantile")

  # format
  expect_equal(format(dist), "mixture<q>(0.3*N(0, 1), 0.7*t(10, 0, 1))")

  # quantile
  p <- 0.25
  expect_equal(quantile(dist, p), 0.3 * qnorm(p) + 0.7 * qt(p, 10), tolerance = 1e-6)

  # cdf inverts quantile
  expect_equal(cdf(dist, quantile(dist, 0.5)), 0.5, tolerance = 1e-5)

  # density > 0 at the mean
  expect_gt(density(dist, mean(dist)), 0)

  # mean
  expect_equal(mean(dist), 0.3 * 0 + 0.7 * 0)
})

test_that("Quantile mixture: density integrates to 1", {
  dist <- dist_mixture(dist_normal(0, 1), dist_normal(5, 1), weights = c(0.4, 0.6), type = "quantile")

  # Density integrates to 1 over a wide range
  integral <- stats::integrate(
    function(x) vapply(x, \(xi) density(dist, xi), numeric(1L)),
    lower = -5, upper = 12
  )$value
  expect_equal(integral, 1, tolerance = 0.01)
})

test_that("Quantile mixture rejects multivariate distributions", {
  mu <- c(0, 0)
  sigma <- diag(2)
  expect_error(
    dist_mixture(
      dist_multivariate_normal(mu = list(mu), sigma = list(sigma)),
      dist_multivariate_normal(mu = list(mu), sigma = list(sigma)),
      weights = c(0.5, 0.5),
      type = "quantile"
    ),
    "univariate"
  )
})

test_that("Mixtures with different K and component families in one vector", {
  m2 <- dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.5, 0.5))
  m3 <- dist_mixture(
    dist_normal(0, 1), dist_student_t(10), dist_degenerate(2),
    weights = c(0.2, 0.5, 0.3)
  )
  m1 <- dist_mixture(dist_exponential(2), dist_exponential(3), weights = c(0.1, 0.9))
  x <- c(m2, m3, m1)

  expect_equal(
    format(x),
    c(format(m2), format(m3), format(m1))
  )
  expect_equal(family(x), rep("mixture", 3))
  expect_equal(
    family(x, recursive = TRUE),
    list(
      list(family = "mixture", dist = list("normal", "normal")),
      list(family = "mixture", dist = list("normal", "student_t", "degenerate")),
      list(family = "mixture", dist = list("exponential", "exponential"))
    )
  )

  # Each element matches the same mixture on its own
  each <- function(f, ...) unlist(lapply(seq_along(x), function(i) f(x[i], ...)))
  expect_equal(mean(x), each(mean))
  expect_equal(variance(x), each(variance))
  expect_equal(density(x, 1), each(density, 1))
  expect_equal(cdf(x, 1), each(cdf, 1))
  expect_equal(cdf(x, 1, tail = "upper"), 1 - cdf(x, 1))
  expect_equal(quantile(x, 0.3), each(quantile, 0.3), tolerance = 1e-6)
  expect_equal(
    quantile(x, 0.3, tail = "upper"), quantile(x, 0.7), tolerance = 1e-5
  )
  expect_equal(
    cdf(x, list(c(0, 1, 2)))[[1]],
    c(cdf(x[1], 0), cdf(x[2], 1), cdf(x[3], 2))
  )

  # Support is the union of component supports
  expect_equal(field(support(x), "lim")[[3]], c(0, Inf))
  expect_equal(field(support(x), "lim")[[2]], c(-Inf, Inf))
  expect_equal(field(support(x[c(1, 1)]), "lim")[[2]], c(-Inf, Inf))
  expect_equal(field(support(c(m1, m1)), "lim")[[2]], c(0, Inf))

  # Draws
  set.seed(1)
  g <- generate(x, list(c(5, 3, 4)))
  expect_equal(lengths(g), c(5, 3, 4))
  g <- generate(x, 2000)
  expect_equal(vapply(g, mean, numeric(1)), mean(x), tolerance = 0.2)
  expect_equal(g[[3]] >= 0, rep(TRUE, 2000))
})

test_that("Quantile mixtures with different K in one vector", {
  m2 <- dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.5, 0.5), type = "quantile")
  m3 <- dist_mixture(
    dist_normal(0, 1), dist_normal(5, 1), dist_exponential(1),
    weights = c(0.2, 0.5, 0.3), type = "quantile"
  )
  x <- c(m2, m3)
  each <- function(f, ...) unlist(lapply(seq_along(x), function(i) f(x[i], ...)))

  expect_equal(format(x), c(format(m2), format(m3)))
  expect_equal(mean(x), each(mean))
  expect_equal(variance(x), each(variance))
  expect_equal(quantile(x, 0.3), each(quantile, 0.3))
  expect_equal(cdf(x, 2), each(cdf, 2))
  expect_equal(cdf(x, list(quantile(x, 0.4)))[[1]], c(0.4, 0.4), tolerance = 1e-5)
  expect_equal(cdf(x, 2, tail = "upper"), 1 - cdf(x, 2), tolerance = 1e-6)
  expect_equal(density(x, 2), each(density, 2))
  expect_equal(density(x, 100), c(0, 0))
  expect_equal(field(support(x), "lim")[[1]], c(-Inf, Inf))
  expect_equal(lengths(generate(x, list(c(3, 6)))), c(3, 6))
})

test_that("cdf() of quantile mixtures of discrete distributions", {
  # The truth is from the quantile function on a fine grid of probabilities
  p <- (1:1e6 - 0.5) / 1e6
  Q <- 0.5 * qpois(p, 3) + 0.5 * qpois(p, 5)
  x <- dist_mixture(dist_poisson(3), dist_poisson(5), weights = c(0.5, 0.5), type = "quantile")
  a <- c(-1, 0, 0.5, 3, 3.2, 7)
  truth <- vapply(a, function(ai) mean(Q <= ai), numeric(1))
  expect_equal(cdf(x, a)[[1]], truth, tolerance = 1e-5)
  expect_equal(cdf(x, a, tail = "upper")[[1]], 1 - truth, tolerance = 1e-5)
  expect_equal(cdf(x, 3), ppois(2, 3))
  expect_equal(mean(x >= 3), mean(Q >= 3), tolerance = 1e-5)
  expect_equal(mean(x < 3), mean(Q < 3), tolerance = 1e-5)
  expect_equal(cdf(x, 1000), 1)

  # Unequal weights and different families
  Q <- (qbinom(p, 10, 0.3) + qpois(p, 2) + qbinom(p, 5, 0.5)) / 3
  y <- dist_mixture(
    dist_binomial(10, 0.3), dist_poisson(2), dist_binomial(5, 0.5),
    weights = rep(1 / 3, 3), type = "quantile"
  )
  a <- c(0, 1, 7 / 3, 8 / 3, 20 / 3, 10)
  truth <- vapply(a, function(ai) mean(Q <= ai + 1e-9), numeric(1))
  expect_equal(cdf(y, a)[[1]], truth, tolerance = 1e-5)

  # Vectors of mixtures, with continuous components and missing values
  z <- c(x, dist_mixture(dist_normal(), dist_poisson(2), weights = c(0.5, 0.5), type = "quantile"))
  expect_equal(cdf(z, 3), c(ppois(2, 3), cdf(z[2], 3)))
  expect_equal(cdf(z[2], 3), 0.94735, tolerance = 1e-4)
  expect_equal(cdf(z, NA_real_), c(NA_real_, NA_real_))
})

test_that("Multivariate mixtures in one vector", {
  mv <- function(mu, sigma = diag(2)) dist_multivariate_normal(mu = list(mu), sigma = list(sigma))
  x <- c(
    dist_mixture(mv(c(0, 0)), mv(c(1, 2), diag(2) * 2), weights = c(0.3, 0.7)),
    dist_mixture(mv(c(5, 5)), mv(c(1, 1)), mv(c(-1, 0)), weights = c(0.2, 0.3, 0.5))
  )
  expect_equal(mean(x), rbind(c(0.7, 1.4), 0.2 * c(5, 5) + 0.3 * c(1, 1) + 0.5 * c(-1, 0)))
  cv <- covariance(x)
  expect_equal(lengths(cv), c(4L, 4L))
  m <- c(0.7, 1.4)
  expect_equal(
    cv[[1]],
    0.3 * (tcrossprod(c(0, 0) - m) + diag(2)) + 0.7 * (tcrossprod(c(1, 2) - m) + 2 * diag(2))
  )
  at <- rbind(c(0, 0), c(1, 1))
  expect_equal(
    density(x, list(at))[[1]],
    c(density(x[1], at[1, , drop = FALSE]), density(x[2], at[2, , drop = FALSE]))
  )
  expect_equal(
    density(x[1], rbind(c(0, 0))),
    0.3 * mvtnorm::dmvnorm(c(0, 0)) + 0.7 * mvtnorm::dmvnorm(c(0, 0), c(1, 2), 2 * diag(2))
  )
  expect_error(quantile(x, 0.5))
  set.seed(1)
  g <- generate(x, list(c(4, 7)))
  expect_equal(vapply(g, nrow, integer(1)), c(4L, 7L))
  expect_equal(vapply(g, ncol, integer(1)), c(2L, 2L))
  expect_equal(format(field(support(x), "lim")[[1]]), format(matrix(c(-Inf, Inf), 2, 2)))
})

test_that("quantile() of mixtures is accurate for many mixtures and probabilities", {
  d <- c(
    dist_mixture(dist_normal(0, 1), dist_normal(5, 2), weights = c(0.3, 0.7)),
    dist_mixture(dist_gamma(2, 1), dist_normal(-3, 1), dist_cauchy(0, 1), weights = c(0.2, 0.3, 0.5)),
    dist_mixture(dist_normal(0, 1e-8), dist_normal(5, 2), weights = c(0.5, 0.5))
  )
  p <- c(1e-10, 0.01, 0.25, 0.5, 0.9)
  for (tail in c("lower", "upper")) {
    q <- quantile(d, p, tail = tail)
    for (i in seq_along(d)) {
      expect_equal(cdf(d[i], q[[i]], tail = tail)[[1L]] / p, rep(1, 5), tolerance = 1e-6)
    }
  }
  # The mixtures don't affect each other
  p <- c(0, 0.3, NA)
  expect_equal(
    unlist(quantile(d, p)),
    unlist(lapply(seq_along(d), function(i) quantile(d[i], p)[[1L]]))
  )
})

test_that("quantile() of mixtures with point masses is exact", {
  d <- dist_mixture(dist_poisson(3), dist_poisson(20), weights = c(0.5, 0.5))
  p <- c(1e-10, 0.01, 0.1, 0.5, 0.9, 0.999)
  x <- 0:200
  lower <- (ppois(x, 3) + ppois(x, 20)) / 2
  upper <- (ppois(x, 3, lower.tail = FALSE) + ppois(x, 20, lower.tail = FALSE)) / 2
  expect_identical(quantile(d, p)[[1L]], as.double(x[vapply(p, function(p) which(lower >= p)[1L], 1L)]))
  expect_identical(
    quantile(d, p, tail = "upper")[[1L]],
    as.double(x[vapply(p, function(p) which(upper <= p)[1L], 1L)])
  )
  # The cdf() is exactly the probability until the next value
  expect_equal(quantile(d, cdf(d, 7)), 7)

  d <- dist_mixture(dist_degenerate(0.5), dist_normal(0, 1), weights = c(0.3, 0.7))
  expect_equal(quantile(d, 0.6), 0.5)
  # The smallest value is used where there is no probability
  d <- dist_mixture(dist_uniform(0, 1), dist_uniform(5, 6), weights = c(0.5, 0.5))
  expect_equal(quantile(d, 0.5), 1)
})

test_that("quantile() of mixtures with a missing component is missing", {
  d <- c(
    dist_mixture(dist_normal(NA_real_, 1), dist_normal(0, 1), weights = c(0.5, 0.5)),
    dist_mixture(dist_normal(0, 1), dist_normal(0, 1), weights = c(0.5, 0.5))
  )
  expect_equal(quantile(d, 0.5), c(NA, 0))
})

test_that("Mixtures only hold and combine their own parameters", {
  d <- dist_mixture(
    c(dist_normal(1:3, 1), NA, dist_poisson(5)), dist_normal(0, 1:5),
    weights = c(0.3, 0.7)
  )
  comps <- vctrs::field(dist_elem(d, 1:5), "dist")
  expect_equal(vapply(comps, function(x) sum(vctrs::list_sizes(x@x)), integer(1L)), c(2L, 2L, 2L, 1L, 2L))

  # Repeated components are only included once, and the order is kept
  flat <- mixture_flatten(comps[c(5, 1, 1, 4, 2)])
  expect_equal(sum(vctrs::list_sizes(flat@x)), 7L)
  expect_equal(
    format(flat),
    format(c(
      dist_poisson(5), dist_normal(0, 5), dist_normal(1, 1), dist_normal(0, 1),
      dist_normal(1, 1), dist_normal(0, 1), NA, dist_normal(0, 4),
      dist_normal(2, 1), dist_normal(0, 2)
    ))
  )
  expect_equal(
    cdf(d[c(5, 1, 3)], 2),
    0.3 * c(ppois(2, 5), pnorm(2, 1), pnorm(2, 3)) + 0.7 * pnorm(2, 0, c(5, 1, 3))
  )
})

test_that("Log density of mixtures doesn't underflow", {
  dist <- dist_mixture(dist_normal(0, 1), dist_normal(10, 4), weights = c(0.3, 0.7))
  at <- c(-3, 0, 5, 20)
  expect_equal(
    density(dist, at, log = TRUE)[[1]],
    log(0.3 * dnorm(at) + 0.7 * dnorm(at, 10, 4))
  )
  # The density is zero far into the tail, but the log density is finite
  expect_equal(density(dist, 1000), 0)
  expect_equal(
    density(dist, 1000, log = TRUE),
    log(0.7) + dnorm(1000, 10, 4, log = TRUE)
  )
  # Mixtures of mixtures
  expect_equal(
    density(dist_mixture(dist, dist, weights = c(0.5, 0.5)), 1000, log = TRUE),
    density(dist, 1000, log = TRUE)
  )

  skip_if_not_installed("mvtnorm")
  dist <- dist_mixture(
    dist_multivariate_normal(c(0, 0), diag(2)),
    dist_multivariate_normal(c(3, 3), diag(2)),
    weights = c(0.4, 0.6)
  )
  at <- rbind(c(0, 0), c(1, 2), c(100, -100))
  ld <- density(dist, at, log = TRUE)[[1]]
  expect_equal(ld[1:2], log(density(dist, at)[[1]][1:2]))
  # The squared distances of the last point are 20000 and 20018
  expect_equal(ld[3], -log(2 * pi) - 1e4 + log(0.4 + 0.6 * exp(-9)))
})

test_that("Log density of mixtures is the log of the density", {
  x <- c(
    # No density from one component, or from either
    dist_mixture(dist_uniform(0, 1), dist_uniform(2, 3), weights = c(0.5, 0.5)),
    # A weight of zero
    dist_mixture(dist_normal(0, 1), dist_normal(5, 1), weights = c(0, 1)),
    # An infinite density at 0
    dist_mixture(dist_gamma(0.5, 1), dist_normal(0, 1), weights = c(0.5, 0.5)),
    # Continuous and discrete components
    dist_mixture(dist_normal(0, 1), dist_poisson(2), dist_degenerate(1), weights = c(0.2, 0.5, 0.3)),
    # Missing components and mixtures
    dist_mixture(dist_normal(NA_real_, 1), dist_normal(0, 1), weights = c(0.5, 0.5)),
    dist_mixture(dist_missing(), dist_normal(0, 1), weights = c(0.5, 0.5)),
    dist_missing()
  )
  at <- c(-1, 0, 0.5, 1, 1.5, 2, NA)
  d <- suppressWarnings(density(x, at))
  expect_equal(suppressWarnings(density(x, at, log = TRUE)), lapply(d, log))
  expect_equal(d[[1]][c(1, 3, 5)], c(0, 0.5, 0))
  expect_equal(d[[3]][2], Inf)
  expect_equal(
    suppressWarnings(density(x, list(at), log = TRUE)[[1]]),
    log(suppressWarnings(density(x, list(at))[[1]]))
  )
})

test_that("Mixtures from a list of components", {
  x <- c(dist_normal(0, 1), dist_normal(5, 2))
  y <- c(x, dist_gamma(2, 1))
  w <- c(0.3, 0.7)

  expect_true(dist_mixture(list(x), weights = w) == dist_mixture(!!!x, weights = w))
  expect_true(dist_mixture(list(y)) == dist_mixture(!!!y, weights = rep(1 / 3, 3)))

  # Different numbers of components
  d <- dist_mixture(list(x, y), weights = list(w, c(0.2, 0.3, 0.5)))
  expect_length(d, 2L)
  expect_equal(mean(d), c(3.5, 2.5))

  # One vector of components with several sets of weights
  expect_equal(mean(dist_mixture(list(x), weights = rbind(w, rev(w)))), c(3.5, 1.5))

  # An element with one distribution is a mixture with one component
  expect_equal(mean(dist_mixture(list(x[1], x[2]))), c(0, 5))
  expect_length(dist_mixture(list()), 0L)
})

test_that("Mixtures can be made from their parameters()", {
  d <- c(
    dist_mixture(dist_normal(0:2, 1), dist_normal(0, 10), weights = c(0.3, 0.7)),
    dist_mixture(dist_normal(), dist_gamma(2, 1), dist_exponential(1), weights = c(0.2, 0.3, 0.5))
  )
  p <- parameters(d)
  expect_true(all(dist_mixture(p$dist, weights = p$w) == d))

  q <- dist_mixture(dist_normal(0:2, 1), dist_normal(0, 2), weights = c(0.3, 0.7), type = "quantile")
  p <- parameters(q)
  expect_true(all(dist_mixture(p$dist, weights = p$w, type = "quantile") == q))

  mv <- dist_multivariate_normal(list(c(a = 0, b = 0), c(a = 3, b = 1)), list(diag(2)))
  m <- dist_mixture(list(mv))
  expect_equal(variates(m), c("a", "b"))
  expect_equal(mean(m), cbind(a = 1.5, b = 0.5))

  # Conjugate update of a normal mean, compared with numerical integration
  prior <- d[2]
  p <- parameters(parameters(prior)$dist[[1]])
  w <- c(0.3, 0.7) * dnorm(2, p$mu, sqrt(p$sigma^2 + 1))
  v <- 1 / (1 / p$sigma^2 + 1)
  post <- dist_mixture(
    list(dist_normal(v * (p$mu / p$sigma^2 + 2), sqrt(v))), weights = w / sum(w)
  )
  f <- function(x) density(prior, x)[[1]] * dnorm(2, x)
  total <- integrate(f, -10, 15, rel.tol = 1e-8)$value
  expect_equal(mean(post), integrate(function(x) x * f(x), -10, 15, rel.tol = 1e-8)$value / total, tolerance = 1e-5)
})

test_that("Missing mixtures in a list of components", {
  x <- c(dist_normal(0, 1), dist_normal(5, 2))
  w <- c(0.3, 0.7)
  d <- dist_mixture(list(NA, x, NA), weights = w)
  expect_equal(is.na(d), c(TRUE, FALSE, TRUE))
  expect_equal(mean(d), c(NA, 3.5, NA))

  # The weights of a missing mixture aren't used
  expect_equal(is.na(dist_mixture(list(x, NA), weights = list(w, NULL))), c(FALSE, TRUE))
  expect_equal(is.na(dist_mixture(list(NA, NA))), c(TRUE, TRUE))
  expect_equal(is.na(dist_mixture(list(x, NA), type = "quantile")), c(FALSE, TRUE))

  # A missing component isn't a missing mixture
  expect_equal(is.na(dist_mixture(list(c(x[1], NA)))), FALSE)
})

test_that("Weights can be different for each mixture", {
  a <- dist_normal(0, 1)
  b <- dist_normal(1:2, 2)
  W <- rbind(c(0.7, 0.3), c(0.1, 0.9))
  expected <- c(
    dist_mixture(a, b[1], weights = W[1, ]),
    dist_mixture(a, b[2], weights = W[2, ])
  )
  expect_true(all(dist_mixture(a, b, weights = W) == expected))
  expect_true(all(dist_mixture(a, b, weights = list(W[1, ], W[2, ])) == expected))
  expect_equal(mean(dist_mixture(a, b[2], weights = W)), c(0.6, 1.8))
  expect_equal(
    quantile(dist_mixture(a, b, weights = W, type = "quantile"), 0.3),
    W[, 1] * qnorm(0.3) + W[, 2] * qnorm(0.3, 1:2, 2)
  )

  # Equal weights by default
  expect_equal(mean(dist_mixture(a, b)), c(0.5, 1))
  expect_equal(mean(dist_mixture(b)), 1:2)

  # Only missing weights
  expect_equal(mean(dist_mixture(a, b, weights = rbind(W[1, ], NA))), c(0.3, NA))
})

test_that("Components of mixtures are split in the same way for every family", {
  # `mixture_components()` splits components from one family in one step
  one_by_one <- function(...) do.call(c, Map(function(...) dist_mixture(...), ...))
  i <- c(2, 1, 2)
  comps <- list(
    list(dist_normal(1:3), dist_normal(4)[c(1, 1, 1)]),
    list(dist_normal(1:3)[i], dist_normal(4:6)[3:1]),
    list(dist_normal(1:3), dist_gamma(1:3, 1)),
    list(dist_degenerate(1:3), dist_degenerate(c(1.5, 2, 3))),
    list(dist_student_t(5), dist_student_t(5, ncp = 1:3)),
    list(c(dist_normal(1:2), NA), dist_normal(4:6)),
    list(dist_sample(list(1:3, 1:5, 2:4)), dist_sample(list(1:2, 1:3, 1:9))),
    list(dist_truncated(dist_normal(1:3), 0), dist_truncated(dist_normal(0), 0:2)),
    list(exp(dist_normal(1:3)), dist_normal(1:3)^3),
    list(dist_multivariate_normal(list(1:2, 3:4, 5:6), list(diag(2))),
         dist_multivariate_normal(list(1:2), list(diag(2), 2 * diag(2), diag(2))))
  )
  for (x in comps) {
    x <- vctrs::vec_recycle_common(!!!x, .size = 3L)
    expect_equal(format(dist_mixture(!!!x)), format(one_by_one(x[[1]], x[[2]])))
    expect_equal(mean(dist_mixture(!!!x)), mean(one_by_one(x[[1]], x[[2]])))
  }
})

test_that("Errors for the components and weights of dist_mixture()", {
  x <- c(dist_normal(0, 1), dist_normal(5, 2))
  w <- c(0.3, 0.7)

  msg <- "Components must be distribution vectors"
  expect_error(dist_mixture(), msg)
  expect_error(dist_mixture(x, x, weight = w), msg)
  expect_error(dist_mixture(list(x), list(x)), msg)
  expect_error(dist_mixture(list(x, NULL)), msg)

  msg <- "a weight for each component"
  expect_error(dist_mixture(x, weights = w), msg)
  expect_error(dist_mixture(list(x[1], x[2]), weights = w), msg)
  expect_error(dist_mixture(list(x, c(x, x)), weights = w), msg)

  expect_error(dist_mixture(x, x, weights = c(1, 1)), "must sum to 1")
  expect_error(dist_mixture(x, x, weights = c(NA, 1)), "must sum to 1")
  expect_error(dist_mixture(list(x[0])), "must sum to 1")
  expect_error(dist_mixture(x, x, weights = c(2, -1)), "must not be negative")
  expect_error(dist_mixture(list(x, x), weights = list(w, w, w)), "weights")
})
