test_that("dist_wrap() methods are vectorised over distributions", {
  x <- dist_wrap("norm", mean = 1:3, sd = c(1, 2, 3))
  expect_equal(format(x), c("norm(1, 1)", "norm(2, 2)", "norm(3, 3)"))
  expect_equal(density(x, 0.5), dnorm(0.5, 1:3, 1:3))
  expect_equal(density(x, c(0, 1, 2)), list(dnorm(c(0, 1, 2), 1, 1), dnorm(c(0, 1, 2), 2, 2), dnorm(c(0, 1, 2), 3, 3)))
  expect_equal(log_density(x, 0.5), dnorm(0.5, 1:3, 1:3, log = TRUE))
  expect_equal(cdf(x, 2), pnorm(2, 1:3, 1:3))
  expect_equal(cdf(x, 2, tail = "upper"), pnorm(2, 1:3, 1:3, lower.tail = FALSE))
  expect_equal(quantile(x, 0.3), qnorm(0.3, 1:3, 1:3))
  expect_equal(quantile(x, 0.3, tail = "upper"), qnorm(0.3, 1:3, 1:3, lower.tail = FALSE))
  expect_equal(median(x), c(1, 2, 3))

  set.seed(1)
  g <- generate(x, c(2, 3, 4))
  expect_equal(lengths(g), c(2, 3, 4))
  expect_equal(vapply(g, vec_size, 1L), c(2L, 3L, 4L))
})

test_that("dist_wrap() groups by function and environment", {
  env <- new.env()
  env$dmyexp <- function(x, rate = 1) dexp(x, rate)
  env$pmyexp <- function(q, rate = 1) 1 - exp(-rate * q)
  env$qmyexp <- function(p, rate = 1) -log(1 - p) / rate
  env$rmyexp <- function(n, rate = 1) rexp(n, rate)
  env2 <- new.env()
  env2$dmyexp <- function(x, rate = 1) rep(-1, length(x))
  env2$pmyexp <- function(q, rate = 1) rep(-2, length(q))
  env2$qmyexp <- function(p, rate = 1) rep(-3, length(p))
  env2$rmyexp <- function(n, rate = 1) rep(-4, n)

  x <- c(
    dist_wrap("myexp", rate = 1, package = env),
    dist_wrap("myexp", rate = 1, package = env2),
    dist_wrap("exp", rate = 3),
    dist_wrap("myexp", rate = 2, package = env),
    dist_wrap("exp", rate = 4)
  )
  expect_equal(density(x, 0.5), c(dexp(0.5, 1), -1, dexp(0.5, 3), dexp(0.5, 2), dexp(0.5, 4)))
  expect_equal(cdf(x, 0.5), c(pexp(0.5, 1), -2, pexp(0.5, 3), pexp(0.5, 2), pexp(0.5, 4)))
  expect_equal(cdf(x, 0.5, tail = "upper"), c(1 - pexp(0.5, 1), 3, pexp(0.5, 3, lower.tail = FALSE), 1 - pexp(0.5, 2), pexp(0.5, 4, lower.tail = FALSE)))
  expect_equal(quantile(x, 0.5), c(qexp(0.5, 1), -3, qexp(0.5, 3), qexp(0.5, 2), qexp(0.5, 4)))

  g <- generate(x, c(1, 2, 3, 2, 1))
  expect_equal(lengths(g), c(1, 2, 3, 2, 1))
  expect_equal(g[[2]], c(-4, -4))
  expect_equal(format(x), c("myexp(1)", "myexp(1)", "exp(3)", "myexp(2)", "exp(4)"))
})

test_that("dist_wrap() has a numeric support, so mean() and variance() work", {
  d <- dist_wrap("norm", mean = 1:3, sd = c(1, 2, 3))
  expect_equal(unname(format(support(d))), rep("R", 3))
  expect_equal(unlist(field(support(d), "lim")), rep(c(-Inf, Inf), 3))
  expect_equal(mean(d), c(1, 2, 3), tolerance = 1e-6)
  expect_equal(variance(d), c(1, 4, 9), tolerance = 1e-6)
  expect_equal(mean(dist_wrap("norm")), 0, tolerance = 1e-6)
})

# A discrete uniform distribution on {min, ..., max}, whose r function returns
# doubles (as `extraDistr::rdunif()` does). `q0` is the value of its quantile
# function at 0, relative to `min`.
dunif_env <- function(q0 = 0) {
  env <- new.env()
  env$ddunif <- function(x, min, max) {
    ifelse(x >= min & x <= max & x == round(x), 1 / (max - min + 1), 0)
  }
  env$pdunif <- function(q, min, max) {
    pmin(pmax((floor(q) - min + 1) / (max - min + 1), 0), 1)
  }
  env$qdunif <- function(p, min, max) {
    min + ifelse(p == 0, q0, ceiling(p * (max - min + 1)) - 1)
  }
  env$rdunif <- function(n, min, max) {
    min + floor(stats::runif(n) * (max - min + 1))
  }
  env
}

test_that("dist_wrap(discrete = TRUE) has a support on the integers", {
  env <- dunif_env()

  # The support is the same if it is detected
  d <- dist_wrap("dunif", min = 1, max = 6, package = env)
  expect_equal(format(support(d)), "{1,2,...,6}")

  d <- dist_wrap("dunif", min = 1, max = 6, package = env, discrete = TRUE)
  expect_equal(support(d), new_support_region(list(integer()), list(c(1, 6)), list(c(TRUE, TRUE))))
  expect_equal(mean(d), 3.5, tolerance = 1e-2)
  expect_equal(variance(d), 35/12, tolerance = 1e-2)
  expect_equal(hilo(hdr(d))[[1]], new_hilo(1, 6, 95))

  # `discrete` is not passed on to the wrapped functions, and is not a parameter
  expect_equal(density(d, 3), 1/6)
  expect_equal(cdf(d, 3), 0.5)
  expect_equal(quantile(d, 0.5), 3)
  expect_equal(format(d), "dunif(1, 6)")
  expect_equal(parameters(d), data.frame(dist = "dunif", min = 1, max = 6))

  # Methods for discrete distributions apply to its modifications and comparison
  expect_equal(mean(d < 3), 1/3)
  expect_equal(density(dist_truncated(d, 2, 4.5), 1:5)[[1]], c(0, 1, 1, 1, 0) / 3)
  expect_equal(density(2 * d, 1:4)[[1]], c(0, 1, 0, 1) / 6)
  expect_equal(cdf(d + d, 7), 21/36)
})

test_that("dist_wrap(discrete = TRUE) support has limits with mass", {
  lim <- function(d) field(support(d), "lim")[[1]]
  # The quantile at 0 is below the support, as for `ceiling(p * 6)`
  d <- dist_wrap("dunif", 1, 6, package = dunif_env(q0 = -1), discrete = TRUE)
  expect_equal(quantile(d, 0), 0)
  expect_equal(lim(d), c(1, 6))
  expect_equal(field(support(d), "closed")[[1]], c(TRUE, TRUE))
  # The quantiles are inexact
  d <- dist_wrap("dunif", 1, 6, package = dunif_env(q0 = 1e-10), discrete = TRUE)
  expect_equal(lim(d), c(1, 6), tolerance = 0)

  # Limits which are very unlikely are kept
  d <- dist_wrap("binom", 50, 0.3, discrete = TRUE)
  expect_equal(support(d), support(dist_binomial(50, 0.3)))
})

test_that("dist_wrap(discrete = FALSE) has a continuous support", {
  d <- dist_wrap("norm", mean = 1, sd = 2, discrete = FALSE)
  expect_equal(support(d), support(dist_wrap("norm", mean = 1, sd = 2)))

  # A distribution whose r function gives integers can be made continuous
  expect_equal(format(support(dist_wrap("pois", 4))), "N0")
  expect_equal(format(support(dist_wrap("pois", 4, discrete = FALSE))), "[0,Inf)")
})

test_that("dist_wrap(discrete = ) is vectorised, combined and compared", {
  env <- dunif_env()
  x <- dist_wrap("dunif", 1, c(6, 8), package = env, discrete = c(TRUE, FALSE))
  expect_equal(format(support(x)), c("{1,2,...,6}", "[1,8]"))

  # With distributions whose type is detected
  auto <- dist_wrap("dunif", 1, 6, package = env)
  x <- c(auto, x[1], dist_wrap("norm", 1, 2))
  expect_equal(format(support(x)), c("{1,2,...,6}", "{1,2,...,6}", "R"))
  expect_equal(mean(x), c(3.5, 3.5, 1), tolerance = 1e-6)

  expect_equal(x == x, c(TRUE, TRUE, TRUE))
  expect_true(auto == x[2])
  expect_false(auto == dist_wrap("dunif", 1, 6, package = env, discrete = FALSE))
})

test_that("dist_wrap(discrete = ) must be logical and not missing", {
  expect_error(dist_wrap("norm", discrete = "yes"), "Can't convert `discrete`")
  expect_error(dist_wrap("norm", discrete = NA), "not `NA`")
})

test_that("dist_wrap() passes unnamed arguments by position", {
  x <- dist_wrap("norm", 1:2, 3)
  expect_equal(format(x), c("norm(1, 3)", "norm(2, 3)"))
  expect_equal(density(x, 0.5), dnorm(0.5, 1:2, 3))
  expect_equal(cdf(x, 2, tail = "upper"), pnorm(2, 1:2, 3, lower.tail = FALSE))
  expect_equal(quantile(x, 0.3), qnorm(0.3, 1:2, 3))
  expect_equal(lengths(generate(x, 4)), c(4, 4))

  # mixed with named arguments, and combined with other wrapped distributions
  expect_equal(density(dist_wrap("norm", sd = 3, 1), 0), dnorm(0, 1, 3))
  x <- c(dist_wrap("norm", 1, 2), dist_wrap("norm", mean = 3, sd = 4), dist_wrap("exp", 2))
  expect_equal(density(x, 0.5), c(dnorm(0.5, 1, 2), dnorm(0.5, 3, 4), dexp(0.5, 2)))
})

test_that("as.list() gives individual distributions", {
  x <- c(dist_normal(1:2), dist_missing(), dist_poisson(3))
  out <- as.list(x)
  expect_length(out, 4)
  expect_true(all(vapply(out, is_distribution, logical(1L))))
  expect_equal(vapply(x, mean, numeric(1L)), mean(x))
  expect_identical(as.list(x[0]), list())
})

test_that("dist_wrap() finds functions in packages which aren't attached", {
  skip_if_not_installed("actuar")
  skip_if("package:actuar" %in% search())
  x <- dist_wrap("invparalogis", package = "actuar", shape = 2, rate = 2)
  expect_equal(density(x, 1), actuar::dinvparalogis(1, shape = 2, rate = 2))
})

test_that("dist_wrap() detects discrete distributions with draws of doubles (#175)", {
  env <- dunif_env()
  d <- dist_wrap("dunif", min = 1, max = 6, package = env)
  expect_equal(mean(d), 3.5)
  expect_equal(variance(d), 35 / 12)
  # Without changing the random numbers
  set.seed(1)
  seed <- .Random.seed
  dist_wrap("dunif", min = 1, max = 6, package = env)
  expect_identical(.Random.seed, seed)

  is_discrete <- function(...) is.integer(field(support(dist_wrap(...)), "x")[[1]])
  # A continuous distribution with mass at 0, which almost all of its draws are
  env$dzexp <- function(x, p) ifelse(x == 0, p, (1 - p) * dexp(x))
  env$pzexp <- function(q, p) ifelse(q < 0, 0, p + (1 - p) * pexp(q))
  env$qzexp <- function(u, p) ifelse(u <= p, 0, qexp(pmax(0, u - p) / (1 - p)))
  env$rzexp <- function(n, p) ifelse(runif(n) < p, 0, rexp(n))
  expect_false(is_discrete("zexp", 0.999, package = env))
  # Large values are whole numbers in floating point
  expect_false(is_discrete("unif", 1e17, 2e17))
  expect_false(is_discrete("norm", 0, 1))
  # Without a c.d.f. it isn't known
  env$dhalf <- env$ddunif
  env$qhalf <- env$qdunif
  env$rhalf <- env$rdunif
  expect_false(is_discrete("half", 1, 6, package = env))
  expect_true(is_discrete("half", 1, 6, package = env, discrete = TRUE))
})
