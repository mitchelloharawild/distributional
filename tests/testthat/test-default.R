new_test_dist <- function(cls, methods) {
  ns <- asNamespace("distributional")
  for (generic in names(methods)) {
    registerS3method(generic, cls, methods[[generic]], envir = ns)
  }
  new_dist(placeholder = NA_real_, class = cls)
}

test_that("quantile.dist_default() is vectorised over p", {
  x <- new_test_dist("dist_test_cdf_only", list(
    cdf = function(x, q, ...) stats::pexp(q)
  ))
  q <- suppressWarnings(quantile(x, c(0.1, 0.9))[[1]])
  expect_length(q, 2)
  expect_equal(q, stats::qexp(c(0.1, 0.9)), tolerance = 1e-3)
})

test_that("cdf.dist_default() works for univariate generate()", {
  x <- new_test_dist("dist_test_generate_only", list(
    generate = function(x, times, ...) lapply(times, stats::rexp)
  ))
  set.seed(1)
  expect_equal(cdf(x, c(1, 2))[[1]], stats::pexp(c(1, 2)), tolerance = 1e-2)
})

test_that("names of parameters don't name the results", {
  a <- dist_normal(c(a = 1, b = 2), 1)
  b <- dist_normal(c(3, 4), 1)
  expect_identical(mean(a), c(1, 2))
  expect_identical(mean(c(a, dist_poisson(3))), c(1, 2, 3))
  expect_null(names(quantile(a, 0.5)))
  expect_equal(
    hilo(c(a, b), 80),
    hilo(dist_normal(1:4, 1), 80)
  )
  expect_equal(parameters(a), data.frame(mu = c(1, 2), sigma = 1))
  expect_identical(mean(dist_sample(list(a = 1:3, b = 4:6))), c(2, 5))
})

test_that("Default moments of discrete distributions are exact", {
  x <- dist_wrap("pois", lambda = 3)
  expect_equal(mean(x), 3, tolerance = 1e-10)
  expect_equal(variance(x), 3, tolerance = 1e-9)
})

test_that("Default moments of heavy tailed discrete distributions", {
  # P(X = k) is proportional to 1/k^s for k = 1, 2, ..., with P(X > k) from the
  # Euler-Maclaurin formula
  tail_sum <- function(k, s) {
    a <- k + 20
    rowSums(outer(k, 1:19, function(k, i) (k + i)^-s)) +
      a^(1 - s) / (s - 1) + a^-s / 2 + s * a^(-s - 1) / 12
  }
  dzipf <- function(x, s) ifelse(x < 1, 0, pmax(x, 1)^-s) / tail_sum(0, s[1])
  pzipf <- function(q, s) ifelse(q < 1, 0, 1 - tail_sum(pmax(floor(q), 0), s[1]) / tail_sum(0, s[1]))
  qzipf <- function(p, s) {
    ifelse(p >= 1, Inf, findInterval(p, pzipf(1:1e5, s[1]), left.open = TRUE) + 1)
  }
  rzipf <- function(n, s) rep_len(1L, n)

  # Finite moments
  x <- dist_wrap("zipf", s = 6)
  k <- 1:1e5
  expect_equal(mean(x), sum(k * dzipf(k, 6)), tolerance = 1e-10)
  expect_equal(variance(x), sum(k^2 * dzipf(k, 6)) - sum(k * dzipf(k, 6))^2, tolerance = 1e-8)

  # The mean converges slowly, and the variance is infinite
  x <- dist_wrap("zipf", s = 3)
  m <- lattice_moments(x, support(x))
  expect_equal(m$mean, (pi^2 / 6) / 1.2020569, tolerance = 1e-7)
  expect_identical(m$variance, Inf)
})

test_that("Default moments of continuous distributions", {
  # A narrow peak far from 0
  x <- c(
    dist_wrap("norm", mean = 1e4, sd = 1), dist_wrap("gamma", shape = 1e4, rate = 100)
  )
  expect_equal(mean(x), c(1e4, 100))
  expect_equal(variance(x), c(1, 1))

  # Infinite and undefined
  x <- c(dist_wrap("t", df = 1.5), dist_wrap("cauchy"))
  expect_equal(mean(x), c(0, NA))
  expect_equal(variance(x), c(Inf, NA))

  # The density is used without a quantile() method
  x <- new_test_dist("dist_test_density_only", list(
    density = function(x, at, ...) stats::dexp(at),
    generate = function(x, times, ...) lapply(times, stats::rexp),
    support = function(x, ...) {
      n <- vctrs::vec_size(x)
      new_support_region(
        rep(list(numeric()), n), rep(list(c(0, Inf)), n), rep(list(c(TRUE, FALSE)), n)
      )
    }
  ))
  expect_equal(mean(x), 1, tolerance = 1e-6)
  expect_equal(variance(x), 1, tolerance = 1e-6)
})

test_that("generate.dist_default() finds the quantiles of all draws at once", {
  calls <- 0
  x <- new_test_dist("dist_test_quantile_only", list(
    quantile = function(x, p, ...) {
      calls <<- calls + 1
      stats::qexp(p)
    }
  ))
  set.seed(1)
  g <- generate(rep(x, 3), list(c(2, 0, 3)))
  set.seed(1)
  expect_equal(unlist(g), stats::qexp(stats::runif(5)))
  expect_equal(lengths(g), c(2L, 0L, 3L))
  expect_equal(calls, 1)
  expect_equal(generate(x, 0), list(double()))

  mv <- new_test_dist("dist_test_quantile_mv", list(
    quantile = function(x, p, ...) cbind(p, p)
  ))
  expect_error(generate(mv, 2), "needs a `generate\\(\\)` method")
})

test_that("Families without quantiles have no point masses to find", {
  # The c.d.f. of no distributions can be `NULL` for families in other packages
  x <- new_test_dist("dist_test_no_quantiles", list(
    quantile = function(x, p, ...) rep(NA_real_, vctrs::vec_size(x)),
    cdf = function(x, q, ...) if (vctrs::vec_size(x)) rep(NA_real_, vctrs::vec_size(x))
  ))
  expect_length(point_mass_parts(x)$x, 0)
})
