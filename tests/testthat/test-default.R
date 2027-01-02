new_test_dist <- function(cls, methods) {
  ns <- asNamespace("distributional")
  for (generic in names(methods)) {
    registerS3method(generic, cls, methods[[generic]], envir = ns)
  }
  new_dist(placeholder = 0, class = cls)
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

# Exp(1) primitives, used to build families implementing subsets of them
exp_methods <- list(
  d = list(density = function(x, at, ...) stats::dexp(at)),
  p = list(cdf = function(x, q, ...) stats::pexp(q)),
  q = list(quantile = function(x, p, ...) stats::qexp(p)),
  r = list(generate = function(x, times, ...) lapply(times, stats::rexp))
)
new_exp_dist <- function(cmb) {
  methods <- unlist(unname(exp_methods[strsplit(cmb, "")[[1]]]), recursive = FALSE)
  new_test_dist(paste0("dist_test_exp_", cmb), methods)
}

test_that("Any of density(), cdf(), quantile() or generate() gives every statistic", {
  for (cmb in c("dpqr", "dpq", "dqr", "dq", "pqr", "q", "dp", "pr", "dr", "p", "d", "r")) {
    x <- new_exp_dist(cmb)
    # Random draws give less precise estimates
    tol <- if (cmb == "r") 0.05 else 1e-3
    set.seed(42)
    info <- paste("implements", cmb)
    expect_equal(cdf(x, c(0.5, 1, 3))[[1]], stats::pexp(c(0.5, 1, 3)), tolerance = tol, info = info)
    expect_equal(quantile(x, 0.9)[[1]], stats::qexp(0.9), tolerance = tol, info = info)
    expect_equal(quantile(x, c(0.1, 0.9))[[1]], stats::qexp(c(0.1, 0.9)), tolerance = tol, info = info)
    expect_equal(median(x), log(2), tolerance = tol, info = info)
    expect_equal(mean(x), 1, tolerance = tol, info = info)
    expect_equal(variance(x), 1, tolerance = tol, info = info)
    x_hilo <- hilo(x, 95)
    expect_equal(field(x_hilo, "lower"), stats::qexp(0.025), tolerance = tol, info = info)
    expect_equal(field(x_hilo, "upper"), stats::qexp(0.975), tolerance = tol, info = info)
    # The 95% HDR of Exp(1) is [0, -log(0.05)], use a coarse grid for speed
    x_hdr <- hilo(hdr(x, 95, n = 128), n = 128)[[1]]
    expect_equal(
      c(field(x_hdr, "lower"), field(x_hdr, "upper")),
      c(0, -log(0.05)), tolerance = 0.05, info = info
    )
    expect_length(generate(x, 10)[[1]], 10)
  }
})

test_that("quantile.dist_default() inverts the cdf precisely", {
  x <- new_exp_dist("p")
  expect_equal(quantile(x, c(0.025, 0.5, 0.975))[[1]], stats::qexp(c(0.025, 0.5, 0.975)), tolerance = 1e-8)
  # The lower support limit is found from the cdf
  expect_equal(quantile(x, 0)[[1]], 0, tolerance = 1e-8)
  # Far from the starting interval
  x <- new_test_dist("dist_test_normal_far_cdf", list(
    cdf = function(x, q, ...) stats::pnorm(q, 1e4, 2)
  ))
  expect_equal(quantile(x, c(0.1, 0.9))[[1]], stats::qnorm(c(0.1, 0.9), 1e4, 2), tolerance = 1e-8)
  # Known support limits are used for the bounds
  x <- new_test_dist("dist_test_beta_cdf", list(
    cdf = function(x, q, ...) stats::pbeta(q, 2, 3),
    support = function(x, ...) {
      n <- vctrs::vec_size(x)
      new_support_region(rep(list(numeric()), n), rep(list(c(0, 1)), n), rep(list(c(TRUE, TRUE)), n))
    }
  ))
  expect_equal(quantile(x, c(0, 0.3, 1))[[1]], stats::qbeta(c(0, 0.3, 1), 2, 3), tolerance = 1e-8)
})

test_that("cdf.dist_default() inverts the quantile function or integrates the density", {
  expect_equal(cdf(new_exp_dist("q"), c(-1, 0.1, 2))[[1]], stats::pexp(c(-1, 0.1, 2)), tolerance = 1e-8)
  expect_equal(cdf(new_exp_dist("d"), c(-1, 0.1, 2))[[1]], stats::pexp(c(-1, 0.1, 2)), tolerance = 1e-6)
})

test_that("Default fallbacks error informatively instead of recursing", {
  x <- new_test_dist("dist_test_nothing", list())
  expect_error(cdf(x, 1), "Implement at least one of")
  expect_error(quantile(x, 0.5), "Implement at least one of")
  expect_error(generate(x, 1), "Implement at least one of")
  expect_error(mean(x), "Implement at least one of")
  expect_error(hilo(x), "Implement at least one of")
})

test_that("Moments don't use a quantile() method that ignores `tail`", {
  x <- new_test_dist("dist_test_no_tail", list(
    density = function(x, at, ...) stats::dexp(at),
    quantile = function(x, p, ...) stats::qexp(p)
  ))
  expect_equal(mean(x), 1, tolerance = 1e-4)
  expect_equal(variance(x), 1, tolerance = 1e-4)
})
