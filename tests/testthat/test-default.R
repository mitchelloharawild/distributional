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
    x_hdr <- hdr(x, 95, n = 128)
    expect_equal(
      c(field(x_hdr, "lower")[[1]], field(x_hdr, "upper")[[1]]),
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
