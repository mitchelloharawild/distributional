test_that("Horseshoe distribution - format, support and validation", {
  dist <- dist_horseshoe(c(0.5, 1, 2))
  expect_length(dist, 3L)
  expect_equal(format(dist), c("HS(0.5)", "HS(1.0)", "HS(2.0)"))
  expect_equal(format(support(dist)), rep("R", 3))
  expect_error(dist_horseshoe(-1), "tau")
  expect_error(dist_horseshoe(0), "tau")
})

test_that("Horseshoe distribution - lambda is deprecated", {
  rlang::local_options(lifecycle_verbosity = "warning")
  expect_warning(
    dist <- dist_horseshoe(lambda = c(0.5, 1, NA), tau = 2),
    class = "lifecycle_warning_deprecated"
  )
  expect_equal(dist, dist_normal(0, c(1, 2, NA)))
  # Arguments by position were in the other order
  expect_warning(dist <- dist_horseshoe(c(0.5, 1), 2), class = "lifecycle_warning_deprecated")
  expect_equal(dist, dist_normal(0, c(1, 2)))

  rlang::local_options(lifecycle_verbosity = "quiet")
  expect_error(dist_horseshoe(1, lambda = 0), "lambda")
  expect_error(dist_horseshoe(1:3, lambda = 1:2), "recycle")
  rlang::local_options(lifecycle_verbosity = "error")
  expect_no_error(dist_horseshoe(1))
})

test_that("Horseshoe distribution - density is a scale mixture of normals", {
  dist <- dist_horseshoe(c(0.1, 1, 3))
  at <- c(-30, -2, 0.01, 1, 9.9, 10.1)
  for (i in 1:3) {
    tau <- c(0.1, 1, 3)[i]
    # Integrate over lambda = tan(theta)
    mixture <- vapply(at * tau, function(x) {
      integrate(function(theta) 2 / pi * dnorm(x, 0, tan(theta) * tau), 0, pi / 2, rel.tol = 1e-10)$value
    }, numeric(1))
    expect_equal(density(dist, at * tau)[[i]], mixture, tolerance = 1e-8)
    expect_equal(density(dist, at * tau, log = TRUE)[[i]], log(mixture), tolerance = 1e-8)
  }
  expect_equal(density(dist, 0), rep(Inf, 3))
  expect_equal(density(dist, NA_real_), rep(NA_real_, 3))

  # Bounds of the density from Carvalho et al.
  x <- 10^c(-200, -9, -7, 0, 5, 150)
  K <- 1 / sqrt(2 * pi^3)
  d <- density(dist_horseshoe(1), x, log = TRUE)[[1]]
  log1p_ratio <- function(a) ifelse(x < 1e-5, log(a) - 2 * log(x), log1p(a / x^2))
  expect_true(all(d > log(K / 2 * log1p_ratio(4)) - 1e-9))
  expect_true(all(d < log(K * log1p_ratio(2)) + 1e-9))
})

test_that("Horseshoe distribution - cdf", {
  dist <- dist_horseshoe(c(1, 2))
  q <- c(-50, -1, -0.1, 0.3, 4)
  area <- vapply(q, function(x) {
    integrate(function(theta) 2 / pi * pnorm(x / tan(theta)), 0, pi / 2, rel.tol = 1e-10)$value
  }, numeric(1))
  expect_equal(cdf(dist, q)[[1]], area, tolerance = 1e-9)
  expect_equal(cdf(dist, 2 * q)[[2]], area, tolerance = 1e-9)
  expect_equal(cdf(dist, q, tail = "upper")[[1]], 1 - area, tolerance = 1e-9)
  expect_equal(cdf(dist, q, log = TRUE)[[1]], log(area), tolerance = 1e-9)
  expect_equal(cdf(dist, c(-Inf, 0, Inf, NA))[[1]], c(0, 0.5, 1, NA))
  # The tails decay as 1 / x
  expect_equal(cdf(dist, -1e20)[1], 2 / sqrt(2 * pi^3) * 1e-20, tolerance = 1e-9)
})

test_that("Horseshoe distribution - quantile", {
  dist <- dist_horseshoe(c(1, 2))
  p <- c(1e-100, 1e-10, 0.01, 0.2499, 0.25, 0.2501, 0.49, 0.6, 0.975)
  q <- quantile(dist, p)
  expect_equal(cdf(dist[1], q[[1]])[[1]] / p, rep(1, 9), tolerance = 1e-10)
  expect_equal(q[[2]], 2 * q[[1]])
  expect_equal(quantile(dist, p, tail = "upper")[[1]], -q[[1]])
  expect_equal(quantile(dist, log(p), log = TRUE)[[1]], q[[1]], tolerance = 1e-10)
  expect_equal(quantile(dist, c(0, 0.5, 1, NA))[[2]], c(-Inf, 0, Inf, NA))
  expect_equal(median(dist), c(0, 0))
})

test_that("Horseshoe distribution - generate", {
  dist <- dist_horseshoe(c(0.5, 2))
  set.seed(1)
  expect_equal(lengths(generate(dist, list(c(2L, 0L)))), c(2L, 0L))
  draws <- generate(dist, 1e4)
  for (i in 1:2) {
    expect_gt(ks.test(draws[[i]], function(q) cdf(dist[i], q)[[1]])$p.value, 0.01)
  }
})

test_that("Horseshoe distribution - moments and missing parameters", {
  dist <- dist_horseshoe(c(1, NA))
  expect_equal(mean(dist), c(NA_real_, NA))
  expect_equal(variance(dist), c(NA_real_, NA))
  expect_equal(skewness(dist), c(NA_real_, NA))
  expect_equal(kurtosis(dist), c(NA_real_, NA))
  expect_equal(has_symmetry(dist), c(TRUE, TRUE))
  expect_equal(cdf(dist, 0.5)[2], NA_real_)
  expect_equal(quantile(dist, 0.3)[2], NA_real_)
})

test_that("Horseshoe distribution - hdr", {
  # The central interval, as the density is symmetric and highest at 0
  h <- hdr(dist_horseshoe(1), 50)
  limit <- quantile(dist_horseshoe(1), 0.75)
  expect_equal(vctrs::field(h, "lower")[[1]], -limit, tolerance = 0.01)
  expect_equal(vctrs::field(h, "upper")[[1]], limit, tolerance = 0.01)
})

test_that("Horseshoe distribution - predicates", {
  dist <- dist_horseshoe(c(1, 2), 1)
  expect_identical(is_dist_unimodal(dist), c(TRUE, TRUE))
  expect_identical(is_dist_symmetric(dist), c(TRUE, TRUE))
})
