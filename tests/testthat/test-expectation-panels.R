# Moments of transformed distributions which aren't smooth or light tailed are
# integrated for many distributions together by `expect_panels()`

transformed <- function(dist, g) dist_transformed(dist, g, identity)

test_that("moments with kinks and jumps are accurate", {
  set.seed(1)
  # Including jumps just beside the ends of the panels
  z <- c(seq(-7, 7, length.out = 15)[4:12] + 1e-3, runif(30, -3, 3), 0)
  x <- do.call(c, lapply(z, function(z) transformed(dist_normal(), function(x) as.numeric(x > z))))
  expect_equal(mean(x), pnorm(z, lower.tail = FALSE), tolerance = 1e-9)
  p <- pnorm(z)
  expect_equal(variance(x), p * (1 - p), tolerance = 1e-9)
  # Noticed only from the values at the ends of the panels
  expect_equal(
    mean(transformed(dist_gev(0, 1, 0.2), function(x) as.numeric(x > 1.2))),
    cdf(dist_gev(0, 1, 0.2), 1.2, tail = "upper"), tolerance = 1e-9
  )
  # Many jumps. This is symmetric about -1/6 plus the mean
  steps <- function(x) floor(3 * x) / 3
  expect_equal(mean(transformed(dist_normal(1, 0.5), steps)), 5 / 6, tolerance = 1e-10)

  # A kink, E[max(X - k, 0)]
  k <- c(-5, 0, 0.3, 2, 20)
  x <- do.call(c, lapply(k, function(k) transformed(dist_student_t(3), function(x) pmax(x - k, 0))))
  expect_equal(mean(x), dt(k, 3) * (3 + k^2) / 2 - k * pt(-k, 3), tolerance = 1e-9)
  expect_equal(mean(exp(dist_laplace(c(0, 1, 5), 0.3))), exp(c(0, 1, 5)) / (1 - 0.3^2), tolerance = 1e-9)
})

test_that("moments of heavy tails are accurate, or infinite", {
  p <- c(1, 2, 2.9, 2.99, 3, 3.01, 4)
  x <- do.call(c, lapply(p, function(p) transformed(dist_student_t(3), function(x) abs(x)^p)))
  exact <- rep(Inf, length(p))
  q <- p[p < 3]
  exact[p < 3] <- 3^(q / 2) * gamma((q + 1) / 2) * gamma((3 - q) / 2) / (sqrt(pi) * gamma(1.5))
  expect_equal(mean(x), exact, tolerance = 1e-8)

  # exp(x) f(x) falls over many orders of magnitude before it grows, so the first
  # blocks of the tail seem negligible
  x <- exp(c(dist_student_t(4, 1, c(0.02, 0.1, 1)), dist_burr(2, 3), dist_gh(0, 1, 0.2, 0.1)))
  expect_equal(mean(x), rep(Inf, 5))
  expect_equal(suppressWarnings(variance(x)), rep(NA_real_, 5))
  expect_equal(mean(-x), rep(-Inf, 5))
  inv_boxcox <- function(x) sign(0.2 * x + 1) * abs(0.2 * x + 1)^5
  expect_equal(mean(transformed(dist_cauchy(0, 1), inv_boxcox)), NA_real_)
  # Tails which diverge in opposite directions, and in the same direction
  sinh_x <- transformed(dist_student_t(4), sinh)
  cosh_x <- transformed(dist_student_t(4), cosh)
  expect_equal(mean(c(sinh_x, cosh_x)), c(NA, Inf))
  # A finite limit
  x <- do.call(c, lapply(c(0.2, 0.8, 1, 1.5), function(p) transformed(dist_uniform(0, 1), function(x) x^-p)))
  expect_equal(mean(x), c(1.25, 5, Inf, Inf), tolerance = 1e-8)
  # Oscillates too quickly
  expect_warning(m <- mean(transformed(dist_cauchy(0, 1), function(x) sin(20 * x))), "Could not accurately")
  expect_equal(m, NA_real_)
})

test_that("moments computed together match those computed one at a time", {
  dists <- list(
    dist_normal(1, 0.5), dist_student_t(4, 1, 0.1), dist_cauchy(0, 1), dist_laplace(0, 0.3),
    dist_gamma(2, 3), dist_lognormal(0, 0.5), dist_pareto(3.5, 1), dist_burr(2, 3),
    dist_gev(0, 1, 0.2), dist_weibull(1.5, 1), dist_uniform(-1, 2), dist_inverse_gamma(3, 1)
  )
  fns <- list(
    exp, function(x) x^2, function(x) x^3, function(x) pmax(x, 0.7), function(x) as.numeric(x > 1.2),
    function(x) abs(x - 0.4), function(x) sign(0.2 * x + 1) * abs(0.2 * x + 1)^5
  )
  grid <- expand.grid(d = seq_along(dists), f = seq_along(fns))
  dist <- do.call(c, dists[grid$d])
  tf <- fns[grid$f]
  for (stat in c("mean", "variance")) {
    together <- panel_moments(dist, tf, stat)
    alone <- vapply(seq_along(tf), function(i) {
      suppressWarnings(expect_moment(dist[i], tf[[i]], stat))
    }, numeric(1L))
    found <- !is.nan(together)
    expect_gt(mean(found), 0.8)
    expect_identical(is.na(together[found]), is.na(alone[found]))
    expect_identical(is.infinite(together[found]), is.infinite(alone[found]))
    # (`expect_moment()` is less accurate for jumps)
    expect_equal(together[found], alone[found], tolerance = 1e-6)
  }
})

test_that("an error for one distribution doesn't affect the others", {
  g <- function(x) if (any(x > 1e4)) stop("out of range") else exp(x)
  good <- exp(dist_student_t(4, 1:5, 0.02))
  bad <- transformed(dist_student_t(4), g)
  expect_identical(
    isolate_errors(1:5, function(i) if (any(i == 3L)) stop("no") else i * 2, NaN),
    c(2, 4, NaN, 8, 10)
  )
  # The error isn't hidden, but is the same as for the distribution alone
  alone <- tryCatch(suppressWarnings(mean(bad)), error = conditionMessage)
  both <- tryCatch(suppressWarnings(mean(c(good, bad))), error = conditionMessage)
  if (is.character(alone)) expect_identical(both, alone) else expect_equal(both, c(rep(Inf, 5), alone))
})

test_that("means are infinite when they diverge very far into the tail", {
  df <- c(4, 5.5, 6, 10, 30, 100, 300)
  for (scale in c(0.02, 0.3, 1)) {
    x <- exp(dist_student_t(df, 5, scale))
    expect_equal(mean(x), rep(Inf, length(df)))
    expect_equal(mean(-x), rep(-Inf, length(df)))
    expect_equal(suppressWarnings(variance(x)), rep(NA_real_, length(df)))
  }
  t30 <- dist_student_t(30, 0, 0.02)
  expect_equal(mean(c(transformed(t30, sinh), transformed(t30, cosh))), c(NA, Inf))
  expect_equal(mean(exp(dist_inflated(t30, 0.1))), Inf)
  expect_equal(mean(exp(dist_truncated(t30, 0, Inf))), Inf)
  # The variance can diverge when the mean doesn't
  expect_equal(variance(transformed(dist_normal(), function(x) exp(0.4 * x^2))), Inf)

  # Finite moments are unchanged
  s <- c(0.02, 1, 5, 10, 15)
  expect_equal(mean(exp(dist_normal(5, s))), exp(5 + s^2 / 2))
  s <- c(0.02, 0.3, 0.9)
  expect_equal(mean(exp(dist_laplace(0, s))), 1 / (1 - s^2))
  expect_equal(mean(exp(dist_logistic(0, s))), pi * s / sin(pi * s))
  expect_true(is.finite(mean(exp(dist_truncated(t30, -1, 1)))))
  expect_equal(mean(transformed(dist_student_t(c(5, 30)), function(x) x^2)), c(5 / 3, 30 / 28))
  # Oscillates, but converges
  expect_true(is.finite(variance(transformed(t30, function(x) x^2 * sin(x)))))
})
