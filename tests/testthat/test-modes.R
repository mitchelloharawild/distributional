mode_list <- function(x, ...) unclass(lapply(modes(x, ...), identity))

test_that("Modes of discrete distributions", {
  # Tied neighbouring values are each a mode
  expect_equal(mode_list(dist_poisson(c(3, 2.5, 0.5))), list(c(2, 3), 2, 0))
  expect_equal(modes(dist_poisson(c(3, 2.5, 0.5)), global = TRUE), c(2, 2, 0))
  expect_equal(mode_list(dist_binomial(c(5, 4), 0.5)), list(c(2, 3), 2))
  expect_equal(mode_list(dist_bernoulli(c(0.5, 0.3, 0.9))), list(c(0, 1), 0, 1))
  expect_equal(mode_list(dist_geometric(0.3)), list(0))
  expect_equal(mode_list(dist_negative_binomial(3, 0.5)), list(c(1, 2)))
  expect_equal(mode_list(dist_truncated(dist_poisson(5.5), 7, 9)), list(7))

  # Separate peaks
  x <- dist_mixture(dist_poisson(2.5), dist_poisson(20), weights = c(0.5, 0.5))
  p <- (dpois(0:40, 2.5) + dpois(0:40, 20)) / 2
  expect_equal(mode_list(x), list(which(diff(sign(diff(p))) < 0)))
  expect_equal(modes(x, global = TRUE), 2)
  expect_equal(mode_list(dist_inflated(dist_poisson(5.5), 0.3)), list(c(0, 5)))
})

test_that("Modes of discrete distributions that aren't on the integers", {
  expect_equal(mode_list(0.1 * dist_poisson(3)), list(c(0.2, 0.3)))
  expect_equal(modes(0.1 * dist_poisson(3), global = TRUE), 0.2)
  expect_equal(mode_list(2 * dist_poisson(3)), list(c(4, 6)))
  expect_equal(mode_list((dist_poisson(3) - 3)^2), list(1))
  expect_equal(mode_list(floor(dist_normal(0, 2))), list(c(-1, 0)))
  expect_equal(mode_list(floor(dist_normal(0.5, 20))), list(0))
  expect_equal(mode_list(round(dist_normal(100, 1e4))), list(100))
  expect_equal(
    mode_list(dist_mixture(dist_degenerate(0.5), dist_degenerate(2), weights = c(0.3, 0.7))),
    list(2)
  )
  x <- dist_mixture(0.1 * dist_poisson(3.5), dist_degenerate(2.05), weights = c(0.7, 0.3))
  expect_equal(mode_list(x), list(c(0.3, 2.05)))
  expect_equal(modes(x, global = TRUE), 2.05)
})

test_that("Return types of modes()", {
  x <- c(dist_poisson(3), NA, dist_degenerate(5))
  expect_s3_class(modes(x), "vctrs_list_of")
  expect_identical(attr(modes(x), "ptype"), double())
  expect_equal(mode_list(x), list(c(2, 3), NA_real_, 5))
  expect_identical(modes(x, global = TRUE), c(2, NA, 5))

  expect_identical(modes(dist_poisson(3)[0], global = TRUE), double())
  expect_length(modes(dist_poisson(3)[0]), 0L)
  expect_s3_class(modes(dist_poisson(3)[0]), "vctrs_list_of")
  expect_equal(mode_list(dist_missing(2)), list(NA_real_, NA_real_))
  expect_identical(modes(dist_missing(2), global = TRUE), c(NA_real_, NA_real_))
  expect_identical(modes(dist_poisson(NA_real_), global = TRUE), NA_real_)

  # Values are numbers, as for median()
  expect_identical(modes(dist_degenerate(TRUE), global = TRUE), 1)
  expect_identical(modes(dist_degenerate("a"), global = TRUE), NA_real_)
  expect_identical(modes(dist_categorical(list(c(0.3, 0.7))), global = TRUE), NA_real_)
})

test_that("Return types of modes() for multivariate distributions", {
  x <- dist_degenerate(list(c(a = 1, b = 2), c(a = 3, b = 4)))
  expect_equal(modes(x), list(rbind(c(a = 1, b = 2)), rbind(c(a = 3, b = 4))))
  expect_equal(modes(x, global = TRUE), median(x))
  expect_equal(modes(c(x, NA), global = TRUE), median(c(x, NA)))
  expect_equal(modes(c(x, NA))[[3]], rbind(c(a = NA_real_, b = NA_real_)))
  expect_equal(modes(x[0], global = TRUE), median(x[0]))
  y <- c(dist_degenerate(5), dist_degenerate(list(c(1, 2))), NA)
  expect_equal(modes(y, global = TRUE), median(y))
  expect_equal(modes(y), list(5, rbind(c(1, 2)), NA_real_))

  expect_error(modes(dist_multinomial(3, list(c(0.3, 0.7)))), "multivariate `multinomial`")
})

test_that("Modes of continuous distributions from their density", {
  expect_mode <- function(x, m, tolerance = 1e-6) {
    expect_equal(modes_search(dist_elem(x, 1L), 512), m, tolerance = tolerance)
  }
  expect_mode(dist_normal(2, 3), 2)
  expect_mode(dist_cauchy(1e6, 1e-3), 1e6, tolerance = 1e-12)
  expect_mode(dist_gamma(3, 2), 1)
  expect_mode(dist_laplace(1, 2), 1)
  expect_mode(dist_lognormal(0, 5), exp(-25))
  # At the limits of the support
  expect_identical(modes_search(dist_elem(dist_exponential(2), 1L), 512), 0)
  expect_identical(mode_list(dist_truncated(dist_normal(), 1, 4)), list(1))
  expect_equal(modes(dist_truncated(dist_normal(), c(0, -1), c(1, 0)), global = TRUE), c(0, 0), tolerance = 1e-12)
  # No formula
  expect_no_warning(m <- modes(dist_student_t(4, 1, 2, ncp = 1), global = TRUE))
  expect_equal(m, 1 + 2 * optimize(dt, c(0, 2), df = 4, ncp = 1, maximum = TRUE, tol = 1e-9)$maximum, tolerance = 1e-6)
  expect_equal(modes(log(dist_gamma(2, 1)), global = TRUE), log(2), tolerance = 1e-6)
  # The numerical derivative is less precise near 0
  expect_equal(modes(log10(dist_exponential(1)), global = TRUE), 0, tolerance = 1e-5)
  expect_equal(modes(exp(dist_normal(0, 0.5) + 0), global = TRUE), exp(-0.25), tolerance = 1e-6)
  expect_equal(modes(dist_uniform(0, 1) + dist_uniform(0, 1), global = TRUE), 1, tolerance = 1e-4)
  x <- dist_mixture(dist_normal(), dist_normal(8), weights = c(0.5, 0.5)) + dist_uniform(0, 1)
  expect_equal(mode_list(x), list(c(0.5, 8.5)), tolerance = 1e-3)
})

test_that("Modes of monotonic transformations", {
  shape <- c(0.2, 1, 3, 200)
  rate <- c(5, 0.01, 1, 30)
  x <- dist_gamma(shape, rate)
  expect_equal(mode_list(log10(x)), as.list(log10(shape / rate)), tolerance = 1e-6)
  # Without an inverse
  y <- dist_transformed(x, function(x) log(x))
  expect_equal(mode_list(y), as.list(log(shape / rate)), tolerance = 1e-6)
  # Decreasing
  y <- dist_transformed(x, function(x) 1 / x, function(x) 1 / x)
  expect_equal(mode_list(y), as.list(rate / (shape + 1)), tolerance = 1e-6)
  expect_equal(mode_list(exp(dist_normal(c(0, 1), c(0.5, 1)))), list(exp(-0.25), 1), tolerance = 1e-6)

  # No false peaks in the tails
  a <- c(0.9043, 26.82, 0.5475, 16, 50, 0.3)
  b <- c(0.4196, 0.7497, 0.472, 0.5534, 0.3, 50)
  x <- dist_transformed(dist_beta(a, b), qlogis, plogis)
  expect_no_warning(m <- mode_list(x))
  expect_equal(m, as.list(log(a / b)), tolerance = 1e-6)

  # Transformations can add peaks
  x <- dist_transformed(dist_normal(c(0, 0.8948), c(1, 3.651)), plogis, qlogis)
  h <- function(z) z - 0.8948 - 3.651^2 * (2 * plogis(z) - 1)
  peaks <- c(uniroot(h, c(-30, -5), tol = 1e-12)$root, uniroot(h, c(5, 30), tol = 1e-12)$root)
  m <- modes(x)
  expect_equal(m[[1]], 0.5)
  expect_length(m[[2]], 2L)
  expect_equal(m[[2]], plogis(peaks), tolerance = 1e-8)

  # Monotonic for only some of the distributions
  x <- dist_transformed(dist_normal(c(0, 20)), function(x) x^2, sqrt)
  expect_equal(mode_list(x), list(0, (10 + sqrt(99))^2), tolerance = 1e-6)
  # At a limit
  expect_equal(mode_list(exp(dist_exponential(c(1, 3)))), list(1, 1))
  expect_equal(mode_list(dist_transformed(dist_gamma(c(0.5, 0.2), 1), function(x) x^2, sqrt)), list(0, 0))
  # Rounding isn't smooth
  step <- function(x) round(x * 1e4) / 1e4
  expect_equal(transformed_modes(dist_normal(0, 1), step, NULL, 512), list(NULL))
  expect_equal(modes(c(log(dist_gamma(2, 1)), NA), global = TRUE), c(log(2), NA), tolerance = 1e-6)
})

test_that("Modes of truncated distributions", {
  x <- dist_truncated(dist_normal(c(0, 5, -5, NA), 1), -1, 2)
  expect_identical(mode_list(x), list(0, 2, -1, NA_real_))
  # Found by searching
  x <- c(
    dist_normal(1, 2), dist_gamma(c(0.5, 4), 2), dist_student_t(5, 1), dist_gumbel(0, 1),
    dist_laplace(1, 2), dist_beta(2, 3), dist_weibull(2, 1), dist_lognormal(0, 0.5)
  )
  for (lim in list(c(-0.1, 0.2), c(0.3, 0.6), c(0.1, 3))) {
    y <- dist_truncated(x, lim[1], lim[2])
    searched <- lapply(seq_along(y), function(i) modes.dist_default(dist_elem(y, i))[[1L]])
    expect_equal(mode_list(y), searched, tolerance = 1e-6)
  }
  # Flat peaks use the midpoint within the bounds
  x <- dist_truncated(dist_uniform(0, 4), c(-1, 1, 3), c(1, 2, 9))
  expect_equal(mode_list(x), list(0.5, 1.5, 3.5))
  expect_equal(mode_list(dist_truncated(dist_beta(1, 1), 0.2, 0.5)), list(0.35))
  # Bounds that aren't possible values
  expect_equal(mode_list(dist_truncated(dist_poisson(5.5), 6.5, 9)), list(7))
  # The far tail, where the probability within the bounds is 0
  expect_identical(mode_list(dist_truncated(dist_normal(), 50, 60)), list(50))
  x <- dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.5, 0.5))
  expect_equal(mode_list(dist_truncated(x, -4, 4)), list(c(-3, 3)), tolerance = 1e-6)
})

test_that("Modes of mixtures", {
  x <- dist_mixture(dist_normal(-3, 1), dist_normal(3, 0.5), weights = c(0.6, 0.4))
  expect_equal(mode_list(x), list(c(-3, 3)), tolerance = 1e-6)
  expect_equal(modes(x, global = TRUE), 3, tolerance = 1e-6)
  expect_equal(mode_list(0.3 * x), list(c(-0.9, 0.9)), tolerance = 1e-6)
  # Components that aren't separate
  x <- dist_mixture(dist_normal(-1, 1), dist_normal(1, 1), weights = c(0.5, 0.5))
  expect_equal(mode_list(x), list(0), tolerance = 1e-6)
  # Equal peaks give the lowest
  x <- dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.5, 0.5))
  expect_equal(modes(x, global = TRUE), -3, tolerance = 1e-6)
})

test_that("Modes of narrow peaks in mixtures", {
  narrow <- function(w) {
    dist_mixture(dist_normal(0, 1), dist_normal(5, 0.001), weights = c(1 - w, w))
  }
  for (w in c(1e-3, 1e-4, 1e-6)) {
    expect_equal(modes(narrow(w))[[1]], c(0, 5), tolerance = 1e-7)
  }
  expect_equal(modes(c(narrow(0.002), narrow(1e-4)), global = TRUE), c(5, 0), tolerance = 1e-7)
  expect_equal(modes(0.5 * narrow(1e-4))[[1]], c(0, 2.5), tolerance = 1e-7)
  expect_equal(modes(dist_truncated(narrow(1e-4), -1, 6))[[1]], c(0, 5), tolerance = 1e-7)
})

test_that("Modes of flat peaks are their midpoints", {
  x <- dist_mixture(dist_uniform(0, 1), dist_uniform(2, 3), weights = c(0.5, 0.5))
  expect_equal(mode_list(x), list(c(0.5, 2.5)))
  expect_equal(modes(x, global = TRUE), 0.5)
  # A lower flat part beside a peak isn't a mode
  x <- dist_mixture(dist_uniform(0, 1), dist_uniform(0, 4), weights = c(0.5, 0.5))
  expect_equal(mode_list(x), list(0.5))
  expect_equal(mode_list(dist_truncated(dist_uniform(0, 4), 1, 2)), list(1.5))
  x <- dist_quantile(list(0:3), list(c(0, 0.4, 0.6, 1)))
  expect_equal(mode_list(x), list(c(0.5, 2.5)))
  expect_equal(modes(dist_truncated(dist_uniform(0, 4), 0, 1), global = TRUE), 0.5)
  expect_equal(modes(dist_transformed(dist_uniform(0, 1), function(x) 3 * x, function(x) x / 3), global = TRUE), 1.5)
  # Narrow steps
  p <- c(seq(0, 0.5, length.out = 500), 0.503, seq(0.504, 1, length.out = 500))
  expect_equal(modes(dist_quantile(list(0:1000), list(p)), global = TRUE), 499.5)
})

test_that("Modes with an infinite density", {
  expect_equal(mode_list(dist_beta(0.5, 0.5)), list(c(0, 1)))
  expect_equal(modes(dist_beta(0.5, 0.5), global = TRUE), 0)
  expect_equal(mode_list(dist_normal()^2), list(0))
  x <- dist_mixture(dist_beta(0.5, 0.5), dist_normal(3), weights = c(0.5, 0.5))
  expect_equal(mode_list(x), list(c(0, 1, 3)), tolerance = 1e-6)
  expect_equal(modes(x, global = TRUE), 0)
  # At a limit that isn't in the support
  x <- exp(dist_student_t(5))
  expect_equal(mode_list(x), list(c(0, exp(-1))), tolerance = 1e-6)
  expect_equal(modes(x, global = TRUE), 0)
})

test_that("Modes of samples", {
  x <- c(qnorm(ppoints(200)), qnorm(ppoints(100), 8))
  expect_equal(modes(dist_sample(list(x)))[[1]], c(0, 8), tolerance = 0.01)
  expect_equal(modes(dist_sample(list(x)), global = TRUE), 0, tolerance = 0.01)
  mix <- dist_mixture(dist_sample(list(x)), dist_normal(20), weights = c(0.5, 0.5))
  expect_equal(modes(mix)[[1]], c(0, 8, 20), tolerance = 0.01)
  expect_equal(modes(dist_sample(list(c(2, NA), c(3, 3))), global = TRUE), c(2, 3))
  expect_error(modes(dist_sample(list(cbind(x, x)))), "multivariate `sample`")
})

test_that("Distributions without a density have unknown modes", {
  expect_warning(m <- modes(dist_studentized_range(3, 10, 1), global = TRUE), "studentized range")
  expect_identical(m, NA_real_)
})

test_that("Returned modes are the highest points", {
  x <- c(
    dist_mixture(dist_gamma(2, 1), dist_normal(6), dist_student_t(3, 12), weights = c(0.5, 0.3, 0.2)),
    dist_gh(0, 1, 0.5, 0.1), dist_gk(0, 1, 0.5, 0.1), dist_chisq(3, 2), dist_f(5, 8, 2),
    exp(dist_mixture(dist_normal(0, 0.3), dist_normal(2, 0.3), weights = c(0.5, 0.5))),
    dist_beta(3, 2), dist_poisson(3.5), dist_uniform(0, 1)
  )
  all <- modes(x)
  top <- modes(x, global = TRUE)
  for (i in seq_along(x)) {
    expect_true(top[i] %in% all[[i]])
    expect_false(is.unsorted(all[[i]]))
    if (isTRUE(is_dist_unimodal(x[i]))) expect_length(all[[i]], 1L)
    if (is_dist_discrete(x[i])) next
    s <- diff(quantile(x[i], c(0.4, 0.6))[[1]])
    near <- outer(all[[i]], c(0, -0.1, -0.01, 0.01, 0.1) * s, `+`)
    y <- matrix(density(x[i], as.vector(near), log = TRUE)[[1]], nrow = nrow(near))
    expect_true(all(y[, 1] >= y[, -1] - 1e-8))
    q <- quantile(x[i], ppoints(500))[[1]]
    expect_gte(density(x[i], top[i]), max(density(x[i], q)[[1]]) - 1e-8)
  }
})

test_that("Modes of families with only a density and quantiles", {
  registerS3method("density", "dist_modes_ext", function(x, at, ...) stats::dnorm(at, x[["m"]]), asNamespace("stats"))
  registerS3method("quantile", "dist_modes_ext", function(x, p, ...) stats::qnorm(p, x[["m"]]), asNamespace("stats"))
  x <- new_dist(m = c(1, 2), class = "dist_modes_ext")
  expect_equal(modes(x, global = TRUE), c(1, 2), tolerance = 1e-6)
  expect_equal(mode_list(x), list(1, 2), tolerance = 1e-6)
})

test_that("Formulas for modes agree with a search of the density", {
  x <- c(
    dist_normal(2, 3), dist_cauchy(1, 2), dist_laplace(1, 2), dist_logistic(1, 2),
    dist_gumbel(1, 2), dist_student_t(3, 1, 2), dist_student_t(Inf, 1, 2),
    dist_uniform(1, 4), dist_exponential(c(0.5, 2)),
    dist_gamma(c(0.5, 1, 1.01, 3), c(1, 2, 2, 5)),
    dist_beta(c(3, 0.5, 1, 1, 2, 0.5, 2), c(2, 0.4, 1, 3, 1, 2, 0.5)), dist_beta(1, 0.5),
    dist_beta(0.5, 1), dist_chisq(c(1, 2, 3, 9)), dist_f(c(1, 2, 3, 9), c(4, 5, 1, 7)),
    dist_f(9, Inf), dist_weibull(c(0.5, 1, 1.5, 4), c(1, 2, 3, 4)),
    dist_lognormal(c(0, 1), c(0.5, 2)), dist_inverse_gaussian(c(1, 10, 1e4), c(3, 1, 2)),
    dist_inverse_gaussian(Inf, 3),
    dist_gev(1, 2, c(-0.9, -0.5, 0, 1e-3, 0.5, 2)), dist_gpd(1, 2, c(-2, -1, -0.5, 0, 2))
  )
  if (requireNamespace("actuar", quietly = TRUE)) {
    x <- c(
      x, dist_pareto(2, 3), dist_burr(c(1, 2, 3), c(0.5, 1, 4), rate = 2),
      dist_inverse_gamma(c(0.5, 3), rate = c(2, 5)), dist_inverse_exponential(3)
    )
  }
  # Without the closed form
  searched <- lapply(seq_along(x), function(i) modes.dist_default(dist_elem(x, i))[[1L]])
  expect_equal(mode_list(x), searched, tolerance = 1e-5)
})

test_that("Modes where the density of dist_gev() isn't bounded or is 0", {
  # The upper limit of the support
  expect_equal(modes(dist_gev(1, 2, c(-1, -2)), global = TRUE), c(3, 2))
  expect_equal(modes(dist_gev(1, 2, -1.0001), global = TRUE), modes(dist_gev(1, 2, -0.9999), global = TRUE), tolerance = 1e-3)
})

test_that("Formulas for modes with missing and degenerate parameters", {
  expect_identical(modes(dist_normal(c(2, NA), 0), global = TRUE), c(2, NA))
  expect_identical(modes(dist_exponential(c(NA, 1)), global = TRUE), c(NA, 0))
  expect_identical(modes(dist_beta(c(NA, 1, 0.5), 0.5))[[1]], NA_real_)
  expect_identical(modes(dist_gev(1, 2, NA_real_), global = TRUE), NA_real_)
  expect_identical(modes(dist_gamma(c(NA, 3), 2), global = TRUE), c(NA, 1))
  # Some of the distributions need a search
  expect_equal(modes(dist_chisq(c(5, 3), c(0, 2)), global = TRUE)[1], 3)
  expect_equal(modes(dist_student_t(4, 1, 2, c(0, 1)), global = TRUE)[1], 1)
  # Identity transformations
  x <- dist_transformed(dist_normal(1:2), function(x) x, function(x) x)
  expect_identical(modes(x, global = TRUE), c(1, 2))
  expect_identical(modes(dist_horseshoe(1, 2), global = TRUE), 0)
})

test_that("Modes of multivariate distributions", {
  mu <- list(c(a = 1, b = 2), c(a = 3, b = 4))
  sigma <- list(diag(2), matrix(c(2, 1, 1, 2), 2))
  x <- dist_multivariate_normal(mu, sigma)
  expect_equal(modes(x), list(rbind(c(a = 1, b = 2)), rbind(c(a = 3, b = 4))))
  expect_equal(modes(x, global = TRUE), median(x))
  x <- dist_multivariate_t(3, mu, sigma)
  expect_equal(modes(x, global = TRUE), median(x))

  alpha <- c(2, 3, 5)
  x <- dist_dirichlet(list(alpha))
  m <- modes(x, global = TRUE)
  expect_equal(m, rbind((alpha - 1) / 7))
  p <- rbind(m, m + c(0.01, -0.01, 0), m + c(0, 0.01, -0.01), m + c(-0.01, 0, 0.01))
  y <- apply(p, 1, function(v) sum((alpha - 1) * log(v)))
  expect_equal(which.max(y), 1)
  expect_error(modes(dist_dirichlet(list(c(1, 2)))), "above 1")

  # Different numbers of variates
  x <- c(dist_normal(5), x, NA)
  expect_equal(modes(x, global = TRUE), list(5, m, NA_real_))
})

test_that("Modes of mixed distributions are their point masses and density peaks", {
  # However small the point mass is
  for (p in c(0.3, 0.01, 1e-6)) {
    x <- dist_inflated(dist_normal(3), p)
    expect_equal(mode_list(x), list(c(0, 3)), tolerance = 1e-6)
    expect_identical(modes(x, global = TRUE), 0)
  }
  # A density peak at the point mass
  expect_equal(mode_list(dist_inflated(dist_normal(), 0.2)), list(0))
  expect_equal(mode_list(dist_inflated(dist_beta(0.5, 0.5), 0.05, 0.5)), list(c(0, 0.5, 1)))
  expect_equal(mode_list(dist_inflated(dist_uniform(1, 2), 0.05)), list(c(0, 1.5)))

  # The largest of several point masses
  x <- dist_mixture(dist_normal(), dist_degenerate(2), dist_degenerate(5), weights = c(0.5, 0.2, 0.3))
  expect_equal(mode_list(x), list(c(0, 2, 5)))
  expect_equal(modes(x, global = TRUE), 5)
  x <- dist_cdf(list(c(0, 1, 1, 2)), list(c(0, 0.2, 0.7, 1)))
  expect_equal(modes(x, global = TRUE), 1)
})

test_that("Modes of mixed distributions with an integer component", {
  # Only the most likely integers
  x <- dist_mixture(dist_normal(-9), dist_poisson(3.5), weights = c(0.9, 0.1))
  expect_equal(mode_list(x), list(c(-9, 3)))
  expect_equal(modes(x, global = TRUE), 3)
  # Point masses at the same value are combined
  x <- dist_mixture(
    dist_inflated(dist_normal(-9), 0.2, 6), dist_poisson(3.5), weights = c(0.5, 0.5)
  )
  expect_equal(mode_list(x), list(c(-9, 3, 6)))
  expect_equal(modes(x, global = TRUE), 6)
})

test_that("Modes of transformed, truncated and summed mixed distributions", {
  z <- dist_inflated(dist_normal(3), 0.3)
  expect_equal(mode_list(exp(z)), list(c(1, exp(2))), tolerance = 1e-6)
  expect_equal(modes(exp(z), global = TRUE), 1)
  expect_equal(mode_list(2 * z + 1), list(c(1, 7)), tolerance = 1e-6)
  expect_equal(mode_list(dist_truncated(z, -1, 2)), list(c(0, 2)))
  x <- dist_transformed(dist_normal(2), function(x) pmax(x, 0))
  expect_equal(mode_list(x), list(c(0, 2)), tolerance = 1e-6)

  # 0.09 at 0, and a density of 0.42 * dnorm(x, 3, 1) + 0.49 * dnorm(x, 6, sqrt(2))
  d <- function(x) 0.42 * dnorm(x, 3) + 0.49 * dnorm(x, 6, sqrt(2))
  peaks <- vapply(list(c(2, 4), c(5, 7)), function(r) optimize(d, r, maximum = TRUE)$maximum, 1)
  expect_equal(mode_list(z + z), list(c(0, peaks)), tolerance = 1e-3)
  expect_equal(modes(z + z, global = TRUE), 0)
})

test_that("Draws of a sample aren't point masses in modes()", {
  s <- dist_sample(list(qnorm(ppoints(200))))
  x <- dist_mixture(s, dist_poisson(8.5), weights = c(0.5, 0.5))
  expect_equal(mode_list(x), list(c(0, 8)), tolerance = 0.01)
  x <- dist_mixture(s, dist_inflated(dist_normal(20), 0.1, 9), weights = c(0.5, 0.5))
  expect_equal(mode_list(x), list(c(0, 9, 20)), tolerance = 0.01)
  expect_equal(modes(x, global = TRUE), 9)
})

test_that("Modes with point masses that can't be found", {
  # Too many to separate
  x <- dist_mixture(0.1 * dist_poisson(1e10), dist_normal(), weights = c(0.5, 0.5))
  expect_warning(m <- modes(x, global = TRUE), "Cannot find all point masses")
  expect_identical(m, NA_real_)
})

test_that("Modes of dist_tweedie() include its point mass", {
  skip_if_not_installed("tweedieDistr")
  x <- dist_tweedie(5, 1, 1.5)
  m <- modes(x)[[1]]
  expect_identical(m[1], 0)
  y <- function(at) density(x, at)[[1]]
  expect_equal(m[2], optimize(y, c(1, 5), maximum = TRUE)$maximum, tolerance = 1e-3)
  expect_identical(modes(x, global = TRUE), 0)
})
