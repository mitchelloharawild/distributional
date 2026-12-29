test_that("is_distribution", {
  expect_false(is_distribution(iris))
  expect_true(is_distribution(dist_normal()))
  expect_false(is_distribution(NULL))
  expect_false(is_distribution(0))

  df <- data.frame(a = 1:10, b = dist_poisson(1:10), c = dist_normal(1:10))
  expect_true(all(sapply(df, is_distribution) == c(FALSE, TRUE, TRUE)))
})

test_that("variance() works correctly on vectors/matrices of different dimension", {
  x = 1:8

  expect_equal(variance(x), 6)
  expect_equal(variance(matrix(x, nrow = 2)), rep(0.5, 4))
})

test_that("variance() throws an error on non-numeric objects", {
  expect_error(variance("foo"))
})

test_that("parameters() returns distribution-valued parameters unmodified by default", {
  dist <- dist_inflated(dist_negative_binomial(10, 0.6), prob = 0.5)
  p <- parameters(dist)

  expect_identical(names(p), c("dist", "x", "p"))
  expect_true(is_distribution(p$dist))
  expect_equal(p$x, 0)
  expect_equal(p$p, 0.5)
})

test_that("parameters() keeps the parameter names of named variates", {
  dist <- dist_poisson(1:2)
  variates(dist) <- "y"
  expect_identical(names(parameters(dist)), "l")

  dist <- dist_multivariate_normal(list(c(0, 0)), diag(2))
  variates(dist) <- c("a", "b")
  expect_identical(names(parameters(dist)), c("mu", "sigma"))
})

test_that("parameters() of mixed families is a data frame", {
  dist <- c(dist_normal(1, 2), dist_student_t(3), dist_poisson(4))
  p <- parameters(dist)

  expect_s3_class(p, "data.frame")
  expect_equal(p$mu, c(1, 0, NA))
  expect_equal(p$df, c(NA, 3, NA))
  expect_equal(p$l, c(NA, NA, 4))
})

test_that("parameters(recursive = TRUE) expands distribution-valued parameters", {
  dist <- dist_inflated(dist_negative_binomial(10, 0.6), prob = 0.5)
  p <- parameters(dist, recursive = TRUE)

  expect_identical(names(p), c("dist.n", "dist.p", "x", "p"))
  expect_false(any(vapply(p, is_distribution, logical(1L))))
  expect_equal(p$dist.n, 10)
  expect_equal(p$dist.p, 0.6)
  expect_equal(p$x, 0)
  expect_equal(p$p, 0.5)

  # Non-recursive columns are unaffected
  dist2 <- c(dist_normal(1:2), dist_poisson(3))
  expect_identical(parameters(dist2, recursive = TRUE), parameters(dist2))
})

test_that("parameters(recursive = TRUE) fully expands multiple levels of nesting", {
  base <- dist_negative_binomial(10, 0.6)
  shifted <- dist_transformed(base, function(x) x + 1, function(x) x - 1)
  dist <- dist_inflated(shifted, prob = 0.5, x = 0)

  p <- parameters(dist, recursive = TRUE)

  expect_false(any(vapply(p, is_distribution, logical(1L))))
  expect_true(all(!vapply(p, is.data.frame, logical(1L))))
  expect_identical(
    names(p),
    c("dist.dist.n", "dist.dist.p", "dist.transform", "dist.inverse", "x", "p")
  )
  expect_equal(p$dist.dist.n, 10)
  expect_equal(p$dist.dist.p, 0.6)
})

test_that("parameters(recursive = TRUE) works with vectorised distributions", {
  dist <- dist_inflated(
    dist_negative_binomial(c(10, 20), c(0.6, 0.4)),
    prob = 0.5
  )
  p <- parameters(dist, recursive = TRUE)

  expect_identical(names(p), c("dist.n", "dist.p", "x", "p"))
  expect_equal(p$dist.n, c(10, 20))
  expect_equal(p$dist.p, c(0.6, 0.4))
  expect_equal(nrow(p), 2L)
})

test_that("parameters(recursive = TRUE) handles multiple distribution-valued parameters", {
  # A distribution with two distribution-valued parameters either side of a
  # plain one, to check that expanding the first doesn't misplace the
  # second (or the plain parameter between them).
  dist <- new_dist(
    a = dist_negative_binomial(10, 0.6),
    mid = 99,
    b = dist_poisson(3),
    class = "dist_test_two_nested"
  )
  p <- parameters(dist, recursive = TRUE)

  expect_identical(names(p), c("a.n", "a.p", "mid", "b.l"))
  expect_equal(p$a.n, 10)
  expect_equal(p$a.p, 0.6)
  expect_equal(p$mid, 99)
  expect_equal(p$b.l, 3)
})

test_that("family() returns the outer family name by default", {
  dist <- c(dist_normal(1:2), dist_poisson(3))
  expect_identical(family(dist), c("normal", "normal", "poisson"))

  mix <- dist_mixture(dist_normal(0, 1), dist_normal(5, 2), weights = c(0.3, 0.7))
  expect_identical(family(mix), "mixture")
})

test_that("family(recursive = TRUE) leaves simple distributions as scalars", {
  dist <- c(dist_normal(1:2), dist_poisson(3))
  expect_identical(family(dist, recursive = TRUE), list("normal", "normal", "poisson"))
})

test_that("family(recursive = TRUE) expands a single embedded distribution", {
  dist <- dist_inflated(dist_negative_binomial(10, 0.6), prob = 0.5)
  fam <- family(dist, recursive = TRUE)

  expect_identical(fam, list(list(family = "inflated", dist = "negbin")))
})

test_that("family(recursive = TRUE) expands a list of embedded distributions", {
  mix <- dist_mixture(dist_normal(0, 1), dist_normal(5, 2), weights = c(0.3, 0.7))
  fam <- family(mix, recursive = TRUE)

  expect_identical(
    fam,
    list(list(family = "mixture", dist = list("normal", "normal")))
  )
})

test_that("family(recursive = TRUE) fully expands multiple levels of nesting", {
  base <- dist_negative_binomial(10, 0.6)
  shifted <- dist_transformed(base, function(x) x + 1, function(x) x - 1)
  dist <- dist_inflated(shifted, prob = 0.5, x = 0)

  fam <- family(dist, recursive = TRUE)

  expect_identical(
    fam,
    list(list(
      family = "inflated",
      dist = list(family = "transformed", dist = "negbin")
    ))
  )
})

test_that("family(recursive = TRUE) works with vectorised and mixed distributions", {
  mix <- dist_mixture(dist_normal(0, 1), dist_normal(5, 2), weights = c(0.3, 0.7))
  dist <- c(mix, dist_poisson(3))

  fam <- family(dist, recursive = TRUE)

  expect_length(fam, 2L)
  expect_identical(fam[[1]], list(family = "mixture", dist = list("normal", "normal")))
  expect_identical(fam[[2]], "poisson")
})

test_that("family(recursive = TRUE) handles multiple distribution-valued fields", {
  dist <- new_dist(
    a = dist_negative_binomial(10, 0.6),
    mid = 99,
    b = dist_poisson(3),
    class = "dist_test_two_nested"
  )
  fam <- family(dist, recursive = TRUE)

  expect_identical(fam, list(list(family = "test_two_nested", a = "negbin", b = "poisson")))
})

test_that("pillar_shaft() min_width is not inflated by padded parameters", {
  dist <- c(dist_normal(200.123456, 12.3456), dist_gamma(1.2345, 3.21))
  shaft <- pillar::pillar_shaft(dist)

  expect_lte(attr(shaft, "min_width"), attr(shaft, "width"))
  expect_false(any(grepl("  ", shaft$dist_min)))

  out <- format(pillar::pillar(dist, "d"), width = 15)
  expect_true(any(grepl("<dist>", out, fixed = TRUE)))
  expect_true(any(grepl("N(200, 152)", out, fixed = TRUE)))
})

test_that("dist_paired() pairs its argument with the distributions", {
  dist <- c(dist_normal(0, 1), dist_poisson(3), dist_normal(1, 2))
  expect_equal(dist_paired(cdf, dist, q = c(0, 2, 3)), c(0.5, ppois(2, 3), pnorm(3, 1, 2)))
  # Mapped by cdf(), but paired by dist_paired()
  expect_length(cdf(dist, c(0, 2, 3)), 3)
  expect_equal(dist_paired(cdf, dist, q = 1), c(pnorm(1), ppois(1, 3), pnorm(1, 1, 2)))
  expect_equal(
    dist_paired(quantile, dist, p = 0.5, tail = "upper"),
    c(0, qpois(0.5, 3, lower.tail = FALSE), 1)
  )
})

test_that("c() casts non-distribution inputs", {
  x <- c(dist_normal(), NA, 1)
  expect_equal(mean(x), c(0, NA, 1))
  expect_equal(density(x, 1), c(dnorm(1), NA, 1))
})

test_that("likelihood() pairs samples with distributions by position", {
  x <- c(dist_normal(), dist_poisson(2))
  expect_equal(likelihood(x, list(1, 2)), c(dnorm(1), dpois(2, 2)))
  expect_equal(likelihood(x, list(c(1, 2))), c(dnorm(1) * dnorm(2), dpois(1, 2) * dpois(2, 2)))
  expect_equal(likelihood(x, list(1, 2), log = TRUE), c(dnorm(1, log = TRUE), dpois(2, 2, log = TRUE)))
  expect_error(likelihood(x, list(1, 2, 3)), "recycle")
})

test_that("integer probabilities and interval sizes are accepted", {
  expect_equal(quantile(dist_normal(), 1L), Inf)
  expect_equal(hilo(dist_normal(), 95L), hilo(dist_normal(), 95))
})

test_that("empty and missing distributions give results of the usual type", {
  x <- c(dist_normal(), dist_poisson(2))
  for (d in list(x[0], x[c(NA, NA)])) {
    n <- length(d)
    expect_identical(density(d, 1), rep(NA_real_, n))
    expect_identical(cdf(d, 1), rep(NA_real_, n))
    expect_identical(quantile(d, 0.5), rep(NA_real_, n))
    expect_identical(mean(d), rep(NA_real_, n))
    expect_identical(is_dist_symmetric(d), rep(NA, n))
    expect_identical(format(d), rep(NA_character_, n))
    expect_identical(likelihood(d, list(1)), rep(NA_real_, n))
    expect_identical(generate(d, 1), vector("list", n))
    expect_identical(covariance(d), vector("list", n))
    expect_s3_class(hilo(d), "hilo")
    expect_s3_class(support(d), "support_region")
    expect_type(density(d, 1:2), "list")
  }
  expect_identical(density(x[0], list(a = 1)), data.frame(a = double()))
})

test_that("same-family slots are merged, even when not adjacent", {
  parts <- lapply(1:20, function(i) if (i %% 2) dist_normal(i) else dist_poisson(i))
  x <- do.call(c, parts)
  expect_length(x@x, 2L)
  expect_length(x, 20L)
  expect_equal(family(x), rep(c("normal", "poisson"), 10))
  expect_equal(mean(x), as.numeric(1:20))
  expect_equal(density(x, 2)[[1]], dist_density_ref <- stats::dnorm(2, 1, 1))
  expect_equal(format(x[1:4]), c("N(1, 1)", "Pois(2)", "N(3, 1)", "Pois(4)"))

  # Missing indices stay missing, and reordering is kept
  y <- c(dist_normal(1:2)[c(2, NA)], dist_poisson(3), dist_normal(4))
  expect_length(y@x, 2L)
  expect_equal(format(y), c("N(2, 1)", NA, "Pois(3)", "N(4, 1)"))
  expect_equal(is.na(y), c(FALSE, TRUE, FALSE, FALSE))

  # Variate names don't keep records of a family apart
  a <- dist_multivariate_normal(mu = list(c(1, 2)), sigma = list(diag(2)))
  b <- a
  variates(b) <- c("p", "q")
  z <- c(a, dist_normal(0), b, a)
  expect_length(z@x, 2L)
  expect_equal(family(z), c("mvnorm", "normal", "mvnorm", "mvnorm"))
  expect_identical(variates(z), c("p", "q"))

  # Names of the inputs aren't carried into the merged records
  m <- function(a) dist_mixture(dist_normal(a), dist_normal(a + 1), weights = c(0.5, 0.5))
  nm <- c(first = m(0), second = m(10))
  expect_equal(mean(nm), c(0.5, 10.5))
})

test_that("slots with array fields of different shapes are kept apart", {
  a <- new_dist(mu = matrix(c(1, 2), 1), class = "dist_test")
  b <- new_dist(mu = matrix(c(1, 2, 3), 1), class = "dist_test")
  x <- c(a, b, a, b)
  expect_length(x, 4L)
  expect_length(x@x, 2L)
  expect_identical(dim(vctrs::field(x@x[[1L]], "mu")), c(2L, 2L))
  expect_identical(dim(vctrs::field(x@x[[2L]], "mu")), c(2L, 3L))
  expect_identical(vctrs::field(x[3]@x[[1L]], "mu"), matrix(c(1, 2), 1))
  expect_identical(vctrs::field(x[4]@x[[1L]], "mu"), matrix(c(1, 2, 3), 1))
})

test_that("all.equal() compares distributions by family and parameters", {
  x <- c(dist_normal(1:2), dist_poisson(3))
  expect_true(all.equal(x, c(dist_normal(1:2), dist_poisson(3))))
  expect_match(all.equal(x, c(dist_normal(1:2), dist_poisson(4))), "Element 3: Component .l.")
  expect_match(all.equal(x, c(dist_normal(1:2), dist_gamma(3, 1))), "Element 3: family classes differ")
  expect_match(all.equal(dist_normal(1:3), c(dist_normal(1), dist_normal(5), dist_normal(3))), "Element 2:")
  expect_match(all.equal(x, x[1:2]), "Lengths")
  expect_true(all.equal(dist_normal(1:2)[2:1], dist_normal(2:1)))
})

test_that("as.character() formats distributions", {
  x <- c(dist_normal(1, 2), dist_poisson(3))
  expect_equal(as.character(x), format(x))
  expect_type(as.character(x), "character")
})

test_that("Summary functions other than sum() are not supported", {
  x <- dist_normal(1:3)
  expect_error(min(x), "not supported")
  expect_error(max(x), "not supported")
  expect_error(range(x), "not supported")
  expect_error(prod(x), "not supported")
  expect_equal(format(sum(x)), "N(6, 3)")
})

test_that("a missing operand gives a missing result in either order", {
  x <- dist_normal(1:2)
  m <- dist_missing(2)
  for (op in c("+", "-", "*", "/")) {
    f <- match.fun(op)
    expect_equal(is.na(f(x, m)), c(TRUE, TRUE))
    expect_equal(is.na(f(m, x)), c(TRUE, TRUE))
  }
  expect_equal(is.na(dist_normal(1) + dist_missing(2)), c(TRUE, TRUE))
  expect_equal(is.na(exp(x) + m), c(TRUE, TRUE))
})

test_that("variates() of distributions from mixed families", {
  x <- c(a = dist_normal(1:2), b = dist_student_t(5), c = dist_normal(3))
  x <- c(x, NA, dist_missing(1))
  expect_null(variates(x))

  y <- x
  variates(y) <- "value"
  expect_identical(variates(y), "value")
  expect_identical(variates(y[2:3]), "value")
  expect_identical(format(y), format(x))
  expect_identical(mean(y), mean(x))
  expect_identical(is.na(y), is.na(x))

  variates(y) <- NULL
  expect_null(variates(y))
  expect_equal(y, x)

  # Differently named distributions can't be combined
  a <- dist_normal(1)
  b <- dist_normal(2)
  variates(a) <- "a"
  variates(b) <- "b"
  expect_error(c(b, dist_poisson(3), a), "different variate names")
})

test_that("variate names of mixed families name multivariate results", {
  x <- c(
    dist_multivariate_normal(list(c(1, 2)), list(diag(2))),
    dist_multinomial(4, list(c(0.5, 0.5)))
  )
  variates(x) <- c("a", "b")
  expect_identical(variates(x), c("a", "b"))
  expect_identical(colnames(mean(x)), c("a", "b"))
})

test_that("c() keeps the names of distributions", {
  x <- dist_normal(1:2)
  names(x) <- c("a", "b")
  expect_named(c(x, dist_normal(3)), c("a", "b", ""))
  expect_named(c(x[1], x[2]), c("a", "b"))
  expect_named(c(u = dist_normal(1), v = dist_normal(2)), c("u", "v"))
})

test_that("is_dist_symmetric()", {
  norm <- dist_normal(c(0, -3), 1)
  symmetric <- c(
    norm, dist_student_t(4), dist_uniform(0, 1), dist_beta(2, 2), dist_binomial(5, 0.5),
    2 * dist_logistic(1, 2) + 1, dist_transformed(norm[1], identity, identity),
    dist_truncated(norm[1], -1, 1), dist_sample(list(c(1, 2, 3))),
    dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.5, 0.5)),
    dist_mixture(dist_uniform(0, 1), dist_uniform(2, 3), weights = c(0.5, 0.5))
  )
  expect_identical(is_dist_symmetric(symmetric), rep(TRUE, length(symmetric)))

  asymmetric <- c(
    dist_student_t(4, ncp = 2), dist_gamma(2, 1), dist_beta(2, 5), dist_poisson(3), dist_poisson(100),
    dist_bernoulli(0.499), dist_truncated(norm[1], -1, 2), exp(norm[1]),
    # This has a skewness of 0
    dist_weibull(3.6023494257197, 1),
    dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.3, 0.7))
  )
  expect_identical(is_dist_symmetric(asymmetric), rep(FALSE, length(asymmetric)))

  unknown <- c(dist_multivariate_normal(list(c(0, 0)), list(diag(2))), dist_categorical(list(c(0.5, 0.5)), list(c("a", "b"))))
  expect_identical(is_dist_symmetric(unknown[1]), NA)
  expect_identical(is_dist_symmetric(unknown[2]), NA)
  lifecycle::expect_deprecated(expect_true(has_symmetry(norm[1])))
})

test_that("is_dist_unimodal()", {
  expect_identical(is_dist_unimodal(dist_beta(c(2, 0.5, 0.5), c(5, 0.5, 3))), c(TRUE, FALSE, TRUE))
  expect_identical(is_dist_unimodal(dist_chisq(3, c(0, 2))), c(TRUE, NA))
  expect_identical(is_dist_unimodal(c(dist_f(2, 4), dist_f(2, 4, 1))), c(TRUE, NA))
  mix <- dist_mixture(dist_normal(-3), dist_normal(3), weights = c(0.5, 0.5))
  expect_identical(is_dist_unimodal(c(mix, dist_truncated(mix, 0, 1), dist_missing(1))), c(NA, NA, NA))
  expect_identical(
    is_dist_unimodal(c(dist_truncated(dist_normal(), 0, 1), dist_transformed(dist_normal(), identity, identity), exp(dist_gamma(2, 1)))),
    c(TRUE, TRUE, NA)
  )

  # The density or mass of these never increases after it has decreased
  p <- stats::ppoints(500)
  for (d in list(
    dist_normal(), dist_student_t(4, ncp = 2), dist_cauchy(0, 1), dist_logistic(0, 1), dist_laplace(0, 1),
    dist_uniform(0, 1), dist_exponential(1), dist_gamma(0.5, 1), dist_gamma(5, 1), dist_inverse_gamma(3, 2),
    dist_inverse_exponential(2), dist_inverse_gaussian(2, 3), dist_lognormal(0, 2), dist_weibull(0.7, 2),
    dist_weibull(20, 1), dist_pareto(3, 2), dist_burr(2, 3, 1), dist_burr(0.5, 0.5, 1), dist_gumbel(0, 1),
    dist_gev(0, 1, c(-1.5, 0.3)), dist_gpd(0, 1, c(-1.5, -1, 0.2)), dist_beta(0.5, 3), dist_chisq(1),
    dist_f(5, 9), dist_poisson(3.5), dist_binomial(10, 0.3), dist_geometric(0.2), dist_negative_binomial(3, 0.4),
    dist_hypergeometric(10, 20, 8), dist_logarithmic(0.7), dist_bernoulli(0.3), dist_poisson_inverse_gaussian(3, 0.5)
  )) {
    expect_identical(is_dist_unimodal(d), rep(TRUE, length(d)))
    for (i in seq_along(d)) {
      x <- unique(as.double(quantile(d[i], p)[[1]]))
      y <- diff(density(d[i], x, log = TRUE)[[1]])
      y <- sign(y[abs(y) > 1e-9])
      expect_true(all(diff(y) <= 0), label = format(d[i]))
    }
  }
})

test_that("is_dist_discrete(), is_dist_continuous() and is_dist_degenerate()", {
  expect_type_of <- function(x, discrete, continuous, degenerate = FALSE) {
    for (i in seq_along(x)) {
      expect_identical(is_dist_discrete(x[i]), discrete, label = paste("discrete", format(x[i])))
      expect_identical(is_dist_continuous(x[i]), continuous, label = paste("continuous", format(x[i])))
      expect_identical(is_dist_degenerate(x[i]), degenerate, label = paste("degenerate", format(x[i])))
    }
    expect_identical(is_dist_discrete(x), rep(discrete, length(x)))
  }
  norm <- dist_normal()
  pois <- dist_poisson(3)
  mix <- function(...) dist_mixture(..., weights = c(0.5, 0.5))
  zero <- dist_inflated(norm, 0.2)

  expect_type_of(c(
    norm, dist_gamma(2, 1), dist_uniform(0, 1), dist_wrap("norm"), 2 * norm + 1, norm^2, exp(norm),
    dist_transformed(norm, identity, identity), dist_truncated(norm, 0, 1), mix(norm, dist_gamma(2, 1)),
    dist_inflated(norm, 0), dist_convolved(dist_gamma(2, 1), pois), 1e6 + norm, dist_cauchy(0, 1)^3,
    dist_cdf(list(1:3), list(c(0, 0.5, 1))), dist_quantile(list(1:3), list(c(0, 0.5, 1)))
  ), FALSE, TRUE)
  expect_type_of(c(
    pois, dist_binomial(5, 0.3), dist_bernoulli(0.3), dist_wrap("pois", lambda = 3), 0.1 * pois, exp(pois),
    dist_truncated(pois, 1, 4), mix(pois, dist_geometric(0.2)), mix(dist_degenerate(1.5), dist_degenerate(2)),
    dist_inflated(pois, 0.2), dist_convolved(pois, dist_binomial(5, 0.3)), floor(norm), sign(norm),
    dist_sample(list(1:3))
  ), TRUE, FALSE)
  # Neither, from having both a density and point masses
  expect_type_of(c(
    zero, mix(norm, pois), dist_transformed(norm, function(x) pmax(x, 0)),
    dist_transformed(norm, function(x) pmin(x, 2.5)), dist_transformed(norm, function(x) pmax(x, 2.5)), dist_tweedie(1, 1, 1.5), dist_convolved(zero, zero)
  ), FALSE, FALSE)
  expect_identical(is_dist_continuous(exp(zero)), FALSE)
  expect_identical(is_dist_discrete(exp(zero)), NA)
  expect_type_of(c(
    dist_degenerate(1.5), dist_normal(2, 0), dist_wrap("lnorm", 1, 0), dist_sample(list(c(2.5, 2.5))),
    mix(dist_degenerate(1), dist_degenerate(1)), dist_inflated(norm, 1), dist_bernoulli(1), dist_degenerate(1.5) + 1
  ), TRUE, FALSE, TRUE)

  # Numeric samples could be from either
  expect_type_of(dist_sample(list(c(1.5, 2, 3))), NA, NA)
  # Not numeric
  letter <- dist_categorical(list(c(0.5, 0.5), c(0, 1)), list(c("a", "b")))
  expect_identical(is_dist_discrete(letter), c(TRUE, TRUE))
  expect_identical(is_dist_degenerate(letter), c(FALSE, TRUE))
  expect_identical(is_dist_discrete(dist_missing(2)), c(NA, NA))
  expect_identical(is_dist_continuous(dist_normal(NA, 1)), NA)

  # Vectors of families, and components with no weight
  x <- c(norm, pois, zero, NA, dist_normal(1, 0))
  expect_identical(is_dist_discrete(x), c(FALSE, TRUE, FALSE, NA, TRUE))
  expect_identical(is_dist_continuous(x), c(TRUE, FALSE, FALSE, NA, FALSE))
  expect_identical(is_dist_discrete(dist_mixture(norm, pois, weights = c(0, 1))), TRUE)
})

test_that("is_dist_multivariate()", {
  mvn <- dist_multivariate_normal(list(c(0, 0)), list(diag(2)))
  mult <- dist_multinomial(size = 4, prob = list(c(0.3, 0.5, 0.2)))
  x <- c(mvn, dist_normal(), mult, NA, dist_dirichlet(list(c(1, 2, 3))), dist_degenerate(rbind(1:2)))
  expect_identical(is_dist_multivariate(x), c(TRUE, FALSE, TRUE, NA, TRUE, TRUE))
  expect_identical(is_dist_discrete(x), c(FALSE, FALSE, TRUE, NA, FALSE, TRUE))
  expect_identical(is_dist_continuous(x), c(TRUE, TRUE, FALSE, NA, TRUE, FALSE))
  expect_identical(is_dist_degenerate(x[c(1, 6)]), c(FALSE, TRUE))
  expect_identical(is_dist_multivariate(x[0]), logical())
})

test_that("Distributions can't be used as an index", {
  x <- dist_normal(1:3)
  event <- x < 2

  expect_error(x[event], "Can't index with a distribution")
  expect_error(x[[event[1]]], "Can't index with a distribution")
  expect_error(x[event] <- dist_normal(9), "Can't index with a distribution")
  expect_error(x[[event[1]]] <- dist_normal(9), "Can't index with a distribution")
  expect_error(pmax(x, 2), "Can't index with a distribution")
  expect_error(pmin(2, x), "Can't index with a distribution")
  expect_error(pmax(x, rev(x)), "Can't index with a distribution")

  # Other indices still work
  expect_equal(x[], x)
  expect_equal(x[-1], dist_normal(2:3))
  expect_equal(x[[2]], dist_normal(2))
  x[[2]] <- dist_normal(9)
  expect_equal(x, dist_normal(c(1, 9, 3)))
})

test_that("pmax() and pmin() as transformations", {
  x <- dist_transformed(dist_normal(1, 1), function(x) pmax(x, 0))
  expect_equal(cdf(x, c(-1, 0, 1))[[1]], c(0, pnorm(c(0, 1), 1)))
  expect_equal(mean(x), pnorm(1) + dnorm(1))
  y <- dist_transformed(dist_poisson(3), function(x) pmin(x, 2))
  expect_equal(cdf(y, 0:2)[[1]], c(ppois(0:1, 3), 1))
})
