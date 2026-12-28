test_that("Logarithmic distribution", {
  dist <- dist_logarithmic(0.66)

  expect_equal(format(dist), "Logarithmic(0.66)")

  # Require package installed
  skip_if_not_installed("actuar", "2.0.0")

  # quantiles
  expect_equal(quantile(dist, 0.5), actuar::qlogarithmic(0.5, 0.66))
  expect_equal(quantile(dist, 0.99), actuar::qlogarithmic(0.99, 0.66))

  # pdf
  expect_equal(density(dist, 1), actuar::dlogarithmic(1, 0.66))
  expect_equal(density(dist, 9), actuar::dlogarithmic(9, 0.66))

  # cdf
  expect_equal(cdf(dist, 3), actuar::plogarithmic(3, 0.66))
  expect_equal(cdf(dist, 12), actuar::plogarithmic(12, 0.66))

  # F(Finv(a)) ~= a
  expect_equal(cdf(dist, quantile(dist, 0.9963064)), 0.9963064, tolerance = 1e-3)

  # stats
  expect_equal(mean(dist), -1/log(1-0.66)*(0.66/(1-0.66)))
  expect_equal(variance(dist), -(0.66^2 + 0.66*log(1-0.66))/((1-0.66)^2*log(1-0.66)^2))
})

test_that("Logarithmic methods are vectorised over distributions", {
  x <- dist_logarithmic(c(0, 0.5, 0.8))
  n <- length(x)

  expect_length(support(x), n)
  expect_length(mean(x), n)
  expect_length(hdr(x), n)
  expect_length(density(x, 1, log = TRUE), n)
  expect_length(cdf(x, 2, log = TRUE), n)

  # per-element closed flags
  expect_equal(vec_proxy(support(x))$lim[[1]], c(1, 1))
  expect_equal(vec_proxy(support(x))$closed[[1]], c(TRUE, TRUE))
  expect_equal(vec_proxy(support(x))$closed[[2]], c(TRUE, FALSE))

  # density, cdf and quantile pair with the distributions
  expect_equal(density(x, 2), vapply(seq_len(n), function(i) density(x[i], 2), numeric(1L)))
  expect_equal(cdf(x, 2), vapply(seq_len(n), function(i) cdf(x[i], 2), numeric(1L)))
  expect_equal(quantile(x, 0.3), vapply(seq_len(n), function(i) quantile(x[i], 0.3), numeric(1L)))

  # generate() returns one draw vector per distribution
  set.seed(1)
  g <- generate(x, list(c(2L, 0L, 5L)))
  expect_length(g, n)
  expect_equal(lengths(g), c(2L, 0L, 5L))
})

test_that("Logarithmic upper tails are precise, and always return (#175)", {
  skip_if_not_installed("actuar", "2.0.0")
  p <- c(0.33, 0.95, 0.99)
  x <- dist_logarithmic(p)

  # P(X > k) from the sum of the masses beyond k, for k = 0, 1, ...
  tails <- lapply(p, function(p) rev(cumsum(rev(actuar::dlogarithmic(1:1e4, p)))))
  for (k in c(1, 30, 300)) {
    expect_equal(
      cdf(x, k, tail = "upper") / vapply(tails, `[`, numeric(1L), k + 1),
      rep(1, 3), tolerance = 1e-10
    )
  }
  # `actuar::qlogarithmic()` doesn't return for most of these
  for (prob in c(1e-8, 1e-10, 1e-15, 1e-30)) {
    expect_equal(
      quantile(x, prob, tail = "upper"),
      vapply(tails, function(s) which(s <= prob)[1] - 1, numeric(1L))
    )
  }
  expect_equal(quantile(x, 1 - 2^-50), quantile(x, 2^-50, tail = "upper"))
  expect_equal(
    unlist(quantile(x[2], c(0, 0.5, 1e-15, 1), tail = "upper")),
    c(Inf, 3, quantile(x[2], 1e-15, tail = "upper"), 1)
  )
  expect_equal(cdf(dist_logarithmic(0), 1, tail = "upper"), 0)
})
