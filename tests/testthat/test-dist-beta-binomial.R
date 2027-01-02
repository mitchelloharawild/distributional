test_that("Beta-Binomial distribution", {
  dist <- dist_beta_binomial(10, 2, 3)

  # display
  expect_equal(format(dist), "BetaBin(10, 2, 3)")
  expect_equal(format(support(dist)), "{0,1,...,10}")

  # errors
  expect_error(dist_beta_binomial(-1, 1, 1), "negative")
  expect_error(dist_beta_binomial(1, 0, 1), "positive")
  expect_error(dist_beta_binomial(1, 1, 0), "positive")

  # Reference values from gamlss.dist and extraDistr
  expect_equal(density(dist, c(0, 4, 8))[[1]], c(0.06593407, 0.1398601, 0.05394605), tolerance = 1e-6)
  expect_equal(cdf(dist, c(0, 4, 8))[[1]], c(0.06593407, 0.5944056, 0.9590410), tolerance = 1e-6)
  expect_equal(density(dist, 4, log = TRUE), log(density(dist, 4)))
  expect_equal(density(dist, c(-1, 11))[[1]], c(0, 0))
  expect_equal(is_dist_symmetric(dist_beta_binomial(5, 2, 2:3)), c(TRUE, FALSE))
})

test_that("Beta-Binomial moments match its probability masses", {
  for (par in list(c(10, 2, 3), c(3, 0.5, 0.2), c(50, 20, 1), c(1, 1, 2))) {
    d <- dist_beta_binomial(par[1], par[2], par[3])
    k <- 0:par[1]
    p <- density(d, k)[[1]]
    mu <- sum(k * p)
    s <- sqrt(sum((k - mu)^2 * p))
    expect_equal(sum(p), 1)
    expect_equal(mean(d), mu)
    expect_equal(variance(d), s^2)
    expect_equal(skewness(d), sum(((k - mu) / s)^3 * p))
    expect_equal(kurtosis(d), sum(((k - mu) / s)^4 * p) - 3)
  }
})

test_that("Beta-Binomial cdf() and quantile()", {
  d <- dist_beta_binomial(10, 2, 3)
  k <- 0:10
  p <- density(d, k)[[1]]
  expect_equal(cdf(d, k)[[1]], cumsum(p))
  expect_equal(cdf(d, c(-Inf, -1, 3.5, 10, 11, Inf))[[1]], c(0, 0, sum(p[1:4]), 1, 1, 1))
  expect_equal(cdf(d, k, tail = "upper")[[1]], 1 - cumsum(p))
  expect_equal(cdf(d, c(-1, 11), tail = "upper")[[1]], c(1, 0))
  expect_identical(quantile(d, cdf(d, k)[[1]])[[1]], k)
  expect_identical(quantile(d, cdf(d, k, tail = "upper")[[1]], tail = "upper")[[1]], k)
  expect_identical(quantile(d, c(0, 1e-9, 1, NA, 2))[[1]], c(0L, 0L, 10L, NA, NA))

  # Small upper tail probabilities keep their precision
  d <- dist_beta_binomial(100, 1, 200)
  expect_equal(cdf(d, 98, tail = "upper"), sum(density(d, 99:100)[[1]]), tolerance = 1e-12)
})

test_that("Beta-Binomial limits", {
  # Uniform when both shapes are 1
  expect_equal(density(dist_beta_binomial(4, 1, 1), 0:4)[[1]], rep(0.2, 5))
  # Binomial for large shapes, without losing precision
  bb <- dist_beta_binomial(20, 0.3 * 1e14, 0.7 * 1e14)
  expect_equal(density(bb, 0:20)[[1]], dbinom(0:20, 20, 0.3), tolerance = 1e-10)
  # No trials
  d <- dist_beta_binomial(0, 1, 2)
  expect_equal(c(density(d, 0), cdf(d, 0), quantile(d, 0.5), mean(d), variance(d)), c(1, 1, 0, 0, 0))
  # Missing parameters
  d <- dist_beta_binomial(5, c(1, NA), 1)
  expect_equal(is.na(cdf(d, 2)), c(FALSE, TRUE))
  expect_equal(is.na(quantile(d, 0.2)), c(FALSE, TRUE))
})

test_that("Beta-Binomial methods are vectorised over distributions", {
  x <- dist_beta_binomial(c(5, 10, 20), c(1, 2, 3), c(3, 2, 1))
  n <- length(x)

  expect_length(support(x), n)
  expect_length(skewness(x), n)
  expect_length(kurtosis(x), n)
  expect_length(hdr(x), n)
  expect_equal(density(x, 2), vapply(seq_len(n), function(i) density(x[i], 2), numeric(1L)))
  expect_equal(cdf(x, 2), vapply(seq_len(n), function(i) cdf(x[i], 2), numeric(1L)))
  expect_equal(quantile(x, 0.3), vapply(seq_len(n), function(i) as.numeric(quantile(x[i], 0.3)), numeric(1L)))

  # generate() returns one draw vector per distribution
  set.seed(1)
  expect_equal(lengths(generate(x, list(c(2L, 0L, 5L)))), c(2L, 0L, 5L))
  draws <- generate(x, 1e5)
  expect_equal(vapply(draws, mean, numeric(1L)), mean(x), tolerance = 0.03)
  expect_equal(vapply(draws, var, numeric(1L)), variance(x), tolerance = 0.03)
})
