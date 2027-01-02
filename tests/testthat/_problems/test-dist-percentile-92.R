# Extracted from test-dist-percentile.R:92

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "distributional", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
p <- c(0.001, 0.005, seq(0.01, 0.99, by = 0.01), 0.995, 0.999)
z <- 0.03 * stats::qnorm(p)
dist <- dist_quantile(list(9 + z, 1e6 + z), list(p, p))
expect_equal(variance(dist), rep(0.03^2, 2), tolerance = 0.01)
expect_identical(variance(dist), variance(dist))
expect_equal(mean(exp(dist[1])), exp(9 + 0.03^2 / 2), tolerance = 1e-5)
expect_equal(
    variance(exp(dist[1])), expm1(0.03^2) * exp(18 + 0.03^2), tolerance = 0.01
  )
