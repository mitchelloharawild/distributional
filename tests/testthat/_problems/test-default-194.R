# Extracted from test-default.R:194

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "distributional", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
new_test_dist <- function(cls, methods) {
  ns <- asNamespace("distributional")
  for (generic in names(methods)) {
    registerS3method(generic, cls, methods[[generic]], envir = ns)
  }
  new_dist(placeholder = 0, class = cls)
}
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

# test -------------------------------------------------------------------------
expect_equal(cdf(new_exp_dist("q"), c(-1, 0.1, 2))[[1]], stats::pexp(c(-1, 0.1, 2)), tolerance = 1e-8)
expect_equal(cdf(new_exp_dist("d"), c(-1, 0.1, 2))[[1]], stats::pexp(c(-1, 0.1, 2)), tolerance = 1e-6)
