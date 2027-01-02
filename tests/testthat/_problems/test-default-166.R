# Extracted from test-default.R:166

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
  new_dist(placeholder = NA_real_, class = cls)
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
    x_hdr <- hilo(hdr(x, 95, n = 128))[[1]]
    expect_equal(
      c(field(x_hdr, "lower"), field(x_hdr, "upper")),
      c(0, -log(0.05)), tolerance = 0.05, info = info
    )
    expect_length(generate(x, 10)[[1]], 10)
  }
