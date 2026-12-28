walk_cov <- outer(1:4, 1:4, pmin)
walk <- unfurl_longer(dist_multivariate_normal(list(1:4), list(walk_cov)))
joint_cov <- function(x) covariance(furl(x))[[1L]]
sample_x <- function(x) unname(field(dist_elem(furl(x), 1L), "x")[1L, , ])

test_that("linear operations on normal variates are exact", {
  v <- 2 * walk + 1:4
  expect_s3_class(v, "distributional::variates")
  expect_equal(mean(v), 3 * (1:4))
  expect_equal(joint_cov(v), 4 * walk_cov)
  expect_equal(mean(1 - walk), 1 - 1:4)
  expect_equal(joint_cov(-walk / 2), walk_cov / 4)
  expect_equal(joint_cov(diff(walk)), diag(3))
  A <- lower.tri(diag(4), TRUE) * 1
  expect_equal(joint_cov(cumsum(walk)), A %*% walk_cov %*% t(A))
  expect_equal(sum(walk), dist_normal(10, sqrt(sum(walk_cov))))
})

test_that("a joint distribution in both operands is the same random variable", {
  expect_equal(variance(walk - walk[1]), 0:3)
  expect_equal(variance(walk + walk), 4 * (1:4))
  expect_equal(variance(walk[4] - walk[2]), 2)
  # Two chains with the same distribution are independent
  two <- unfurl_longer(rep(furl(walk), 2))
  expect_equal(variance(two - two), rep(0, 8))
})

test_that("univariate distributions are independent of other operands", {
  shock <- dist_normal(0, rep(1, 4))
  expect_equal(joint_cov(walk + shock), walk_cov + diag(4))
  expect_equal(joint_cov(shock + walk), walk_cov + diag(4))
  # A single distribution is shared by every position
  expect_equal(joint_cov(walk + dist_normal(0, 1)), walk_cov + 1)

  u <- unfurl_longer(dist_normal(1:3))
  expect_equal(subvalues(u + u), dist_normal(1:3) + dist_normal(1:3))
  expect_equal(subvalues(exp(u)), exp(dist_normal(1:3)))
  expect_equal(sum(u), sum(dist_normal(1:3)))
})

test_that("samples are computed draw by draw", {
  set.seed(1)
  m <- matrix(rnorm(40), 10)
  s <- unfurl_longer(dist_sample(list(m)))
  expect_equal(sample_x(s + exp(s)), m + exp(m))
  expect_equal(sample_x(s[1:2] * s[3:4]), m[, 1:2] * m[, 3:4])
  expect_equal(sample_x(2^s), 2^m)
  expect_equal(sample_x(s / 1:4), sweep(m, 2, 1:4, "/"))
  expect_equal(sample_x(s - s[1]), m - m[, 1])
  expect_equal(sample_x(cumsum(s)), t(apply(m, 1, cumsum)))
  expect_equal(sample_x(cummax(s)), t(apply(m, 1, cummax)))
  expect_equal(max(s), dist_sample(list(apply(m, 1, max))))
  expect_equal(sum(s), dist_sample(list(rowSums(m))))
  expect_equal(mean(s[1] > s[2]), mean(m[, 1] > m[, 2]))
  expect_equal(mean(s > 0), colMeans(m > 0))

  # Different samples are also paired by draw
  m2 <- matrix(runif(40), 10)
  expect_equal(sample_x(s + unfurl_longer(dist_sample(list(m2)))), m + m2)
  expect_error(s + unfurl_longer(dist_sample(list(m2[1:5, ]))), "different numbers of draws")
})

test_that("arithmetic keeps missing positions, names and dimensions", {
  expect_equal(is.na(walk + c(1, NA, 2, 3)), c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(is.na(walk[c(1, NA)] * 2), c(FALSE, TRUE))
  expect_equal(is.na(cumsum(walk[c(1, NA, 2)])), c(FALSE, TRUE, TRUE))
  expect_true(is.na(sum(walk[c(1, NA)])))
  expect_equal(sum(walk[c(1, NA)], na.rm = TRUE), dist_normal(1, 1))
  expect_length(walk[0] + 1, 0)

  d <- dist_multivariate_normal(list(c(a = 1, b = 2)), list(diag(2)))
  expect_equal(variates(furl(unfurl_longer(d) + 1)), c("a", "b"))
})

test_that("multivariate t variates support linear operations", {
  v <- unfurl_longer(dist_multivariate_t(5, list(1:2), list(diag(2))))
  expect_equal(furl(v * 2), dist_multivariate_t(5, list(c(2, 4)), list(4 * diag(2))))
  expect_equal(furl(v[2] - v[1]), dist_student_t(5, 1, sqrt(2)))
})

test_that("unsupported operations on variates suggest samples", {
  expect_error(exp(walk), "Use samples")
  expect_error(walk * walk, "Use samples")
  expect_error(max(walk), "Use samples")
  expect_error(range(walk), "not supported")
  expect_error(walk + furl(walk), "unfurl_longer")
})

test_that("comparisons of variates are probabilities", {
  expect_equal(walk > 1, dist_normal(1:4, sqrt(1:4)) > 1)
  expect_equal(1 < walk, walk > 1)
  expect_equal(walk[2] > walk[1], dist_normal(1, 1) > 0)
  expect_equal(walk == walk, rep(TRUE, 4))
})

test_that("rvars are samples of their joint distribution", {
  skip_if_not_installed("posterior")
  x <- matrix(rnorm(30), 10)
  r <- posterior::rvar(x)
  expect_equal(dist_sample(r), dist_sample(list(x)))
  expect_equal(sample_x(exp(unfurl_longer(dist_sample(r)))), unname(posterior::draws_of(exp(r))), ignore_attr = TRUE)
  expect_equal(dist_sample(r[1]), dist_sample(list(x[, 1])))

  a <- posterior::rvar(array(rnorm(60), c(10, 2, 3)), dimnames = list(g = c("a", "b"), NULL))
  expect_equal(unname(variates(dist_sample(a))), list(c("a", "b"), c("1", "2", "3")))
})
