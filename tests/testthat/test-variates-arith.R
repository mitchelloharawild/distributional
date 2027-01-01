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

test_that("repeated joint distributions are different random variables", {
  two <- unfurl_longer(rep(furl(walk), 2))
  expect_equal(variance(two[1:4] - two[5:8]), 2 * (1:4))
  expect_equal(variance(two[5:8] - two[5]), 0:3)
  expect_equal(variance(two - two[5]), c(2:5, 0:3))
  expect_equal(mean(two[2] > two[6]), 0.5)

  # The repeats are kept by reordering, combining and marginals()
  expect_equal(variance(rev(two)[1] - two[8]), 0)
  expect_equal(variance(rev(two)[1] - two[4]), 8)
  expect_equal(variance(vctrs::vec_c(two[5:8], two[1:4])[1:4] - two[5:8]), rep(0, 4))
  m <- marginals(two)
  expect_equal(variance(m[1:4] - m[5:8]), 2 * (1:4))

  # Furling gives back the same distributions
  expect_equal(furl(two), rep(furl(walk), 2))
  expect_identical(parameters(furl(two[5:8])), parameters(furl(walk)))

  # Chains are also repeated
  chain <- dist_chain(function(y, i) dist_normal(y, 1), 0, steps = 2)
  v <- unfurl_longer(rep(chain, 2))
  expect_equal(match_joints(variates_loc(v[1]), variates_loc(v[2])), 1L)
  expect_equal(match_joints(variates_loc(v[1]), variates_loc(v[3])), 2L)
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

test_that("distributions at different positions of each operand are the same", {
  v <- unfurl_longer(dist_multivariate_normal(list(c(0, 0), c(10, 10)), list(cbind(c(1, 0.5), c(0.5, 1.25)), cbind(c(1, 1), 1:2))))
  expect_equal(sum(v[c(1, 3)] - v[c(3, 1)]), dist_normal(0, 0))
  expect_equal(joint_cov(v[c(1, 3)] - v[c(3, 1)]), 2 * rbind(c(1, -1), c(-1, 1)))
  v <- unfurl_longer(dist_multivariate_normal(rep(list(c(0, 0)), 3), list(diag(2), 2 * diag(2), 3 * diag(2))))
  expect_equal(variance(sum(v[c(1, 3, 5)] - v[c(3, 5, 1)])), 0)
})

test_that("linear operations agree with matrix algebra", {
  set.seed(1)
  S <- list(crossprod(matrix(rnorm(9), 3)), 4 * outer(1:2, 1:2, pmin), matrix(2))
  Sigma <- matrix(0, 6, 6)
  Sigma[1:3, 1:3] <- S[[1]]
  Sigma[4:5, 4:5] <- S[[2]]
  Sigma[6, 6] <- S[[3]]
  mu <- c(1, 2, 3, 0, 0, 5)
  v <- unfurl_longer(c(
    dist_multivariate_normal(list(1:3), S[1]), dist_multivariate_normal(list(c(0, 0)), S[2]), dist_normal(5, sqrt(2))
  ))
  for (k in 1:30) {
    i <- sample(6, 5, replace = TRUE)
    # Univariate distributions are independent between operands
    j <- sample(5, 5, replace = TRUE)
    a <- rnorm(5)
    A <- a * diag(6)[i, ]
    r <- sum(v[i] * a - v[j])
    # `v * a` is a new distribution, so is independent of `v`
    expect_equal(mean(r), sum(A %*% mu) - sum(mu[j]))
    expect_equal(variance(r), sum(A %*% Sigma %*% t(A)) + sum(Sigma[j, j]))
    W <- diag(6)[i, ] - diag(6)[j, ]
    expect_equal(variance(sum(v[i] - v[j])), sum(W %*% Sigma %*% t(W)))
  }
})

test_that("variate names are only kept for whole distributions", {
  d <- dist_multivariate_normal(list(c(a = 1, b = 2), c(3, 4)), list(diag(2), diag(2)))
  z <- unfurl_longer(d)
  expect_equal(variates(furl(z * 1)), c("a", "b"))
  expect_equal(unname(mean(furl(z[c(1, 4, 3, 2)] * 1))), rbind(1:2, 4:3))
  expect_null(variates(furl(z[c(1, 4, 3, 2)] * 1)))
  expect_null(variates(furl(z + dist_normal(0, 1))))
})

test_that("arithmetic of empty variates is empty", {
  expect_length(walk[0] + walk[1], 0)
  expect_length(walk[0] - walk[0], 0)
  expect_length(walk[0] + dist_normal(1), 0)
  expect_length(walk[0] > walk[1], 0)
  expect_length(diff(walk[1]), 0)
})

test_that("missing distributions can be removed from sums", {
  v <- unfurl_longer(c(dist_normal(1:2), dist_missing(1)))
  expect_equal(sum(v, na.rm = TRUE), dist_normal(3, sqrt(2)))
  expect_true(is.na(sum(v)))
})

test_that("constants and bundles of normal variates are supported", {
  expect_equal(furl(walk + dist_degenerate(3)), furl(walk + 3))
  expect_equal(sum(c(walk, 5)), sum(walk) + 5)
  expect_equal(sum(unfurl_longer(marginals(furl(walk)))), dist_normal(10, sqrt(10)))
})

