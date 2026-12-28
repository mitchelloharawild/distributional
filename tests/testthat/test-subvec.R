library(subvec, include.only = c(
  "unfurl_longer", "unfurl_wider", "unfurl", "furl", "furl_narrower", "furl_shorter",
  "sv_dim", "sv_margin", "subvalues"
))

sigma2 <- matrix(c(1, 0.5, 0.5, 4), 2)
mvn2 <- dist_multivariate_normal(list(c(1, 2)), list(sigma2))
mvn3 <- dist_multivariate_normal(list(c(3, 4, 5)), list(diag(c(1, 4, 9))))

test_that("unfurl_longer() gives a position per variate", {
  d <- c(dist_normal(1, 2), mvn2, mvn3)
  v <- unfurl_longer(d)
  expect_true(S7::S7_inherits(v, class_variates))
  expect_length(v, 6L)
  expect_equal(format(v[c(1, 3)]), c("N(1, 4)", "MVN[2][2]"))
  expect_equal(vctrs::vec_ptype_abbr(v), "variates")

  # Univariate distributions take one position each
  u <- unfurl_longer(dist_normal(1:3))
  expect_length(u, 3L)
  expect_equal(furl(u[3:1]), dist_normal(3:1))

  expect_length(unfurl_longer(d[0]), 0L)
  expect_length(furl(unfurl_longer(d)[0]), 0L)
})

test_that("furl() reverses unfurl_longer()", {
  d <- c(
    dist_normal(1, 2), mvn2, mvn3,
    dist_multinomial(5, list(c(0.2, 0.3, 0.5))),
    dist_dirichlet(list(c(1, 2, 3))),
    dist_multivariate_t(df = 3, mu = list(c(0, 1)), sigma = list(diag(2))),
    dist_sample(list(matrix(1:6, 3))),
    NA
  )
  expect_equal(format(furl(unfurl_longer(d))), format(d))
  expect_equal(mean(furl(unfurl_longer(d))), mean(d))
})

test_that("furling needs all the variates of a distribution, in order", {
  v <- unfurl_longer(c(mvn2, dist_normal(9), mvn3))

  expect_equal(furl(v[c(4, 5, 6, 3)]), c(mvn3, dist_normal(9)))
  expect_error(furl(v[2]), "Can't furl variate 2 of `MVN\\[2\\]`")
  expect_error(furl(v[2:1]), "variates 2, 1")
  expect_error(furl(v[c(4, 6)]), "marginalise")
  expect_error(furl(v[c(1, 1)]), "more than once")
})

test_that("subsetting the variates keeps their joint distribution", {
  v <- unfurl_longer(c(mvn2, mvn3))
  s <- v[c(4, 2)]
  expect_equal(mean(s), c(4, 2))
  expect_equal(furl(unfurl_longer(mvn2)[1:2]), mvn2)
})

test_that("a variate of a multivariate distribution has no value of its own", {
  v <- unfurl_longer(c(dist_normal(1, 2), mvn2, NA))
  expect_equal(v[[1]], dist_normal(1, 2))
  expect_identical(v[[2]], v[2])
  expect_error(subvalues(v[2]), "Can't take variate 1 of `MVN\\[2\\]` on its own")
  expect_error(subvalues(v), "marginalise")
  expect_error(vctrs::vec_cast(v[2:3], new_dist()), "marginalise")
  expect_equal(subvalues(v[c(1, 4)]), c(dist_normal(1, 2), NA))
  expect_equal(vctrs::vec_cast(unfurl_longer(dist_normal(1:2)), new_dist()), dist_normal(1:2))
})

test_that("marginalise() gives bundles of the marginal distributions", {
  d <- c(dist_normal(1, 2), mvn2, NA)
  m <- marginalise(d)
  expect_length(m, 3L)
  expect_identical(n_variates(m), c(1L, 2L, NA))
  expect_match(format(m[2]), "^N\\(1, 1\\) (x|\u00d7) N\\(2, 4\\)$")
  expect_equal(m[1], dist_normal(1, 2))
  expect_equal(subvalues(unfurl_longer(m)), c(dist_normal(c(1, 1, 2), c(2, 1, 2)), NA))
  expect_identical(marginalize, marginalise)

  # Marginalising unfurled variates keeps their positions
  expect_equal(furl(marginalise(unfurl_longer(d))), m)
  v <- unfurl_longer(c(mvn2, mvn3))
  mv <- marginalise(v[c(4, NA, 2)])
  expect_true(S7::S7_inherits(mv, class_variates))
  expect_equal(subvalues(mv), c(dist_normal(4, 2), NA, dist_normal(2, 2)))
  expect_equal(subvalues(marginalise(v[c(2, 2)])), dist_normal(c(2, 2), 2))
  expect_length(marginalise(v[0]), 0L)
  expect_equal(marginalise(dist_normal(1:3)), dist_normal(1:3))
  expect_error(marginalise(d, 1), class = "rlib_error_dots_nonempty")

  # The dependence is removed
  expect_equal(covariance(m[2])[[1]], diag(c(1, 4)))
  expect_equal(mean(m[2]), mean(mvn2))
})

test_that("marginal distributions of other families", {
  marginal <- function(x) subvalues(unfurl_longer(marginalise(x)))
  expect_equal(
    marginal(dist_multivariate_t(df = 3, mu = list(c(0, 1, 2)), sigma = list(diag(c(1, 4, 9))))),
    dist_student_t(3, 0:2, 1:3)
  )
  expect_equal(
    marginal(dist_multinomial(5, list(c(0.2, 0.3, 0.5)))),
    dist_binomial(5, c(0.2, 0.3, 0.5))
  )
  expect_equal(
    marginal(dist_dirichlet(list(c(1, 2, 3)))),
    dist_beta(1:3, c(5, 4, 3))
  )
  expect_equal(
    marginal(dist_sample(list(matrix(1:6, 3)))),
    dist_sample(list(1:3, 4:6))
  )
  mix <- dist_mixture(mvn2, dist_multivariate_normal(list(c(5, 6)), list(diag(2))), weights = c(0.3, 0.7))
  expect_equal(mean(marginal(mix)), c(0.3 * 1 + 0.7 * 5, 0.3 * 2 + 0.7 * 6))
})

test_that("mean() and variance() give the moments of each variate", {
  v <- unfurl_longer(c(dist_normal(1, 2), mvn2, mvn3))
  expect_equal(mean(v), c(1, 1, 2, 3, 4, 5))
  expect_equal(variance(v), c(4, 1, 4, 1, 4, 9))
  expect_equal(mean(v[c(6, NA, 2)]), c(5, NA, 1))
  expect_equal(mean(unfurl_longer(dist_normal(1:3))), 1:3)
  expect_equal(variance(unfurl_longer(dist_dirichlet(list(c(1, 2, 3))))), variance(dist_dirichlet(list(c(1, 2, 3))))[1L, ])
})

test_that("variates combine with numbers and univariate distributions", {
  v <- unfurl_longer(mvn2)
  out <- c(v, dist_normal(9))
  expect_true(S7::S7_inherits(out, class_variates))
  expect_equal(mean(out), c(1, 2, 9))
  out <- vctrs::vec_c(5, v)
  expect_true(S7::S7_inherits(out, class_variates))
  expect_equal(mean(out), c(5, 1, 2))
  expect_equal(variance(out), c(0, 1, 4))
  expect_equal(mean(vctrs::vec_c(v, NA)), c(1, 2, NA))

  # Replacing a variate breaks up its joint distribution, so it can't be
  # furled again; its other variates can be marginalised first
  v[2] <- dist_normal(7)
  expect_error(furl(v), "marginalise")
  m <- unfurl_longer(marginalise(mvn2))
  m[2] <- dist_normal(7)
  expect_equal(furl(m), c(dist_normal(1), dist_normal(7)))

  # Multivariate distributions don't combine with the variates
  expect_error(c(v, mvn2), class = "vctrs_error_incompatible_type")
})

test_that("statistics give the statistic of each variate", {
  d <- c(dist_normal(1, 2), mvn2, NA)
  v <- unfurl_longer(d)
  m <- subvalues(unfurl_longer(marginalise(d)))

  expect_equal(median(v), median(m))
  expect_equal(skewness(v), skewness(m))
  expect_equal(kurtosis(v), kurtosis(m))
  expect_equal(hilo(v, 80), hilo(m, 80))
  expect_equal(support(v), support(m))
  expect_equal(hdr(v[2:3]), hdr(m[2:3]))

  # Each position at its own point, or a column for each vector of points
  at <- c(0, 1, 2, 3)
  expect_equal(density(v, at), mapply(function(d, a) density(d, a), as.list(m), at))
  expect_equal(density(v, at, log = TRUE), log(density(v, at)))
  expect_equal(log_density(v, at = at), log(density(v, at)))
  expect_equal(cdf(v, q = 1), c(0.5, 0.5, cdf(dist_normal(2, 2), 1), NA))
  expect_equal(quantile(v, c(0.5, 0.1, 0.9, 0.5)), c(1, quantile(dist_normal(1, 1), 0.1), quantile(dist_normal(2, 2), 0.9), NA))
  q <- quantile(v, p = list(lo = 0.1, hi = 0.9))
  expect_s3_class(q, "data.frame")
  expect_named(q, c("lo", "hi"))
  expect_equal(q$hi, quantile(v, 0.9))
  expect_error(density(v, 1:2), "size 4")

  # Statistics of subsets keep the joint distribution's variates
  expect_equal(cdf(v[c(3, 2)], 2), c(0.5, cdf(dist_normal(1, 1), 2)))
  expect_length(density(v[0], 1), 0L)
})

test_that("generate() draws the variates jointly", {
  rho <- dist_multivariate_normal(list(c(0, 0)), list(matrix(c(1, 0.99, 0.99, 1), 2)))
  v <- unfurl_longer(c(dist_normal(5, 0), rho, NA))
  set.seed(1)
  g <- generate(v, 500)
  expect_length(g, 4L)
  expect_equal(lengths(g), rep(500L, 4L))
  expect_equal(g[[1]], rep(5, 500))
  expect_gt(cor(g[[2]], g[[3]]), 0.95)
  expect_true(all(is.na(g[[4]])))

  # A variate repeated has the same draws
  g <- generate(v[c(3, 2, 3)], 10)
  expect_equal(g[[1]], g[[3]])
})

test_that("unfurl_wider() gives a column per variate", {
  d <- dist_multivariate_normal(list(c(1, 2), c(3, 4)), list(diag(2), diag(2)))
  m <- subvec::unfurl_wider(d)
  expect_named(m, c("V1", "V2"))
  expect_equal(mean(m$V2), c(2, 4))
  # Each column refers to the joint distributions
  expect_equal(m$V2@x, d)
  expect_equal(format(furl_narrower(m)), format(d))

  variates(d) <- c("a", "b")
  m <- subvec::unfurl_wider(d)
  expect_named(m, c("a", "b"))
  expect_equal(furl_narrower(m), d)
  expect_error(subvec::unfurl_wider(c(dist_normal(), d)), "different widths")
})

test_that("missing distributions unfurl with the number of variates of the others", {
  mvn <- function(...) dist_multivariate_normal(list(c(...)), list(diag(...length())))
  x <- c(mvn(1, 2), NA, mvn(3, 4))
  variates(x) <- c("a", "b")
  m <- subvec::unfurl_wider(x)
  expect_named(m, c("a", "b"))
  expect_equal(mean(m$b), c(2, NA, 4))
  expect_equal(furl_narrower(m), x)
  expect_identical(format(furl_narrower(m)), format(x))
  expect_identical(is.na(furl_narrower(m)), c(FALSE, TRUE, FALSE))
  expect_identical(dim(subvec::unfurl_wider(x[2])), c(1L, 2L))

  # The missing distribution keeps its variates when subset and combined
  v <- unfurl_longer(x)
  expect_length(v, 6L)
  expect_equal(mean(v[4]), NA_real_)
  expect_equal(variance(v[4]), NA_real_)
  expect_equal(quantile(v[3:5], 0.5), c(NA, NA, 3))
  expect_identical(dim(generate(v[4], 3)[[1L]]), dim(generate(v[1], 3)[[1L]]))
  expect_identical(is.na(subvalues(v[3:4])), c(TRUE, TRUE))
  expect_equal(mean(marginalise(v)), mean(v))
  y <- vctrs::vec_c(unfurl_longer(c(mvn(1, 2), NA)), unfurl_longer(c(mvn(5, 6, 7), NA)), unfurl_longer(dist_normal(9)))
  expect_equal(mean(y), c(1, 2, NA, NA, 5, 6, 7, NA, NA, NA, 9))
  expect_equal(mean(rev(y)), rev(mean(y)))
  expect_equal(mean(vctrs::vec_c(y[4], y[10], y[11], y[1])), c(NA, NA, 9, 1))

  # One position when the others differ
  expect_length(unfurl_longer(c(mvn(1, 2), mvn(1, 2, 3), NA)), 6L)
})

test_that("variates are columns of a tibble", {
  skip_if_not_installed("tibble")
  sigma <- matrix(c(4, 2, 2, 3), 2)
  d <- dist_multivariate_normal(list(c(1, 10), c(2, 20)), list(sigma, sigma * 2))
  d <- c(d, NA)
  variates(d) <- c("a", "b")
  fc <- tibble::tibble(h = 1:3, subvec::unfurl_wider(d))
  expect_named(fc, c("h", "a", "b"))
  expect_equal(mean(fc$b), c(10, 20, NA))
  expect_equal(furl_narrower(fc[3:2, c("a", "b")]), d[3:2])
  expect_equal(covariance(furl_narrower(fc[2, c("a", "b")]))[[1]], covariance(d[2])[[1]])
  expect_error(furl_narrower(fc[c("b", "a")]), "in order")

  # Without any distributions
  empty <- subvec::unfurl_wider(d[0])
  expect_named(empty, c("a", "b"))
  expect_equal(furl_narrower(vctrs::vec_rbind(empty, fc[c("a", "b")])), d)
  expect_length(furl_narrower(empty), 0L)

  # Matrices of variates can be a column
  m <- array(unfurl_longer(d), c(2L, 3L))
  expect_output(print(tibble::tibble(m = t(m))), "MVN[2][1]", fixed = TRUE)
  expect_equal(dim(mean(m)), c(2L, 3L))
})
