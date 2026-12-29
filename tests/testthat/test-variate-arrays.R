vars <- list(series = c("A", "B", "C"), measure = c("y1", "y2"))
sigma6 <- diag(6) + 0.5
joint6 <- function() {
  d <- dist_multivariate_normal(list(1:6, 11:16), list(sigma6, sigma6 * 2))
  variates(d) <- vars
  d
}
reverse <- function(df, margin = NULL) furl(furl_narrower(df, margin))

test_that("variates() can name the dimensions of an array", {
  d <- joint6()
  expect_identical(variates(d), vars)
  expect_identical(variates(d[2]), vars)
  expect_identical(variates(d[0]), vars)
  expect_identical(variates(c(d, NA)), vars)
  expect_identical(variates(vctrs::vec_c(dist_normal(), d)), vars)
  expect_identical(variates(new_dist(dimnames = vars)), vars)
  expect_silent(assert_distribution(d))

  other <- d
  variates(other)$series <- c("P", "Q", "R")
  expect_error(c(d, other), "(A, B, C) x (y1, y2)", fixed = TRUE)

  # One dimension is the names, as a vector
  variates(d) <- list(c("a", "b"))
  expect_identical(variates(d), c("a", "b"))
  expect_error(variates(d) <- list(NULL, NULL), "At most one")
})

test_that("statistics have a column for each variate, without names", {
  d <- joint6()
  expect_equal(mean(d), rbind(1:6, 11:16))
  expect_equal(unname(as.matrix(variance(d))), rbind(rep(1.5, 6), rep(3, 6)))
  expect_identical(dim(mean(d[0])), c(0L, 6L))
  # Two dimensions aren't the names of two variates
  b <- dist_multivariate_normal(list(1:2), list(diag(2)))
  variates(b) <- list("A", c("y1", "y2"))
  expect_equal(mean(b), rbind(1:2))
  expect_length(quantile(b, 0.5), 2L)
})

test_that("arrays of variates unfurl into rows and columns", {
  d <- joint6()
  df <- unfurl(d)
  expect_named(df, c("series", "y1", "y2"))
  expect_identical(df$series, rep(c("A", "B", "C"), 2))
  expect_equal(mean(df$y1), c(1:3, 11:13))
  expect_equal(mean(df$y2), c(4:6, 14:16))
  df <- unfurl(d, margin = "series")
  expect_named(df, c("measure", "A", "B", "C"))
  expect_equal(mean(df$B), c(2, 5, 12, 15))
})

test_that("arrays of variates furl in the order of the array", {
  d <- joint6()
  df <- cbind(h = rep(1:2, each = 3), unfurl(d))
  expect_equal(furl(unfurl_longer(d)), d)
  expect_equal(reverse(df), d)
  expect_equal(reverse(df[df$h == 2, ]), d[2])
  expect_equal(reverse(df[6:1, ]), d[2:1])
  expect_equal(reverse(df[order(df$series), ]), d)
  expect_equal(reverse(unfurl(d, margin = 1), 1), d)
  expect_equal(furl_shorter(furl_narrower(df)), d)
  # The order of variates that aren't an array is kept, so isn't allowed to differ
  variates(d) <- NULL
  expect_error(furl(unfurl_longer(d)[6:1]), "in order")
})

test_that("reframe() of arrays of variates round trips", {
  skip_if_not_installed("dplyr")
  d <- joint6()
  fc <- dplyr::reframe(dplyr::tibble(h = 1:2, d = d), unfurl(d), .by = "h")
  fc <- dplyr::arrange(fc, dplyr::desc(h), dplyr::desc(series))
  back <- dplyr::reframe(fc, d = reverse(dplyr::pick(y1, y2)), .by = "h")
  expect_identical(back$h, 2:1)
  expect_equal(back$d, d[2:1])
})

test_that("part of an array furls to the joint distribution of its variates", {
  d <- joint6()
  df <- unfurl(d)
  part <- reverse(df[df$series != "B", ])
  expect_identical(format(part), rep("MVN[2,2]", 2))
  expect_equal(mean(part), rbind(c(1, 3, 4, 6), c(11, 13, 14, 16)))
  expect_equal(covariance(part)[[2]], sigma6[-c(2, 5), -c(2, 5)] * 2)
  expect_identical(variates(part), list(series = c("A", "C"), measure = c("y1", "y2")))

  # Dimensions of extent 1 are kept
  one <- reverse(df[df$series == "B", ])
  expect_identical(sv_dim(one), list(1:2, 1:2))
  expect_identical(unfurl(one)$series, c("B", "B"))
  y1 <- furl(df$y1[1])
  expect_equal(mean(y1), 1)
  expect_identical(family(y1), "normal")
  expect_identical(variates(y1), list(series = "A", measure = "y1"))

  # Only a regular part
  expect_error(furl(unfurl_longer(d, margin = 1:2)[c(1, 5)]), "regular part")
})

test_that("distributions with different parts can be unfurled together", {
  df <- unfurl(joint6())
  part <- reverse(df[c(1:3, 5), ])
  expect_identical(format(part), c("MVN[3,2]", "MVN[1,2]"))
  expect_identical(variates(part), list(series = NULL, measure = c("y1", "y2")))
  expect_identical(sv_dim(part), list(3:2, 1:2))
  wide <- unfurl(part)
  expect_named(wide, c("y1", "y2"))
  expect_equal(mean(wide$y2), c(4:6, 15))
  expect_equal(reverse(wide), part)
})

test_that("missing distributions unfurl with the dimensions of the others", {
  d <- c(joint6()[1], NA)
  df <- unfurl(d)
  expect_identical(df$series, rep(c("A", "B", "C"), 2))
  expect_equal(mean(df$y1), c(1:3, NA, NA, NA))
  expect_equal(reverse(df), d)
  expect_identical(nrow(unfurl(d[2])), 3L)
  expect_named(unfurl(d[0]), c("series", "y1", "y2"))
  # One row when the others differ
  x <- dist_multivariate_normal(list(1:6, 1:2), list(diag(6), diag(2)))
  variates(x) <- list(series = NULL, measure = c("y1", "y2"))
  expect_equal(mean(unfurl(c(x, NA))$y1), c(1:3, 1, NA))
})

test_that("parts of arrays are supported for families closed under marginals", {
  shape <- function(d) {
    variates(d) <- vars
    d
  }
  second <- function(d) furl(furl_narrower(unfurl(shape(d))[2, ]))
  j <- c(2, 5)

  mvt <- second(dist_multivariate_t(5, list(1:6), list(sigma6)))
  expect_equal(parameters(mvt)$df, 5)
  expect_equal(mean(mvt), rbind(c(2, 5)))
  expect_equal(unname(covariance(mvt)[[1]]), sigma6[j, j] * 5 / 3)

  expect_equal(mean(second(dist_degenerate(list(1:6)))), rbind(c(2, 5)))

  draws <- matrix(c(1:17, 40), 3)
  s <- second(dist_sample(list(draws)))
  expect_equal(generate(s, 0)[[1]], draws[0, j])
  expect_equal(covariance(s)[[1]], cov(draws[, j]))

  mvn <- function(mu) dist_multivariate_normal(list(mu), list(sigma6))
  mix <- second(dist_mixture(mvn(1:6), mvn(3:8), weights = c(0.5, 0.5)))
  expect_equal(mean(mix), rbind(c(3, 6)))

  b <- second(marginalise(shape(mvn(1:6))))
  expect_equal(format(b), format(bundle(dist_normal(2, sqrt(1.5)), dist_normal(5, sqrt(1.5)))))

  expect_error(second(dist_dirichlet(list(1:6))), "Dirichlet")
})

test_that("distributions of arrays print their dimensions", {
  shape <- function(d) {
    variates(d) <- vars
    d
  }
  expect_identical(format(joint6()), rep("MVN[3,2]", 2))
  expect_identical(format(shape(dist_multivariate_t(5, list(1:6), list(sigma6)))), "MVT[3,2](5)")
  expect_identical(format(shape(dist_dirichlet(list(1:6)))), "Dirichlet[3,2]")
  expect_identical(format(shape(dist_multinomial(6, list(rep(1, 6))))), "Multinomial(6)[3,2]")
  expect_identical(format(shape(dist_degenerate(list(1:6)))), "Degen[3,2]")
  expect_identical(format(shape(marginalise(joint6()[1])), width = 10), "bundle[3,2]")
  # The size of a sample isn't its number of variates
  expect_identical(format(shape(dist_sample(list(matrix(1:36, 6))))), "sample[6]")
  # Only distributions that have the array
  d <- c(joint6()[1], NA, dist_normal(0, 1), dist_multivariate_normal(list(1:4), list(diag(4))))
  expect_identical(format(d), c("MVN[3,2]", NA, "N(0, 1)", "MVN[4]"))
  one <- joint6()[1]
  variates(one) <- letters[1:6]
  expect_identical(format(one), "MVN[6]")
})

test_that("one dimension of an array unfurls at a time", {
  d <- joint6()
  df <- unfurl_wider(d)
  expect_named(df, c("y1", "y2"))
  expect_identical(format(df$y2), rep("MVN[3,2][,2]", 2))
  s <- unfurl_longer(d)
  expect_identical(names(s), rep(c("A", "B", "C"), 2))
  expect_identical(format(s)[[5]], "MVN[3,2][2,]")
  expect_equal(unfurl_wider(s), unfurl(d)[c("y1", "y2")])
  expect_equal(unfurl_longer(d, margin = 1:2), class_variates(d))
})

test_that("each step of unfurling distributions has an inverse", {
  mixed <- unfurl(joint6())[c(1:3, 5), ]
  for (d in list(joint6(), c(joint6()[1], NA, joint6()[2]), reverse(mixed), joint6()[0])) {
    expect_equal(furl_narrower(unfurl_wider(d)), d)
    expect_equal(furl_shorter(unfurl_longer(d)), d)
    expect_equal(furl_shorter(unfurl_longer(d, margin = 2)), d)
    expect_equal(furl(unfurl_longer(d, margin = 1)), d)
    expect_equal(furl(unfurl_longer(d, margin = 2)), d)
    df <- unfurl(d)
    expect_equal(furl_shorter(furl_narrower(df)), d)
    short <- vctrs::data_frame(y1 = furl_shorter(df$y1), y2 = furl_shorter(df$y2))
    expect_equal(furl_narrower(short), d)
  }
  d <- joint6()
  expect_equal(furl_narrower(unfurl_wider(d, margin = 1)), d)
  expect_equal(furl_shorter(furl_narrower(unfurl(d, margin = 1), margin = 1)), d)

  # After filtering and reordering
  df <- unfurl(d)
  expect_equal(furl_shorter(furl_narrower(df[6:1, ])), d[2:1])
  part <- df[df$series != "B", ]
  sliced <- furl(furl_narrower(part))
  expect_identical(format(sliced), rep("MVN[2,2]", 2))
  y1 <- furl_shorter(part$y1)
  expect_identical(format(y1), rep("MVN[2,2][,1]", 2))
  expect_equal(furl_shorter(furl_narrower(part)), sliced)
  expect_equal(furl_narrower(vctrs::data_frame(y1 = y1, y2 = furl_shorter(part$y2))), sliced)
  # Distributions with different series
  uneven <- furl_shorter(furl_narrower(df[c(1:3, 5), ]))
  expect_equal(uneven, reverse(df[c(1:3, 5), ]))
  y1 <- furl_shorter(df$y1[c(1:3, 5)])
  expect_identical(format(y1), c("MVN[3,2][,1]", "MVN[1,2][,1]"))
})

test_that("steps of unfurling distributions work in dplyr verbs", {
  skip_if_not_installed("dplyr")
  d <- joint6()
  x <- dplyr::tibble(h = 1:2, d = d)
  wide <- dplyr::mutate(x, unfurl_wider(d), .keep = "unused")
  expect_identical(nrow(wide), 2L)
  expect_equal(dplyr::mutate(wide, d = furl_narrower(dplyr::pick(y1, y2)))$d, d)
  fc <- dplyr::reframe(x, unfurl(d), .by = h)
  short <- dplyr::reframe(fc, dplyr::across(c(y1, y2), furl_shorter), .by = h)
  expect_equal(furl_narrower(short), d)
  long <- dplyr::reframe(x, s = unfurl_longer(d), .by = h)
  expect_equal(dplyr::reframe(long, d = furl_shorter(s), .by = h)$d, d)
  expect_output(print(wide), "MVN[3,2][,1]", fixed = TRUE)
})

test_that("statistics of slices are those of the joint distribution of their variates", {
  d <- joint6()
  y1 <- unfurl_wider(d)$y1
  joint <- dist_multivariate_normal(list(1:3, 11:13), list(sigma6[1:3, 1:3], sigma6[1:3, 1:3] * 2))
  expect_equal(mean(y1), mean(joint))
  expect_equal(variance(y1), unname(as.matrix(variance(joint))))
  at <- cbind(1, 2, 4)
  expect_equal(density(y1, at), density(joint, at))
  expect_equal(log_density(y1, at), log_density(joint, at))
  expect_equal(density(y1, list(a = at, b = at + 1)), density(joint, list(a = at, b = at + 1)))
  expect_equal(density(y1, rbind(at, at + 1)), density(joint, rbind(at, at + 1)))
  set.seed(1)
  p <- cdf(y1, at)
  expect_equal(p, cdf(joint, at), tolerance = 1e-3)
  expect_equal(quantile(y1, 0.9), quantile(joint, 0.9))
  expect_equal(median(y1), median(joint))
  expect_equal(hilo(y1, 80), hilo(joint, 80))
  expect_equal(hdr(y1, 80), hdr(joint, 80))
  expect_equal(support(y1), support(joint))
  expect_error(density(y1, 1), "one column for each of the 3 variates")
  expect_equal(tryCatch(skewness(y1), error = conditionMessage), tryCatch(skewness(joint), error = conditionMessage))

  # Slices of the other dimension, missing and in any order
  s <- unfurl_longer(d)[c(5, NA, 1)]
  expect_equal(mean(s), rbind(c(12, 15), NA, c(1, 4)))
  expect_equal(density(s, cbind(1, 4))[c(2, 3)], c(NA, density(dist_multivariate_normal(list(c(1, 4)), list(sigma6[1:2, 1:2])), cbind(1, 4))))
  miss <- unfurl_wider(c(d[1], NA))$y1
  expect_equal(mean(miss), rbind(1:3, NA))
  expect_equal(density(miss, at), c(density(y1, at)[1], NA))
})

test_that("slices of distributions with different numbers of variates", {
  part <- reverse(unfurl(joint6())[c(1:3, 5), ])
  y2 <- unfurl_wider(part)$y2
  expect_equal(mean(y2), list(c(4, 5, 6), 15))
  s <- unfurl_longer(part)
  expect_equal(mean(s), rbind(c(1, 4), c(2, 5), c(3, 6), c(12, 15)))
})

test_that("statistics of slices for families without a joint marginal", {
  dir <- dist_dirichlet(list(1:6))
  variates(dir) <- vars
  s <- unfurl_longer(dir)
  expect_equal(mean(s), matrix(1:6 / 21, 3))
  expect_equal(variance(s), matrix(variance(dir), 3))
  expect_identical(dim(generate(s, 4)[[1]]), c(4L, 2L))
  expect_error(density(s, cbind(0.1, 0.2)), "Dirichlet")
  expect_error(median(s), "Dirichlet")
  expect_equal(furl_shorter(s), dir)
})

test_that("statistics of slices of mixtures and bundles", {
  mvn <- function(mu) dist_multivariate_normal(list(mu), list(sigma6))
  mix <- dist_mixture(mvn(1:6), mvn(3:8), weights = c(0.5, 0.5))
  variates(mix) <- vars
  at <- cbind(2, 5)
  s <- unfurl_longer(mix)[2]
  two <- function(mu) density(dist_multivariate_normal(list(mu), list(sigma6[1:2, 1:2])), at)
  expect_equal(mean(s), rbind(c(3, 6)))
  expect_equal(density(s, at), (two(c(2, 5)) + two(c(4, 7))) / 2)

  b <- unfurl_longer(marginalise(joint6()))
  expect_identical(sv_margin(b), 1L)
  expect_equal(mean(b), mean(unfurl_longer(joint6())))
  expect_equal(density(b[2], at), prod(density(dist_normal(c(2, 5), sqrt(1.5)), list(c(2, 5)))[[1]]))
  # Marginalising keeps slices
  expect_equal(marginalise(unfurl_longer(joint6())), b)
  # A slice has no value of its own
  expect_identical(b[[2]], b[2])
})

test_that("draws of slices keep their dependence", {
  sigma <- matrix(0.99, 6, 6) + diag(0.01, 6)
  d <- dist_multivariate_normal(list(1:6), list(sigma))
  variates(d) <- vars
  s <- unfurl_longer(d)
  set.seed(1)
  g <- generate(s[c(1, NA, 3)], 500)
  expect_identical(dim(g[[1]]), c(500L, 2L))
  expect_null(g[[2]])
  expect_gt(min(cor(cbind(g[[1]], g[[3]]))), 0.95)
  expect_equal(colMeans(g[[3]]), c(3, 6), tolerance = 0.1)
  # The draws of the same variates are the same
  g <- generate(s[c(1, 1)], 3)
  expect_equal(g[[1]], g[[2]])
})

test_that("a slice of an array has no value of its own", {
  s <- unfurl_longer(joint6())
  expect_identical(s[[2]], s[2])
  expect_error(subvalues(s), "marginalise")
  expect_error(vctrs::vec_c(s, dist_normal()), class = "vctrs_error_incompatible_type")
})

test_that("variates of normal distributions show their index, mean and variance", {
  dist <- dist_multivariate_normal(list(1:4), list(diag(4:1)))
  expect_identical(
    format(subvec::unfurl_longer(c(dist, dist_normal(0, 1), dist_missing(1)))[c(1, 4, 5, 6)]),
    c("MVN[1](1, 4)", "MVN[4](4, 1)", "N(0, 1)", "NA")
  )
  # Arrays of variates have an index for each dimension
  variates(dist) <- list(c("a", "b"), c("x", "y"))
  expect_identical(format(subvec::unfurl(dist)$y), c("MVN[1,2](3, 2)", "MVN[2,2](4, 1)"))
})
