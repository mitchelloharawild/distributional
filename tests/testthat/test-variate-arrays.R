library(subvec, include.only = c(
  "unfurl_longer", "unfurl_wider", "furl", "furl_narrower", "furl_shorter", "sv_dim", "subvalues"
))

vars <- list(series = c("A", "B", "C"), measure = c("y1", "y2"))
sigma6 <- diag(6) + 0.5
joint6 <- function() {
  d <- dist_multivariate_normal(list(1:6, 11:16), list(sigma6, sigma6 * 2))
  variates(d) <- vars
  d
}
reverse <- function(df) furl(furl_narrower(df))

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
  df <- unfurl_wider(d)
  expect_named(df, c("series", "y1", "y2"))
  expect_identical(df$series, rep(c("A", "B", "C"), 2))
  expect_equal(mean(df$y1), c(1:3, 11:13))
  expect_equal(mean(df$y2), c(4:6, 14:16))
  df <- unfurl_wider(d, margin = "series")
  expect_named(df, c("measure", "A", "B", "C"))
  expect_equal(mean(df$B), c(2, 5, 12, 15))
})

test_that("arrays of variates furl in the order of the array", {
  d <- joint6()
  df <- cbind(h = rep(1:2, each = 3), unfurl_wider(d))
  expect_equal(furl(unfurl_longer(d)), d)
  expect_equal(reverse(df), d)
  expect_equal(reverse(df[df$h == 2, ]), d[2])
  expect_equal(reverse(df[6:1, ]), d[2:1])
  expect_equal(reverse(df[order(df$series), ]), d)
  expect_equal(reverse(unfurl_wider(d, margin = 1)), d)
  expect_equal(furl(furl_shorter(furl_narrower(df))), d)
  # The order of variates that aren't an array is kept, so isn't allowed to differ
  variates(d) <- NULL
  expect_error(furl(unfurl_longer(d)[6:1]), "in order")
})

test_that("reframe() of arrays of variates round trips", {
  skip_if_not_installed("dplyr")
  d <- joint6()
  fc <- dplyr::reframe(dplyr::tibble(h = 1:2, d = d), unfurl_wider(d), .by = "h")
  fc <- dplyr::arrange(fc, dplyr::desc(h), dplyr::desc(series))
  back <- dplyr::reframe(fc, d = reverse(dplyr::pick(y1, y2)), .by = "h")
  expect_identical(back$h, 2:1)
  expect_equal(back$d, d[2:1])
})

test_that("part of an array furls to the joint distribution of its variates", {
  d <- joint6()
  df <- unfurl_wider(d)
  part <- reverse(df[df$series != "B", ])
  expect_identical(format(part), rep("MVN[4]", 2))
  expect_equal(mean(part), rbind(c(1, 3, 4, 6), c(11, 13, 14, 16)))
  expect_equal(covariance(part)[[2]], sigma6[-c(2, 5), -c(2, 5)] * 2)
  expect_identical(variates(part), list(series = c("A", "C"), measure = c("y1", "y2")))

  # Dimensions of extent 1 are kept
  one <- reverse(df[df$series == "B", ])
  expect_identical(sv_dim(one), list(1:2, 1:2))
  expect_identical(unfurl_wider(one)$series, c("B", "B"))
  y1 <- furl(df$y1[1])
  expect_equal(mean(y1), 1)
  expect_identical(family(y1), "normal")
  expect_identical(variates(y1), list(series = "A", measure = "y1"))

  # Only a regular part
  expect_error(furl(unfurl_longer(d)[c(1, 5)]), "regular part")
})

test_that("distributions with different parts can be unfurled together", {
  df <- unfurl_wider(joint6())
  part <- reverse(df[c(1:3, 5), ])
  expect_identical(format(part), c("MVN[6]", "MVN[2]"))
  expect_identical(variates(part), list(series = NULL, measure = c("y1", "y2")))
  expect_identical(sv_dim(part), list(3:2, 1:2))
  wide <- unfurl_wider(part)
  expect_named(wide, c("y1", "y2"))
  expect_equal(mean(wide$y2), c(4:6, 15))
  expect_equal(reverse(wide), part)
})

test_that("missing distributions unfurl with the dimensions of the others", {
  d <- c(joint6()[1], NA)
  df <- unfurl_wider(d)
  expect_identical(df$series, rep(c("A", "B", "C"), 2))
  expect_equal(mean(df$y1), c(1:3, NA, NA, NA))
  expect_equal(reverse(df), d)
  expect_identical(nrow(unfurl_wider(d[2])), 3L)
  expect_named(unfurl_wider(d[0]), c("series", "y1", "y2"))
  # One row when the others differ
  x <- dist_multivariate_normal(list(1:6, 1:2), list(diag(6), diag(2)))
  variates(x) <- list(series = NULL, measure = c("y1", "y2"))
  expect_equal(mean(unfurl_wider(c(x, NA))$y1), c(1:3, 1, NA))
})

test_that("parts of arrays are supported for families closed under marginals", {
  shape <- function(d) {
    variates(d) <- vars
    d
  }
  second <- function(d) furl(furl_narrower(unfurl_wider(shape(d))[2, ]))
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
