mode_list <- function(x, ...) unclass(lapply(modes(x, ...), identity))

test_that("Modes of discrete distributions", {
  # Tied neighbouring values are each a mode
  expect_equal(mode_list(dist_poisson(c(3, 2.5, 0.5))), list(c(2, 3), 2, 0))
  expect_equal(modes(dist_poisson(c(3, 2.5, 0.5)), global = TRUE), c(2, 2, 0))
  expect_equal(mode_list(dist_binomial(c(5, 4), 0.5)), list(c(2, 3), 2))
  expect_equal(mode_list(dist_bernoulli(c(0.5, 0.3, 0.9))), list(c(0, 1), 0, 1))
  expect_equal(mode_list(dist_geometric(0.3)), list(0))
  expect_equal(mode_list(dist_negative_binomial(3, 0.5)), list(c(1, 2)))
  expect_equal(mode_list(dist_truncated(dist_poisson(5.5), 7, 9)), list(7))

  # Separate peaks
  x <- dist_mixture(dist_poisson(2.5), dist_poisson(20), weights = c(0.5, 0.5))
  p <- (dpois(0:40, 2.5) + dpois(0:40, 20)) / 2
  expect_equal(mode_list(x), list(which(diff(sign(diff(p))) < 0)))
  expect_equal(modes(x, global = TRUE), 2)
  expect_equal(mode_list(dist_inflated(dist_poisson(5.5), 0.3)), list(c(0, 5)))
})

test_that("Modes of discrete distributions that aren't on the integers", {
  expect_equal(mode_list(0.1 * dist_poisson(3)), list(c(0.2, 0.3)))
  expect_equal(modes(0.1 * dist_poisson(3), global = TRUE), 0.2)
  expect_equal(mode_list(2 * dist_poisson(3)), list(c(4, 6)))
  expect_equal(mode_list((dist_poisson(3) - 3)^2), list(1))
  expect_equal(mode_list(floor(dist_normal(0, 2))), list(c(-1, 0)))
  expect_equal(mode_list(floor(dist_normal(0.5, 20))), list(0))
  expect_equal(mode_list(round(dist_normal(100, 1e4))), list(100))
  expect_equal(
    mode_list(dist_mixture(dist_degenerate(0.5), dist_degenerate(2), weights = c(0.3, 0.7))),
    list(2)
  )
  x <- dist_mixture(0.1 * dist_poisson(3.5), dist_degenerate(2.05), weights = c(0.7, 0.3))
  expect_equal(mode_list(x), list(c(0.3, 2.05)))
  expect_equal(modes(x, global = TRUE), 2.05)
})

test_that("Return types of modes()", {
  x <- c(dist_poisson(3), NA, dist_degenerate(5))
  expect_s3_class(modes(x), "vctrs_list_of")
  expect_identical(attr(modes(x), "ptype"), double())
  expect_equal(mode_list(x), list(c(2, 3), NA_real_, 5))
  expect_identical(modes(x, global = TRUE), c(2, NA, 5))

  expect_identical(modes(dist_poisson(3)[0], global = TRUE), double())
  expect_length(modes(dist_poisson(3)[0]), 0L)
  expect_s3_class(modes(dist_poisson(3)[0]), "vctrs_list_of")
  expect_equal(mode_list(dist_missing(2)), list(NA_real_, NA_real_))
  expect_identical(modes(dist_missing(2), global = TRUE), c(NA_real_, NA_real_))
  expect_identical(modes(dist_poisson(NA_real_), global = TRUE), NA_real_)

  # Values are numbers, as for median()
  expect_identical(modes(dist_degenerate(TRUE), global = TRUE), 1)
  expect_identical(modes(dist_degenerate("a"), global = TRUE), NA_real_)
  expect_identical(modes(dist_categorical(list(c(0.3, 0.7))), global = TRUE), NA_real_)
})

test_that("Return types of modes() for multivariate distributions", {
  x <- dist_degenerate(list(c(a = 1, b = 2), c(a = 3, b = 4)))
  expect_equal(modes(x), list(rbind(c(a = 1, b = 2)), rbind(c(a = 3, b = 4))))
  expect_equal(modes(x, global = TRUE), median(x))
  expect_equal(modes(c(x, NA), global = TRUE), median(c(x, NA)))
  expect_equal(modes(c(x, NA))[[3]], rbind(c(a = NA_real_, b = NA_real_)))
  expect_equal(modes(x[0], global = TRUE), median(x[0]))
  y <- c(dist_degenerate(5), dist_degenerate(list(c(1, 2))), NA)
  expect_equal(modes(y, global = TRUE), median(y))
  expect_equal(modes(y), list(5, rbind(c(1, 2)), NA_real_))

  expect_error(modes(dist_multinomial(3, list(c(0.3, 0.7)))), "multivariate `multinomial`")
})
