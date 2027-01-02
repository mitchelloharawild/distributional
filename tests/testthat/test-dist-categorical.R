test_that("Categorical distribution", {
  dist <- dist_categorical(list(c(0.4, 0.2, 0.3, 0.1)))

  expect_equal(format(dist), "Categorical[4]")

  # quantiles
  expect_true(all(is.na(quantile(dist, 0.5))))
  expect_true(all(is.na(quantile(dist, 0.2))))
  expect_equal(quantile(dist, c(0.1, 0.9)), list(c(NA_real_, NA_real_)))

  # pdf
  expect_equal(density(dist, -1), NA_real_)
  expect_equal(density(dist, 0), NA_real_)
  expect_equal(density(dist, 1), 0.4)
  expect_equal(density(dist, 2), 0.2)
  expect_equal(density(dist, 5), NA_real_)
  expect_equal(density(dist, 3:5), list(c(0.3, 0.1, NA_real_)))

  # cdf
  expect_true(all(is.na(cdf(dist, 1))))
  expect_equal(cdf(dist, 1:2), list(c(NA_real_, NA_real_)))

  # stats
  expect_true(all(is.na(mean(dist))))
  expect_true(all(is.na(variance(dist))))
})

test_that("Categorical distribution with several distributions", {
  dist <- dist_categorical(list(c(0.2, 0.8), c(0.5, 0.5), c(0.1, 0.3, 0.6)))

  expect_equal(
    format(dist),
    c("Categorical[2]", "Categorical[2]", "Categorical[3]")
  )

  # Each point is paired with its own distribution
  expect_equal(density(dist, 2), c(0.8, 0.5, 0.3))
  expect_equal(density(dist, 3), c(NA, NA, 0.6))
  expect_equal(density(dist, 1:3)[[3]], c(0.1, 0.3, 0.6))
  expect_equal(density(dist, 1:3)[[1]], c(0.2, 0.8, NA))
  expect_equal(density(dist, list(1, 3))[[1]], c(0.2, 0.5, 0.1))
  expect_equal(density(dist, list(1, 3))[[2]], c(NA, NA, 0.6))

  # Unordered
  expect_equal(unname(quantile(dist, 0.5)), rep(NA_real_, 3))
  expect_equal(mean(dist), rep(NA_real_, 3))
  expect_equal(variance(dist), rep(NA_real_, 3))

  # Generate
  set.seed(1)
  z <- generate(dist, 20)
  expect_length(z, 3)
  expect_true(all(z[[1]] %in% 1:2) && all(z[[3]] %in% 1:3))
  expect_equal(lengths(z), rep(20L, 3))
  expect_equal(lengths(generate(dist, list(1:3))), 1:3)
})

test_that("Categorical distribution with outcomes", {
  dist <- dist_categorical(
    list(c(0.2, 0.8), c(0.5, 0.3, 0.2)),
    list(c("a", "b"), c("x", "y", "z"))
  )
  expect_equal(density(dist, "b"), c(0.8, NA))
  expect_equal(density(dist, list("a", "y"))[[2]], c(NA, 0.3))
  expect_equal(density(dist, c("a", "z"))[[2]], c(NA, 0.2))
  set.seed(1)
  z <- generate(dist, 10)
  expect_true(all(z[[1]] %in% c("a", "b")) && all(z[[2]] %in% c("x", "y", "z")))

  # Ordered outcomes with different numbers of categories
  dist <- dist_categorical(
    list(c(0.2, 0.3, 0.5), c(0.5, 0.5)),
    list(factor(c("a", "b", "c"), ordered = TRUE), factor(c("a", "b"), ordered = TRUE))
  )
  expect_equal(cdf(dist, "b"), c(0.5, 1))
  expect_equal(cdf(dist, "b", tail = "upper"), c(0.5, 0))
  expect_equal(cdf(dist, "c"), c(1, NA))
  expect_equal(as.character(quantile(dist, 0.6)), c("c", "b"))
  expect_equal(as.character(quantile(dist, 0.2)), c("a", "a"))
  expect_equal(as.character(quantile(dist, 0.2, tail = "upper")), c("c", "b"))

  # A mix of ordered and unordered
  dist <- dist_categorical(
    list(c(0.2, 0.8), c(0.5, 0.5)),
    list(factor(c("a", "b"), ordered = TRUE), c("x", "y"))
  )
  expect_equal(cdf(dist, "a"), c(0.2, NA))
})

test_that("generate() of categorical distributions draws in the same order as a loop", {
  prob <- list(c(0.2, 0, 0.8), 1, c(0.1, 0.5, 0.15, 0.25))
  times <- c(30L, 0L, 20L)
  set.seed(1)
  g <- generate(dist_categorical(prob), list(times))
  set.seed(1)
  z <- lapply(1:3, function(i) sample.int(length(prob[[i]]), times[i], replace = TRUE, prob = prob[[i]]))
  expect_identical(g, z)

  # Outcomes keep their type, whether or not they are shared
  o <- list(factor(c("a", "b", "c")), factor("d"), factor(c("e", "f", "g", "h")))
  set.seed(1)
  expect_identical(generate(dist_categorical(prob, o), list(times)), Map(function(o, z) o[z], o, z))
  shared <- factor(c("a", "b", "c"))
  g <- generate(dist_categorical(list(c(0, 0, 1), c(1, 0, 0)), list(shared)), 2)
  expect_identical(g, list(shared[c(3, 3)], shared[c(1, 1)]))

  # Frequencies, including of ties
  set.seed(1)
  g <- generate(dist_categorical(list(rep(0.25, 4), c(0.1, 0.6, 0.3))), 1e5)
  expect_equal(tabulate(g[[1]], 4) / 1e5, rep(0.25, 4), tolerance = 0.02)
  expect_equal(tabulate(g[[2]], 3) / 1e5, c(0.1, 0.6, 0.3), tolerance = 0.02)

  expect_error(generate(dist_categorical(list(c(NA, 1))), 1), "must be non-negative and not missing")
})

test_that("Ordered categorical quantile is the generalised inverse of the cdf", {
  dist <- dist_categorical(list(c(0.2, 0.3, 0.5)), list(ordered(c("a", "b", "c"))))
  lv <- ordered(c("a", "b", "c"))

  expect_equal(quantile(dist, 0.3), lv[2])
  expect_equal(
    quantile(dist, c(0, 0.1, 0.2, 0.3, 0.5, 0.6, 1)),
    list(lv[c(1, 1, 1, 2, 2, 3, 3)])
  )
  expect_equal(quantile(dist, c(-0.1, 1.1)), list(lv[c(NA_integer_, NA_integer_)]))

  # quantile(cdf(x)) recovers x
  expect_equal(quantile(dist, cdf(dist, c("a", "b", "c"))[[1]]), list(lv))
})

test_that("Ordered categorical cdf accepts factor q", {
  dist <- dist_categorical(list(c(0.2, 0.3, 0.5)), list(ordered(c("a", "b", "c"))))
  lv <- ordered(c("a", "b", "c"))

  expect_equal(cdf(dist, lv), list(c(0.2, 0.5, 1)))
  expect_equal(cdf(dist, c("a", "b", "c")), list(c(0.2, 0.5, 1)))
  expect_equal(cdf(dist, lv[2]), 0.5)
  # Matched on labels, regardless of the factor's levels
  expect_equal(cdf(dist, factor(c("a", "c"))), list(c(0.2, 1)))
  expect_equal(
    cdf(dist, ordered(c("a", "b", "c"), levels = c("c", "b", "a"))),
    list(c(0.2, 0.5, 1))
  )
  expect_equal(
    cdf(dist, ordered(c("a", "d"), levels = c("a", "b", "c", "d"))),
    list(c(0.2, NA))
  )

  # Round-trip using the factor output of quantile() directly
  q <- quantile(dist, c(0.1, 0.3, 0.9))[[1]]
  expect_equal(q, lv)
  expect_equal(cdf(dist, q), list(c(0.2, 0.5, 1)))
  expect_equal(quantile(dist, cdf(dist, q)[[1]]), list(q))
})

test_that("Categorical support", {
  s <- support(c(
    dist_categorical(list(c(0.2, 0.3, 0.5))),
    dist_categorical(list(c(0.2, 0.3, 0.5)), list(ordered(c("a", "b", "c")))),
    dist_categorical(list(c(0.2, 0.3, 0.5)), list(c("a", "b", "c")))
  ))
  expect_equal(unname(format(s)), c("{1,2,...,3}", "ord", "chr"))
  expect_equal(vctrs::field(s, "lim")[[1]], c(1L, 3L))
  expect_equal(vctrs::field(s, "lim")[[2]], ordered(c("a", "b", "c")))
  expect_equal(vctrs::field(s, "lim")[[3]], c("a", "b", "c"))
})
