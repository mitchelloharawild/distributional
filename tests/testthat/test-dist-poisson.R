test_that("generate() of Poisson distributions draws in the same order as a loop", {
  l <- c(1, 50, 5)
  times <- c(3L, 0L, 1L)
  set.seed(1)
  g <- generate(dist_poisson(l), list(times))
  set.seed(1)
  expect_identical(g, lapply(1:3, function(i) rpois(times[i], l[i])))
})
