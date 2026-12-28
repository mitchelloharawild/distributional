test_that("hilo", {
  # defaults
  hl <- new_hilo()
  expect_length(hl, 0)

  # display
  expect_output(print(hl), "<hilo\\[0\\]>")
  expect_output(print(new_hilo(0,1,95)), "\\[0, 1\\]95")

  dist <- dist_normal()

  # hilo.distribution
  hl <- hilo(dist, 95)
  expect_length(hl, 1)
  expect_equal(hl, new_hilo(qnorm(0.025), qnorm(0.975), 95))

  # vec_math.hilo
  expect_equal(is.na(hl), FALSE)
  expect_equal(is.nan(hl), FALSE)

  # vec_arith.hilo
  expect_equal(
    hl*3+1,
    new_hilo(qnorm(0.025)*3+1, qnorm(0.975)*3+1, 95)
  )
  expect_equal(-hl, hl)
  expect_equal(-3*hl, hl/(1/3))
})

test_that("hilo() tail probabilities are exact at quantile boundaries", {
  p <- dist_percentile(list(c(1, 2, 4)), percentile = list(c(10, 50, 90)))
  expect_equal(hilo(p, 80), new_hilo(1, 4, 80))
  expect_false(anyNA(unlist(vec_data(hilo(p, 80)))))
})

test_that("hilo() of multivariate distributions with several sizes", {
  d <- dist_multivariate_normal(mu = list(c(1, 2)), sigma = list(diag(2)))
  h <- hilo(d, c(50, 80))[[1]]
  expect_equal(h[[1]], c(hilo(dist_normal(1), 50), hilo(dist_normal(1), 80)))
  expect_equal(h[[2]], c(hilo(dist_normal(2), 50), hilo(dist_normal(2), 80)))
})
