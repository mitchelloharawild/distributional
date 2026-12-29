test_that("Density distribution", {
  at <- seq(-6, 6, by = 0.005)
  dist <- dist_density(list(at), list(dnorm(at)))

  expect_equal(format(dist), "density[2401]")

  # pdf
  expect_equal(density(dist, 0), dnorm(0))
  expect_equal(density(dist, c(-1, 0.5))[[1]], dnorm(c(-1, 0.5)))

  # cdf
  expect_equal(cdf(dist, 1.96), pnorm(1.96), tolerance = 1e-5)
  expect_equal(cdf(dist, c(-1, 0))[[1]], pnorm(c(-1, 0)), tolerance = 1e-5)

  # quantiles
  expect_equal(quantile(dist, 0.975), qnorm(0.975), tolerance = 1e-5)

  # stats
  expect_equal(mean(dist), 0)
  expect_equal(variance(dist), 1, tolerance = 1e-5)
  expect_equal(median(dist), 0)
})

test_that("the density is exactly interpolated and standardised", {
  dist <- dist_density(list(c(0, 1, 2)), list(c(0, 1, 0)))

  # Standardised to integrate to one (the input integrates to 1 already)
  expect_equal(density(dist, c(0, 0.5, 1, 1.5, 2))[[1]], c(0, 0.5, 1, 0.5, 0))

  # The density is zero beyond the tabulated values, not NA
  expect_equal(density(dist, c(-1, 3))[[1]], c(0, 0))
  expect_equal(density(dist, NA_real_), NA_real_)

  # Unlike `dist_quantile()`, evaluating a single point works and is exact
  expect_equal(density(dist, 1), 1)
  expect_equal(density(dist, 1), density(dist, 1))

  # An unstandardised density is rescaled, with a warning when far from one
  expect_warning(
    scaled <- dist_density(list(c(0, 1)), list(c(2, 2))),
    "integrates to 2"
  )
  expect_equal(density(scaled, 0.5), 1)

  # Small deviations (such as a grid missing a little tail mass) are silent
  expect_silent(dist_density(list(c(0, 1)), list(c(0.995, 0.995))))
})

test_that("moments of piecewise linear densities are exact", {
  # Uniform on [0,1]
  unif <- dist_density(list(c(0, 1)), list(c(1, 1)))
  expect_identical(mean(unif), 0.5)
  expect_equal(variance(unif), 1/12)
  expect_equal(cdf(unif, 0.25), 0.25)
  expect_equal(quantile(unif, 0.25), 0.25)

  # Triangular on [0,2] with the peak at 0
  tri <- dist_density(list(c(0, 2)), list(c(1, 0)))
  expect_equal(mean(tri), 2/3)
  expect_equal(variance(tri), 2/9)

  # Symmetric triangular on [0,2], compared against its closed form
  sym <- dist_density(list(c(0, 1, 2)), list(c(0, 1, 0)))
  expect_equal(mean(sym), 1)
  expect_equal(variance(sym), 1/6)
})

test_that("skewness and kurtosis of piecewise linear densities are exact", {
  # Uniform on [0,1]
  unif <- dist_density(list(c(0, 1)), list(c(1, 1)))
  expect_equal(skewness(unif), 0)
  expect_equal(kurtosis(unif), -6/5)

  # Triangular on [0,2] with the peak at 0, compared against its closed form
  tri <- dist_density(list(c(0, 2)), list(c(1, 0)))
  expect_equal(skewness(tri), 2 * sqrt(2) / 5)
  # Excess kurtosis of any (non-degenerate) triangular distribution is -3/5
  expect_equal(kurtosis(tri), -3/5)

  # Symmetric triangular on [0,2] has no skew, but the same kurtosis
  sym <- dist_density(list(c(0, 1, 2)), list(c(0, 1, 0)))
  expect_equal(skewness(sym), 0)
  expect_equal(kurtosis(sym), -3/5)

  # Cross-check against a fine grid approximation of a normal and an
  # exponential, whose skewness and kurtosis are known exactly
  at <- seq(-6, 6, by = 0.005)
  norm <- dist_density(list(at), list(dnorm(at)))
  expect_equal(skewness(norm), 0, tolerance = 1e-5)
  expect_equal(kurtosis(norm), 0, tolerance = 1e-5)

  at <- seq(0, 30, by = 0.005)
  exp <- dist_density(list(at), list(dexp(at)))
  expect_equal(skewness(exp), 2, tolerance = 1e-4)
  expect_equal(kurtosis(exp), 6, tolerance = 1e-4)
})

test_that("the quantile function inverts the cdf", {
  at <- seq(-6, 6, by = 0.005)
  dist <- dist_density(list(at), list(dnorm(at)))

  p <- seq(0.0005, 0.9995, length.out = 257)
  expect_equal(cdf(dist, quantile(dist, p)[[1]])[[1]], p)

  # Also for a density with a non-constant slope within each interval
  tri <- dist_density(list(c(0, 1, 2)), list(c(0, 1, 0)))
  expect_equal(cdf(tri, quantile(tri, p)[[1]])[[1]], p)
  expect_equal(quantile(tri, 0.5), 1)
})

test_that("evaluation beyond the tabulated values", {
  dist <- dist_density(list(c(0, 1)), list(c(1, 1)))

  expect_equal(cdf(dist, c(-1, 0, 1, 2))[[1]], c(0, 0, 1, 1))
  expect_equal(cdf(dist, NA_real_), NA_real_)

  expect_equal(quantile(dist, c(0, 1))[[1]], c(0, 1))
  expect_equal(quantile(dist, c(-0.1, 1.1))[[1]], c(NaN, NaN))
  expect_equal(quantile(dist, NA_real_), NA_real_)

})

test_that("support of a density distribution", {
  # A density which is non-zero at its limits is closed there
  unif <- support(dist_density(list(c(0, 1)), list(c(1, 1))))
  expect_equal(field(unif, "lim")[[1]], c(0, 1))
  expect_equal(field(unif, "closed")[[1]], c(TRUE, TRUE))
  expect_equal(format(unif), "[0,1]")

  # A density which decays to zero is open at its limits
  at <- seq(-6, 6, by = 0.01)
  norm <- support(dist_density(list(at), list(dnorm(at))))
  expect_equal(field(norm, "lim")[[1]], c(-6, 6))
  expect_equal(field(norm, "closed")[[1]], c(FALSE, FALSE))
})

test_that("generating from a density distribution", {
  at <- seq(-6, 6, by = 0.005)
  dist <- dist_density(list(at), list(dnorm(at)))

  set.seed(0)
  r <- generate(dist, 10000)[[1]]
  expect_length(r, 10000)
  expect_equal(mean(r), 0, tolerance = 0.05)
  expect_equal(sd(r), 1, tolerance = 0.05)
  expect_true(all(r >= -6 & r <= 6))
})

test_that("density distributions are vectorised", {
  dist <- dist_density(list(c(0, 1), c(0, 2)), list(c(1, 1), c(1, 0)))

  expect_length(dist, 2L)
  expect_equal(format(dist), c("density[2]", "density[2]"))
  expect_equal(mean(dist), c(0.5, 2/3))
  # The second density interpolates from f(0) = 1 down to f(2) = 0
  expect_equal(density(dist, 0.5), c(1, 0.75))
})

test_that("invalid tabulated densities are rejected", {
  expect_error(
    dist_density(list(c(0, 1, 2)), list(c(1, 1))),
    "must be the same length"
  )
  expect_error(dist_density(list(1), list(1)), "At least two values")
  expect_error(dist_density(list(c(0, NA)), list(c(1, 1))), "must not be missing")
  expect_error(dist_density(list(c(0, 1)), list(c(-1, 1))), "must not be negative")
  expect_error(dist_density(list(c(0, 0)), list(c(1, 1))), "must not contain duplicates")
  expect_error(dist_density(list(c(0, 1)), list(c(0, 0))), "must not all be zero")
})

test_that("unsorted values are sorted", {
  sorted <- dist_density(list(c(0, 1, 2)), list(c(0, 1, 0)))
  unsorted <- dist_density(list(c(2, 0, 1)), list(c(0, 0, 1)))

  expect_equal(density(unsorted, 0.5), density(sorted, 0.5))
  expect_equal(mean(unsorted), mean(sorted))
})

test_that("density distributions with grids of different lengths", {
  x1 <- seq(-6, 6, by = 0.1)
  x2 <- seq(-8, 10, by = 0.25)
  x3 <- c(0, 1, 2)
  dist <- dist_density(
    list(x1, x2, x3), list(dnorm(x1), dnorm(x2, 1, 2), c(0, 1, 0))
  )

  expect_equal(format(dist), c("density[121]", "density[73]", "density[3]"))
  expect_equal(density(dist, list(c(0, 1, 1)))[[1]], c(dnorm(0), dnorm(1, 1, 2), 1), tolerance = 1e-3)
  expect_equal(cdf(dist, list(c(0, 1, 1)))[[1]], c(0.5, 0.5, 0.5), tolerance = 1e-3)
  expect_equal(cdf(dist, 1, tail = "upper"), 1 - cdf(dist, 1))
  expect_equal(quantile(dist, 0.5), c(0, 1, 1), tolerance = 1e-3)
  expect_equal(mean(dist), c(0, 1, 1), tolerance = 1e-3)
  expect_equal(variance(dist), c(1, 4, 1/6), tolerance = 0.05)

  # Each element is the same as when it is computed alone
  expect_equal(mean(dist[2]), mean(dist)[2])
  expect_equal(cdf(dist[3], 0.5), cdf(dist, 0.5)[3])

  s <- support(dist)
  expect_equal(vctrs::field(s, "lim")[2], list(c(-8, 10)))

  set.seed(1)
  g <- generate(dist, list(c(3, 2, 4)))
  expect_equal(lengths(g), c(3, 2, 4))
  expect_true(all(g[[3]] >= 0 & g[[3]] <= 2))
})

test_that("generate() of density distributions gives the quantiles of uniform draws", {
  # Different lengths, and intervals without any probability
  dist <- dist_density(
    list(c(0, 1), c(0, 1, 2, 3, 4), c(-5, 0, 10), c(1, 2, 3)),
    list(c(1, 1), c(0, 0.5, 0, 0, 1), c(0, 2 / 15, 0), c(0, 1, 0))
  )
  times <- c(5L, 50L, 1L, 20L)
  set.seed(1)
  g <- generate(dist, list(times))
  set.seed(1)
  expect_equal(g, lapply(1:4, function(i) quantile(dist[i], runif(times[i]))[[1]]))
  expect_equal(lengths(generate(dist, list(c(2, 0, 0, 1)))), c(2L, 0L, 0L, 1L))
})

test_that("density distributions give the same results for many points and distributions", {
  x <- list(c(0, 1), c(0, 1, 2, 3, 4), c(-5, 0, 10), c(-5, 0, 10))
  f <- list(c(1, 1), c(0, 0.5, 0, 0, 0.5) / 0.75, c(0, 2 / 15, 0), c(0, 2 / 15, 0))
  dist <- dist_density(x, f)
  q <- c(-Inf, -5, -1, 0, 0.5, 2.5, 3.7, 4, 10, Inf, NA)
  p <- c(-0.1, 0, 0.2, 2 / 3, 0.9, 1, 1.1, NA)

  expect_equal(density(dist, q), lapply(1:4, function(i) {
    d <- approx(x[[i]], f[[i]], q)$y
    ifelse(is.na(d) & !is.na(q), 0, d)
  }))
  each <- function(g, at) lapply(1:4, function(i) vapply(at, function(a) g(dist[i], a), 1))
  expect_equal(cdf(dist, q), each(cdf, q))
  expect_equal(quantile(dist, p), each(quantile, p))
  expect_equal(cdf(dist, q, tail = "upper"), lapply(cdf(dist, q), function(p) 1 - p))

  # The CDF is the integral of the density
  area <- integrate(function(at) density(dist[2], at)[[1]], 0, 3.7, subdivisions = 1000)$value
  expect_equal(cdf(dist[2], 3.7), area, tolerance = 1e-4)
  expect_equal(cdf(dist[3], quantile(dist[3], c(0.2, 0.9))[[1]])[[1]], c(0.2, 0.9))
  expect_equal(cdf(dist, c(0, 20))[[3]], c(1 / 3, 1))
})
