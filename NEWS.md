# distributional (development version)

## New features

* Distributions can be unfurled into their variates with the subvec package.
  `subvec::unfurl_longer()` of a distribution vector gives a `class_variates` vector
  with one position per variate, which refers to the variate of its joint
  distribution (univariate distributions take one position). Subsetting the
  positions keeps the joint distributions, and `subvec::furl()` gives them
  back. Statistics give a value for each position: `mean()`, `variance()`,
  `median()`, `skewness()`, `kurtosis()`, `support()`, `hilo()` and `hdr()` of
  each variate, and `density()`, `log_density()`, `cdf()` and `quantile()` of
  each variate at its own point (a vector aligned with the positions, or a
  list of them for a data frame). `generate()` draws the variates of each
  distribution jointly. `subvec::unfurl_wider()` gives a data frame with a row
  for each distribution and a column for each variate, named by `variates()`.
  Missing distributions unfurl with as many variates as the others, if these
  agree. This adds subvec to Imports.
* The variates of a distribution can be arranged as an array, such as several
  measurements of each of several series, by giving `variates()` a list with
  the names of each dimension. Distributions then show their dimensions, such as
  `MVN[3,2]`. `subvec::unfurl_longer()` and `subvec::unfurl_wider()` unfurl one
  dimension into positions or columns, and `subvec::unfurl()` unfurls all of them
  into rows and columns. Positions which are slices of the array (such as one
  series) have the statistics of the joint distribution of their variates.
  Furling part of the array gives the joint distribution of its variates.
* Unfurled variates of `dist_multivariate_normal()` are shown with their index,
  mean and variance, such as `MVN[2](0, 1)` for the second variate.
* `marginals()` replaces each multivariate distribution
  with a bundle of its marginal distributions, removing the dependence between
  its variates. A bundle is the joint distribution of components which are
  independent of each other (each may be multivariate), printed as their
  product such as `N(1, 1) × N(2, 4)`. It keeps the number of distributions and
  of their variates, so it can be used on unfurled variates in place, and the
  univariate marginal distributions are `subvec::subvalues()` of the unfurled
  bundles. It supports multivariate normal, multivariate t, multinomial,
  Dirichlet, degenerate, sample, mixture and bundle distributions.
* Some of the variates of a bundle can be furled, giving the bundle of those
  components, and the variates of its univariate components have values of
  their own.
* Arithmetic, maths and summaries now work for unfurled variates, keeping the
  dependence between their positions. Dependent samples are computed draw by draw
  (as for the draws of `posterior::rvar()`), and sums, differences, `cumsum()`, `sum()` and
  rescaling of normal distributions are exact. Comparisons give the probability
  as a `dist_bernoulli()`, such as `v[2] > v[1]` (#27). Distributions repeated
  in an unfurled vector are independent of each other, such as two series with
  the same forecasts.
* `dist_sample()` accepts distributions, and draws a sample from each with
  `dist_sample(dist, times)`. Multivariate distributions are sampled jointly. It
  also accepts data frames of draws in a list, with a column for each variate, and
  arrays with several dimensions of variates, such as steps and variables.
* Added `dist_chain()`, for sequences where the distribution of each step depends
  on the steps before it, such as random walks, Markov chains, and the forecasts
  of ARIMA and ETS models. It is described by functions for the distribution of
  the next step and the change of state. Steps can be univariate or multivariate.
  Each chain is one multivariate distribution, and `subvec::unfurl_longer()`
  gives a vector with a position for each step, where `generate()` draws whole
  paths. The marginal distributions of the steps can be given with the `marginal`
  function, for exact statistics and `marginals()`. The steps are then shown
  as these distributions with an arrow, such as `→N(10, 2)` (#140).
* `dist_quantile()`, `dist_percentile()` and `dist_cdf()` gain options for how
  their grid is interpolated. `interpolate = "monotone"` uses a monotone cubic
  spline, with an exact density; `scale = "probit"` or `"logit"` interpolates
  in that scale of the probabilities; `tails = "linear"` extends the
  distribution beyond the grid; and `lower` and `upper` bound its support.
  With these options the c.d.f. and quantile function are exact inverses, and
  the mean and variance are integrals of the quantile function. The defaults
  keep the linear interpolation.
* Added `dist_censored()` for censoring a distribution to `[lower, upper]`.
  Unlike `dist_truncated()`, the probability outside the bounds is piled onto
  the bounds rather than renormalised, so `density()` at a finite bound gives
  the probability mass there (the censored likelihood). Censoring with
  `lower == upper` gives `dist_degenerate()`. Huberisation is the special
  case of censoring at both bounds.

## Improvements

* Added `modes()` to find the peaks of each distribution, or only the highest with
  `modes(global = TRUE)`.
* Added `is_dist_discrete()`, `is_dist_continuous()`, `is_dist_degenerate()` and
  `is_dist_multivariate()` to check the type of each distribution.
* Added `is_dist_unimodal()` and `is_dist_symmetric()` to check properties of each
  distribution, which are `NA` if not known. `is_dist_symmetric()` replaces
  `has_symmetry()`, which is deprecated. It is now correct for noncentral
  `dist_student_t()`, and for more truncated, transformed and mixture
  distributions.
* `hdr()` of unimodal distributions is faster and more accurate, as the shortest
  interval is found directly rather than from a grid of quantiles.
* `density()` of transformed distributions is faster for many values, as the
  derivative of the inverse is found for all of them together.
* `hilo()` of a univariate `hdr()` gives a `hilo` vector of the intervals in each
  region, with the probability in each interval if there are several.
* The coverage of `hdr()` is more accurate for skewed and multimodal
  distributions, and for sizes near 100.
* `support()` of `dist_wrap()`, and of distributions from other packages without a
  `support()` method, no longer changes the random seed.
* Arithmetic and maths functions of `dist_sample()` are now much faster for many
  distributions, as they are computed for all of the draws at once.
* Transformations of distributions with vectors of numbers (such as
  `log(dist_exponential(1) + 1:1000)`) are now computed together for all of the
  distributions, rather than separately for each number.
* Parameters of multivariate distributions (`dist_multivariate_normal()`,
  `dist_multivariate_t()`, `dist_dirichlet()`, `dist_multinomial()`,
  `dist_degenerate()` and `dist_sample()`) can be given as arrays with one
  distribution per row (such as an n x k matrix `mu` and an n x k x k array
  `sigma`) as well as lists, and are stored as arrays. Variate names are taken
  from the parameters' names (#170).
* Sums of independent distributions from these families now give their closed
  form rather than a numerical convolution: `dist_poisson()`,
  `dist_chisq()`, `dist_cauchy()` (including differences),
  `dist_binomial()` and `dist_negative_binomial()` with the same probability,
  and `dist_gamma()` and `dist_exponential()` with the same rate.
* Products and ratios of independent `dist_lognormal()` distributions are now
  supported, giving log-normal distributions.
* `density(log = TRUE)` of `dist_mixture()` is now computed from the log densities
  of its components, so it is no longer `-Inf` far into the tails where the
  density underflows to 0 (@robjhyndman, #165).
* Improved the performance of `density()` for `dist_multivariate_normal()` and
  `dist_multivariate_t()` (and mixtures of them) at many points, by evaluating
  all points of a distribution at once (@robjhyndman, #165).
* `dist_wrap()` now detects discrete distributions whose `r` function returns
  whole numbers as doubles (such as `extraDistr::rdunif()`), rather than only
  integers. Their `mean()` and `variance()` were 0. The new `discrete` argument
  declares whether the wrapped distribution is on the integers, if this isn't
  detected correctly (#175).
* `dist_mixture()` now accepts a list of distribution vectors, where each
  element has the components of one mixture. For example,
  `dist_mixture(list(x), weights = w)` is one mixture of all the distributions in
  `x`. This is the format given by `parameters()`, so the components of mixtures
  can be changed and combined again (#45, #113).
* The `weights` of `dist_mixture()` can now be different for each mixture, using
  a list or a matrix with a row for each mixture (#80). The default is now equal
  weights.
* Arithmetic with `dist_degenerate()` now treats it as a constant, so
  `dist_normal(1) + dist_degenerate(3)` is `dist_normal(4)` rather than a
  convolution. Values which aren't numbers are treated as degenerate
  distributions, so `dist_normal(1) + TRUE` is `dist_normal(2)`.
* Arithmetic with a missing value now gives a missing distribution, so
  `dist_normal() + NA` is no longer an error.
* `dist_degenerate()` now accepts values of any vector type (e.g. character),
  and a list of vectors for multivariate degenerate distributions (#169).
* `mean()` and `variance()` of transformed distributions (such as
  `mean(exp(x))` or `mean(x^2)`) are now computed accurately by numerical
  integration over the base distribution's quantile function (or by summing
  over the support of discrete distributions), replacing the second-order
  Taylor (delta method) approximation. This makes `mean(g(x))` a general
  expectation operator E[g(X)], including for non-monotonic `g`. Divergent
  expectations return `Inf`/`-Inf`, undefined ones return `NA`, and those
  that can't be computed accurately return `NA` with a warning. The returned
  values change for any non-linear transformation (#180).
* `mean()` and `variance()` of transformations with kinks, jumps, or heavy or
  infinite tails are computed for all of the distributions together, such as
  `mean(exp(dist_student_t(4, mu, 0.02)))`. They are also more accurate for
  transformations with jumps, such as `floor()`.
* The mean of a transformed distribution is now `Inf` when it diverges very far
  into the tail, such as `mean(exp(dist_student_t(30, 5, 0.02)))`. This was
  finite for more than about 5 degrees of freedom, depending on the scale, and
  infinite otherwise. This affects the mean forecasts of models with a log
  transformation and Student-t errors. Their `median()` is finite.
* `mean()` and `variance()` of transformations which are undefined for some
  values, such as `sqrt(dist_normal(5, 1))`, ignore these values if they are in
  the tails with a probability of at most 1e-4. This is the same as limiting the
  distribution with `dist_truncated()`. Otherwise they are `NA`, which can affect
  the point forecasts of models using a Box-Cox transformation with a negative
  `lambda`. Both give one warning for a vector of distributions, unless the
  probability is negligible.
* Non-monotonic transformations of continuous distributions, such as
  `dist_normal()^2`, `abs(dist_normal())` and `sin(dist_normal())`, now have a
  `cdf()`, `density()`, `quantile()` and `support()`, and so also `median()`,
  `hilo()`, `hdr()` and comparisons such as `x > 1`. These don't use the
  inverse of the transformation, and so also work for monotonic transformations
  without one, such as `floor(dist_normal())`. They are `NA` with a warning if
  they can't be computed accurately (see `?dist_transformed`).
* The `inverse` of `dist_transformed()` is now optional. It is only required for
  multivariate distributions, and for monotonic transformations of distributions
  with point masses that can't be found (such as some `dist_convolved()`).
* Distributions with point masses, such as `dist_inflated()`, `dist_sample()`,
  Tweedie and wrapped distributions, are now transformed and truncated by
  separating the point masses from the rest of the distribution. Their `cdf()`,
  `quantile()` and `support()` are now available for non-monotonic
  transformations, such as `(dist_inflated(dist_normal(), 0.2) - 1)^2`. The
  moments of transformed or truncated mixtures, inflated distributions and
  samples are also faster, and are exact for samples.
* Sums of distributions which all have point masses, such as two `dist_inflated()`,
  now keep the point masses of the sum rather than spreading them over a grid. The
  probability at the lower limit of the terms (such as a sum of zero-inflated
  distributions) is no longer lost.
* Comparisons such as `x < 1` and `x >= 1` now include the point masses of any
  distribution, such as a `dist_wrap()` with a point mass at 1.
* `mean()` of a truncated mixture is now `NA` rather than 0 if the bounds have too
  little probability to be computed.
* `cdf()`, `density()` and `quantile()` of a transformed distribution at many
  points now check its transformation once rather than for each point, which
  makes `cdf()` about 10 times faster at 2,000 points.
* Improved the performance of transformed distributions with many different
  transformations, such as the forecasts of many models.
* Improved the performance of evaluating a `dist_convolved()` at many values, by
  computing its convolution once.
* Distributions are now stored and computed on in a vectorised way using the
  vecvec package. A vector of distributions is held as one record vector per
  family, and every method (`density()`, `cdf()`, `quantile()`, `generate()`,
  `format()`, moments, `support()`, arithmetic, and so on) handles all
  distributions of a family in one call rather than looping over them one at a
  time. This makes working with long vectors of distributions much faster.
  This requires vecvec (>= 2.0.0).
* Arithmetic and mathematical functions on distributions (such as `x + 1`,
  `x * y` and `exp(x)`) are computed once for each family rather than once for
  each distribution.
* Arithmetic gives a missing result when either operand is missing, whichever
  side the missing distribution is on. `dist_normal(1:2) + dist_missing(2)` and
  `dist_missing(2) + dist_normal(1:2)` are both missing, where the first
  previously gave a convolution with a missing distribution.
* Arithmetic on an empty distribution vector now gives an empty distribution
  vector, such as `dist_normal(1:2)[0] + 1`.
* `as.character()` now works for distributions, and returns `format()`.
* `as.list()` now gives a list with one distribution for each element, so
  `lapply()` and similar functions also apply to each distribution.
* The ordering operators `<`, `<=`, `>` and `>=` between a distribution and a
  number, or between two (independent) distributions, now give a Bernoulli
  distribution of the probability that the comparison is true (#16). For
  example, `mean(dist_normal() > 1.96)` is 0.025. These previously returned a
  transformed distribution. The difference between `>=` and `>` (and `<` and
  `<=`) is the probability mass at the number, including the point masses of
  mixed distributions such as `dist_inflated(dist_normal(), 0.2)`, of
  mixtures of continuous and discrete distributions, and of quantile mixtures
  of discrete distributions. As in `ppois()`, a number
  within rounding error of an integer is treated as that integer, so that
  `0.1 * dist_poisson(3) >= 0.3` includes the mass at 3. See
  `?Ops.distribution`.
* `&`, `|` and `!` now combine Bernoulli distributions (such as the results of
  comparisons) as independent events, with logicals treated as certain events.
  For example `(x > 0) & (y > 0)` is a Bernoulli distribution of
  P(X > 0) P(Y > 0).
* `==` and `!=` now compare distributions by family and parameters, and give a
  logical vector. A number is compared as a `dist_degenerate()`, so
  `dist_degenerate(1) == 1` is `TRUE` and `dist_normal(1) == 1` is `FALSE`.
  They previously returned a transformed distribution. See
  `?Ops.distribution`.
* `generate()` is much faster for many distributions from the same family, as the
  values of `dist_normal()`, `dist_poisson()`, `dist_sample()`,
  `dist_categorical()`, `dist_multivariate_normal()`, `dist_multivariate_t()`,
  `dist_dirichlet()`, `dist_cdf()`, `dist_quantile()` and `dist_density()` are now
  drawn together. The draws for a given seed are
  unchanged, except for `dist_categorical()` with equal probabilities or with 200
  or more categories. `generate()` of multivariate normal and t distributions can
  now also have `times` of 0.
* `cdf()` and `quantile()` of `dist_cdf()`, `dist_quantile()` and
  `dist_density()`, and `density()` of `dist_density()`, are now much faster for
  many distributions or many points.
* `density()` of `dist_cdf()`, `dist_quantile()` and `dist_percentile()` is now
  exact, as the slope of the linearly interpolated CDF. It was a kernel density
  estimate from 1000 random draws, which changed with each call. The density is
  now constant between the given values, integrates to the probability that they
  cover, and doesn't use random numbers. Arguments for the kernel density
  estimate (such as `bw`) are deprecated and ignored.
* distributional now requires R >= 4.1.0.
* `c()` of many distributions is faster, and distributions from the same family
  are stored together even when they are not adjacent.
* `cdf()` and `quantile()` gain a `tail` argument (`"lower"` or `"upper"`).
  `cdf(x, q, tail = "upper")` gives the survival function P(X > q), and can be
  combined with `log = TRUE` (for example `-cdf(x, q, tail = "upper", log = TRUE)`
  is the cumulative hazard). Upper tail probabilities keep their precision
  where `1 - cdf()` would round to 0.
* Added closed-form `support()` methods for all parametric distributions,
  avoiding the slower numerical default that evaluates `quantile()`,
  `density()` and `generate()`. Degenerate parameterisations (such as
  `dist_binomial(n, 0)`, `dist_normal(mu, 0)` and `dist_uniform(a, a)`) now
  report a single point of support, and the closed upper bound of
  `dist_gev()` with `shape <= -1` is now identified.
* Added `support()` methods for `dist_truncated()` (the base support
  intersected with `[lower, upper]`), `dist_inflated()` (the base support
  widened to include the inflation point, keeping integer support when
  inflating at an integer) and `dist_missing()`.
* Added `dist_triangular()`.
* Added `dist_skew_normal()`, a normal distribution with a parameter for
  skewness.
* Added `dist_skew_t()`, a Student's t distribution with a parameter for
  skewness.
* Added `dist_gompertz()`, for lifetimes with an exponentially growing hazard.
* Added `dist_loglogistic()`. The `exp()` of a `dist_logistic()` is now a
  log-logistic distribution rather than a transformed distribution, and the
  `log()` of a log-logistic distribution is a `dist_logistic()`.
* Added `dist_power_exponential()`, the generalised normal (or generalised
  error) distribution, which has a parameter for the weight of its tails.
* Added `dist_asymmetric_laplace()`, a Laplace distribution whose tails decay at
  different rates.
* Added `dist_discrete_uniform()`, for equally likely integers.
* Added `dist_generalised_gamma()`, which includes the Gamma, Weibull,
  half-normal, Rayleigh, Maxwell and chi distributions.
* Added `dist_beta_binomial()`, for counts of successes that vary more than a
  `dist_binomial()` allows.
* Added `dist_poisson_binomial()`, for the number of successes in trials with
  different probabilities.

## Breaking changes

* `hdr()` now describes a region by its distribution and the log density at the
  region's boundary, rather than by lower and upper limits. This supports the
  joint region of multivariate distributions, which `hdr()` now returns. Use
  `hilo(hdr(x))` for the intervals of univariate regions, or
  `hdr(subvec::unfurl_longer(x))` for the region of each variate, instead of the `lower`
  and `upper` fields. `new_hdr()` now accepts `dist` and `log_threshold` in place
  of `lower` and `upper`.
* `hdr()` now includes all points which are as dense as the region's boundary, so
  the region of `dist_uniform()` is its whole support. Its intervals from
  `hilo(hdr(x))` still have the requested coverage, using the central points when
  all are equally dense.
* `dist_mixture()` now gives an error if the number of weights doesn't match the
  number of components, which previously gave an invalid mixture or repeated
  some of the components.
* A vector parameter of a multivariate distribution is now one distribution,
  so `dist_dirichlet(c(1, 2, 3))` is one 3-variate distribution rather than
  three 1-variate ones. A matrix is one distribution per row, so
  `dist_degenerate(<matrix>)` is multivariate (and `dist_sample(<matrix>)` a
  sample per row). Distributions of different dimensions from one call are
  kept apart as `c()` does, so their moments are listed rather than padded
  with `NA` (#170).
* Points (`at`, `q`) for multivariate distributions must now be a matrix with
  one column for each variate (such as `cdf(x, cbind(4, 4))`), or a list of
  such matrices. Bare vectors, deprecated in 0.9.0, are now an error, as is a
  matrix with the wrong number of columns or points for distributions with
  different numbers of variates.
* The class of a distribution is now an S7 class, so `class(x)` is
  `c("distributional::distribution", "distribution", "vecvec::vecvec", "S7_object")`.
  `inherits(x, "distribution")` and `is_distribution()` still work, but code
  that compares the whole class vector should be checked.
* `vctrs::vec_data()` and `unclass()` no longer give a list with one object for
  each distribution. Use `as.list()` to get the distributions individually.
* `dimnames()` and `dimnames<-()` for distributions are deprecated in favour of
  `variates()` and `variates<-()`. Names are set for every distribution in a
  vector, including those from different families.
* `parameters()` now returns one row for every distribution, with `NA` in the
  rows of missing distributions and in the columns of other families.
  Previously it errored when the vector contained a missing distribution.
* `min()`, `max()`, `range()` and `prod()` of distributions now give an error.
  They previously returned a distribution (for example `min(x)` returned the
  first element). The cumulative functions `cumsum()`, `cumprod()`, `cummax()`
  and `cummin()` also give an error, where `cumsum()` previously returned a
  transformed distribution. `sum()` still gives the distribution of the sum.
* `quantile()` of `dist_multivariate_t()` now gives the marginal quantiles of
  each variate by default, as for other multivariate distributions. The
  equicoordinate quantiles are still available with `kind = "equicoordinate"`.
  This also makes its `hilo()` the marginal interval of each variate, which was
  the same interval for every variate without the coverage of `size`.
* Arithmetic between distributions now always treats them as independent. The
  `*`, `/`, `^`, `%%` and `%/%` of two transformations of the same distribution
  were computed as one random variable, unlike `+` and `-`, and are now an error.
  For example, replace `exp(x) / (1 + exp(x))` with
  `dist_transformed(x, function(x) exp(x) / (1 + exp(x)))` (#198).
* Arithmetic and comparisons between `dist_sample()` distributions with different
  numbers of draws now give a warning, and randomly resample the smaller sample.
  Its draws were recycled in order, which was silent if the sizes were multiples.
  Samples with the same number of draws are still paired by position.
* The `sigma` of `dist_multivariate_normal()` and `dist_multivariate_t()` is now
  required. It was a variance of 1 for a single variate by default.

* `cdf()`, `density()` and `quantile()` of transformed distributions are now `NA`
  with a warning if the transformation is undefined with a probability of more than
  1e-4, such as for `log(dist_normal(2, 1))`. Its `cdf()` included the values
  which have no logarithm. This is consistent with `mean()` and `variance()`.
  Use `dist_truncated()` to limit the distribution to values with a defined
  transformation first. Smaller probabilities are ignored, by conditioning on
  the transformation being defined.

### Breaking changes for extension packages

Packages that define their own distribution families with `new_dist()` need to
update their methods. `new_dist()` keeps its signature, and see `?new_dist`,
`?class_distribution`, `?variates` and `vignette("broadcasting")` for details.

* Methods for a family (such as `density.dist_myfamily()`) are now called with
  a record holding `n` distributions of that family, rather than a single
  distribution, and must return a result of size `n`: a vector, a matrix with
  `n` rows, a list of length `n`, or a record of size `n`. Never assume
  `n == 1`.
* `x[["par"]]` and `x$par` now return a vector of length `n` rather than a
  single value. Fields that are lists (such as closures or parameters which
  differ in length between distributions) are always returned as a list of
  length `n`. A record is not a list, so `unclass(x)`, `names(x)` and
  `lapply(x, ...)` no longer give the parameters.
* `generate()` methods are called with a vector of `n` sizes in `times`, and
  must return a list of `n` vectors.
* `Math` methods for a family receive and must return whole records.
* Arithmetic between distributions now uses S7 methods of the operators, such as
  ``S7::method(`+`, list(class_foo, class_foo))`` where `class_foo` is
  `S7::new_S3_class("dist_foo")`. They dispatch on both operands, so closed
  forms can be added for any pair of families. Methods receive whole records
  (or a numeric vector) paired by position, and return a distribution vector.
  S3 `Ops` methods for a family continue to work. See `?Ops.distribution`.
* Families which wrap other distributions now store a `distribution` vector in
  their `dist` field, rather than a single `dist_*` object.
* `dist_horseshoe()` is now the heavy-tailed horseshoe distribution, with only the
  global scale `tau` as a parameter. The `lambda` argument is deprecated, as fixing the
  local scale gives a normal distribution. If used, `dist_normal(0, lambda * tau)` is
  returned with a warning. It also no longer needs the LaplacesDemon package.

## Bug fixes

* Non-monotonic transformations of any continuous distribution with a point mass
  (of more than about 1e-4) now give `NA` with a warning, including those of
  `dist_tweedie()`, `dist_wrap()` and families from other packages. The results
  could ignore the point mass, such as for a wrapped zero-inflated distribution.
* Indexing with a distribution, such as `x[x < 1]`, is now an error. It returned
  (or replaced) every element. This also affects `pmax()` and `pmin()`, which
  silently ignored the limits. Use `dist_transformed()` for these.
* `variance()` of `dist_quantile()`, `dist_percentile()` and `dist_cdf()` is now
  calculated exactly from the interpolated distribution. It was previously
  estimated from random draws, so it changed each time and could be very wrong
  or negative when the mean was large compared to the spread. The moments of their
  transformations (such as `exp(dist_quantile(x, p))`) need probabilities from 0 to
  1, or `tails = "linear"`, and are otherwise `NA`.
* `density()` and `cdf()` of transformations which are only monotonic where the
  distribution has mass, such as `dist_normal(10, 1)^2`, are no longer 0. Both
  limits of its support were `Inf`, and are now 0 and `Inf`.
* `density()` of non-monotonic transformations of continuous distributions, such
  as `dist_normal()^2`, now includes every point with the same transformed value.
  It only included one of them, so was too small.
* Transformations that are only non-monotonic in the tails, such as
  `dist_normal(2, 1)^2`, are no longer treated as monotonic (unless this has a
  probability of less than about 2e-4). For example,
  `quantile(dist_normal(2, 1)^2, 0.001)` was 1.19, and is now 0.0000858.
* `cdf()` and equicoordinate `quantile()` of `dist_multivariate_t()` with a
  non-zero `mu` are now those of the distribution given by `density()` and
  `generate()`, rather than of a noncentral t distribution.
* `likelihood()` and `log_likelihood()` of multivariate distributions now use
  each row of a sample as a draw, rather than each value. This previously gave
  an error, or a likelihood of 0 for `dist_multinomial()`. A sample which isn't
  a matrix with one column for each variate is now an error (#178).
* The default `mu` of `dist_multivariate_normal()` and `dist_multivariate_t()`
  is now zero for each variate of `sigma`, so distributions with more than one
  variate can be created from `sigma` alone (#181).
* `dist_wrap(package = )` no longer needs the package to be attached.
* `hdr()` of symmetric distributions which are less dense in the centre, such as
  `dist_beta(0.5, 0.5)`, no longer gives the central (least dense) interval.
* `hdr()` no longer errors for distributions with undefined skewness (such as
  `dist_f(2, 4)`), point masses (such as `dist_degenerate()`) and missing
  distributions. The region of a point mass is its point.
* `hdr()` with several values of `size` now gives a region for each size.
* `density()`, `cdf()`, `quantile()`, `generate()` and `mean()` of distributions
  truncated to their upper tail, such as `dist_truncated(dist_normal(), lower = 9)`,
  now use the upper tail probabilities of the base distribution. The c.d.f. is
  1 at these bounds, which gave infinite densities.
* `mean()`, `variance()` and `support()` of truncated missing distributions are
  now missing, rather than an error.
* Missing parameters are now accepted by all but a few families, such as
  `dist_poisson(NA)` and `dist_uniform(0, NA)`, rather than failing with
  "missing value where TRUE/FALSE needed". Their statistics are missing, as for
  `dist_normal(NA)`.
* `variance()` of truncated normal distributions now uses the closed form, as
  numerical integration could give negative values (#193).
* `mean()` and `variance()` of other truncated distributions, and of families
  without their own methods (such as `dist_wrap()` and `dist_gh()`), are now
  integrated over the quantiles rather than the density. This could miss where the
  distribution has mass, such as a mean of 0 for
  `dist_truncated(dist_student_t(10, 100, 1), lower = 0)`, and ignored the point
  masses of truncated inflated distributions and mixtures (#193). Infinite moments
  are now `Inf`, rather than missing.
* `mean()` and `variance()` of normal distributions truncated to a narrow interval
  or far into a tail, such as `dist_truncated(dist_normal(), lower = 40)`, are now
  accurate.
* `variance()` of truncated `dist_sample()` distributions is now the variance of
  the draws within the bounds.
* `quantile(tail = "upper")` of `dist_gh()` and `dist_gk()` no longer loses the
  precision of small probabilities, which gave infinite quantiles below 1e-16.
* `sum()` of several distribution vectors now adds all of them, rather than only
  the first, and `na.rm = TRUE` removes missing distributions (#191).
* Non-central `dist_student_t()` is no longer treated as symmetric, which gave
  an incorrect `hdr()` (#192).
* Arithmetic with `dist_sample()` as the left operand and a distribution of
  another family as the right operand no longer fails.
* `+x` now returns the distributions unchanged, rather than transforming them.
* `mean()` and `variance()` of truncated discrete distributions (such as
  `dist_truncated(dist_poisson(3), 1)`), and of other discrete distributions
  without their own methods, are now summed over the probability masses rather
  than approximated from 1000 quantiles. This is also much faster for vectors of
  truncated distributions. The approximation is still used when the sum doesn't
  converge within a few hundred thousand points, as for the variance of very
  heavy tailed distributions (#175).
* `quantile()` of `dist_logarithmic()` no longer runs forever for very small
  upper tail probabilities, such as
  `quantile(dist_logarithmic(0.95), 1e-15, tail = "upper")`. This also fixes
  `hdr()` of these distributions truncated to their upper tail. The upper tail
  `cdf()` of `dist_logarithmic()` is now precise for small probabilities (#175).
* `hdr()` of distributions on the integers (or logicals) is now the smallest
  set of points with probability of at least `size`, rather than interpolated
  on a grid of `n` quantiles as for a continuous density. `hdr(dist_poisson(3))`
  is now [0, 6], where it was [0, 9.5] (and [0, 11.4] with `n = 1e4`).
  Multimodal distributions give several intervals, and transformations of
  counts (including non-monotonic ones) enumerate the points of their base.
* `quantile()` and `hilo()` of `dist_multinomial()` and multivariate
  `dist_sample()` now support `kind = "equicoordinate"`, and it is an error for
  `dist_dirichlet()`. The `kind` was ignored, giving marginal quantiles.
* `hilo()` of distributions with different numbers of variates now
  gives a list, as for other statistics, rather than an error or intervals
  padded with missing values.
* `cdf()` of `dist_multinomial()` no longer exceeds 1 by rounding error.
* `cdf()` of multivariate `dist_sample()` is now the proportion of draws with
  every variate at or below `q`. It was the average of the `cdf()` of each
  variate.
* Equicoordinate `quantile()` of multivariate `dist_degenerate()` is now the
  largest variate, rather than the marginal quantiles.
* `hilo()` of multivariate distributions with several values of `size` now
  labels each interval with its own size.
* The `skewness()` of `dist_beta()` now uses the correct formula.
* `dist_multinomial()` and `dist_dirichlet()` `quantile()` now return the
  marginal quantiles of each variate.
* `density()` of `dist_multinomial()` now returns 0 when the counts do not sum
  to `size`.
* `quantile(x, p, log = TRUE)` no longer errors with "`q` must be a vector,
  not a function". A leftover argument check validated `q` (resolving to
  `base::q()`) instead of `p`.
* `quantile()` of ordered `dist_categorical()` is no longer off by one. It now
  returns the smallest category whose cumulative probability is at least `p`
  (e.g. `p = 0.3` with probabilities 0.2/0.3/0.5 now gives the second
  category), and `p = 0` now gives the first category instead of being
  dropped.
* `support()` of `dist_categorical()` no longer errors for unlabelled
  categories, which now have integer support `{1,2,...,k}`.
* `density()` of `dist_inflated()` now matches the documented density for
  continuous distributions, returning the probability mass `prob` at the
  inflation point rather than `prob + (1 - prob) * f(x)`. Point masses of the
  base distribution at the inflation point (such as from inflated, degenerate,
  mixture, truncated or transformed distributions) are now also included.
* Fixed gaps in the numerical fallbacks for distributions that implement only
  some of `density()`, `cdf()`, `quantile()` and `generate()`. Implementing
  any one of them now gives every other statistic:
  * `quantile()` inverts the `cdf()` with bracketed root finding
    (`stats::uniroot()`) instead of an imprecise `optim()` search starting at
    0, or uses sample quantiles when only `generate()` is available.
  * `cdf()` inverts `quantile()` or integrates `density()` when available,
    before resorting to Monte Carlo integration of `generate()`.
  * `mean()` and `variance()` integrate the quantile function when there is no
    `density()`, or use random draws when only `generate()` is available.
  * `hdr()` uses a kernel density estimate of random draws when there is no
    `density()`.
  * Distributions that implement none of these methods now give an
    informative error instead of recursing infinitely.
* `quantile()` of `dist_quantile()`, `dist_percentile()` and `dist_cdf()` no
  longer gives `NA` at the outermost probabilities due to floating point error,
  such as `quantile(x, 0.9, tail = "upper")` where the smallest probability is
  0.1. This also fixes `NA` in the `hilo()` of decreasing transformations.
* `dist_truncated()` now keeps the probability mass at the `lower` bound of
  discrete distributions, so that the truncated `density()`, `cdf()` and
  `quantile()` respect the documented closed support `[lower, upper]`.
  This now includes truncated zero-inflated count distributions.
  It also keeps the point mass at the `lower` bound of mixed distributions,
  so `cdf(dist_truncated(dist_inflated(dist_normal(), 0.2, 0), lower = 0), 0)`
  is now 1/3, where it was 0.
* `dist_gpd()` with `shape < 0` now has a consistent upper bound: `support()`
  only includes it when the density there is positive (`shape <= -1`), and
  `density()` now returns `1/scale` (`shape = -1`) or `Inf` (`shape < -1`)
  there instead of 0. The density near the upper bound is also computed
  without floating point cancellation.
* `cdf()` of a decreasing transformation of a discrete distribution now
  includes the probability mass at the threshold. `cdf(-dist_poisson(3), -2)`
  is now P(Y >= 2) = 0.80, where it was P(Y > 2) = 0.58.
* `density()` of a transformation of a discrete distribution is now the
  probability mass at the preimage, without the Jacobian of the inverse that
  is used for continuous distributions. `density(2 * dist_poisson(3), 4)` is
  now P(Y = 2) = 0.22, where it was half of that, and the `likelihood()` of
  transformed counts is now that of the counts.
* `quantile()` of a decreasing transformation of a discrete distribution is
  now correct at the probabilities of its support points, so that it inverts
  `cdf()`. At p = P(Y >= 2), `quantile(-dist_poisson(3), p)` is now -2, where
  it was -1.
* `hdr()` of a transformed distribution (such as `hdr(2 * dist_poisson(3))`)
  no longer errors with "Can't recycle input of size 512 to size 1".
* `support()` of a transformed discrete distribution no longer claims to be on
  the integers when the transformation doesn't map integers to integers, so
  `support(0.1 * dist_poisson(3))` is now `[0,Inf)` rather than `N0`. This
  also corrects truncating such distributions, which treated their bounds as
  integers. Integer support unbounded below now prints as `{...,-1,0}`, where
  `-dist_poisson(3)` printed as `{-Inf,-Inf,...,0}`.
* `cdf()`, `density()` and comparisons of a non-monotonic transformation of
  a distribution on the integers are now computed by summing over its
  support, rather than being `NA` (or, for `density()`, the mass of only one
  preimage). For example, `mean((dist_poisson(3) - 3)^2 >= 4)` is now 0.384,
  and `density((dist_poisson(3) - 3)^2, 4)` is P(Y = 1) + P(Y = 5) = 0.250,
  where it was P(Y = 5) = 0.101.
* `quantile()` of a non-monotonic transformation of a distribution on the
  integers is now found from its possible values and their probabilities,
  rather than being `NA`, as are `median()` and `hilo()`. For example,
  `median((dist_poisson(3) - 3)^2)` is 1.
* `cdf()` of a quantile mixture of discrete distributions (and so comparisons
  such as `x >= 3`) is now exact. The quantile function of such a mixture is
  a step function, which `uniroot()` inverted to an arbitrary point of the
  flat step. For an equal weight quantile mixture of `dist_poisson(3)` and
  `dist_poisson(5)`, `cdf(x, 3)` is now 0.423, where it was 0.375.
* `quantile()` of `dist_mixture()` is now much faster for many distributions or
  probabilities, and is accurate to rounding error rather than about 1e-4. It
  is now the smallest value for which the `cdf()` reaches the probability, so
  is exact for discrete components. For example, the median of an equal weight
  mixture of `dist_poisson(3)` and `dist_poisson(20)` is now 9, where it was
  8.99993. A mixture with a missing component gives `NA` rather than an error.
* `dist_mixture()` and the methods for mixtures are now much faster for vectors
  of many mixtures. Mixtures made from vectors of distributions also use much
  less memory, as each mixture now only holds its own parameters.
* `kurtosis()` of `dist_hypergeometric()` now gives the excess kurtosis, which
  was missing the numerator of its formula. For example,
  `kurtosis(dist_hypergeometric(100, 1, 10))` is now 5.21, where it was
  1.13e-09. It is `NaN` for point masses, such as when `k = 0`
  (@chenyangsu, #167).
* `skewness()` and `kurtosis()` of `dist_chisq()` now use `ncp`, as in the
  documented formulas. `skewness(dist_chisq(5, ncp = 2))` is now 1.15, where
  it was the central value 1.26. When `df = 0`, they were `Inf` and are now
  finite if `ncp > 0`, and `NaN` for the point mass `dist_chisq(0)`
  (@chenyangsu, #168).
* `cdf()`, `density()` and `support()` of `dist_transformed(dist_missing(), ...)`
  no longer give an error.
* `cdf()` and `density()` of transformations with an inverse for different values
  than those of the distribution, such as `dist_normal(-10, 1)^2` (as `sqrt()` is
  positive) and `sin(dist_normal(3, 0.1))`, are no longer 0 or 1. The inverse
  isn't used for these.

## Other changes

* The `type` argument of the `quantile()` method for `dist_sample()` is now
  numeric (one of the `stats::quantile()` types, default `7`).
* Seeded random draws from `generate()` may differ from previous versions for
  `dist_gpd()`, `dist_mixture()`, `dist_truncated()` and `dist_inflated()`,
  because they now generate all of their draws in a single vectorised call.
* `generate()` methods for custom distribution classes must return a list with
  one set of draws per distribution (a single distribution used to return the
  draws directly).

# distributional 0.9.0

## New features

* Added a `vignette("broadcasting")` to describe how statistics apply to vectors
  of distributions differently based on the form of the statistical operation's
  argument (scalar, vector, or list).
  
* Added `dist_density()`, a distribution characterised by the values of its
  probability density function at a set of points. This is useful for
  representing a distribution known only through its density, such as a kernel
  density estimate or a posterior evaluated over a grid.

* Added `dist_cdf()`, which describes a distribution by the cumulative
  probabilities at a set of values. Interpolation is done linearly, and the
  results are equivalent to `dist_quantile()` with swapped arguments.

* Added `dist_tweedie()`, for the Tweedie compound Poisson-Gamma
  distribution with power parameter in `(1, 2)`, using the `tweedieDistr`
  package (@StefanoDamato).

* Added `recursive` option for `parameters()`, which recursively extracts the
  parameters of inner distributions to return a flat data frame (#161).

* Added `recursive` option for `family()`, which identifies the families of
  distributions embedded within another (e.g. `dist_mixture()`) returning a
  nested list describing the full family tree (#110).
  
## Breaking changes

* `generate()`'s `times` argument no longer accepts length-n vectors, and 
  instead requires `times = list(c(...))` for consistency with other operations.

# distributional 0.8.1

## Bug fixes

* Conditionalised `chooseOpsMethod()` S3 registration so the package can load
  on R versions before 4.3.0 (#157).

# distributional 0.8.0

## New features

* `dist_mixture()` gains a `type` argument supporting both probability mixtures
  (`type = "probability"`, the default, existing behaviour) and quantile
  mixtures (`type = "quantile"`). A quantile mixture (Vincentization) defines
  the quantile function as a weighted average of the component quantile
  functions: Q(p) = sum(w_i * Q_i(p)). Its CDF and density are computed
  numerically from this quantile function.

* Added `dist_convolved()` for the distribution of the sum of two independent
  random variables, computed via FFT-based numerical convolution (#106).
  The `+` and `-` operators now automatically produce a `dist_convolved` object
  for distribution families without a known closed-form sum. Distributions with 
  known closed-form sums (e.g. `dist_normal(1, 2) + dist_normal(3, 1)`) continue
  to produce exact results.

* Added `dist_quantile()` as the primary interface for the quantile/percentile 
  distribution, accepting probabilities on the \[0, 1\] scale. 
  `dist_percentile()` is now an alias that accepts the \[0, 100\] scale (#116).

# distributional 0.7.1

## Improvements

* Non-finite boundaries for truncated distributions now use open brackets.
* Added vectorised `p` support in `quantile()` for inflated distributions (#151).

## Bug fixes

* Fixed `density()` error when multivariate distribution parameters contain names (#150).

# distributional 0.7.0

## Improvements

* Fixed default argument `sigma` for `dist_multivariate_normal()` (#118).
* Improved formatting of support regions for limited multivariate support regions.

## New features

### Probability distributions

* Added `dist_dirichlet()` for the Dirichlet distribution (#146).
* Added `dist_horseshoe()` for the Horseshoe distribution.

# distributional 0.6.0

Extensively updated documentation for each distribution to include additional details about the statistics associated with each distribution.

## New features

* Added `has_symmetry()` generic to identify if a distribution is symmetric.

### Probability distributions

* Added `dist_laplace()` for the Laplace distribution.
* Added `dist_multivariate_t()` for the multivariate t-distribution.

## Improvements

* Extended documentation for many distributions to include detailed 
  mathematical formulas for the statistics of each distribution (#141).
* `hdr()` now produces exact results for symmetric distributions (#123).
* `hdr()` uses more quantiles by default (512 -> 4096) for more accurate HDRs (#123).
* Transformed distributions now work better for monotonic increasing functions 
  when the domain of the untransformed distribution is R (#129).
* Added `cdf()` and `quantile()` methods for dist_categorical() distributions with
  ordered factors (#136).
* Added `support()` method for `dist_gpd()` distributions.
* Added `cdf()` method for `dist_multinomial()` distributions.

## Bug fixes

* Fixed `dist_gamma()` not allowing the `scale` parameter to be used (#132).
* Fixed `dist_negative_binomial()` calculation of skewness and kurtosis for p!=0.5.
* Fixed floating point issue that caused `dist_mixture()` to incorrectly throw an error when weights did sum to 1 (@statasaurus, #134)

## Breaking changes

* The `type` argument for `dist_multivariate_normal()`'s `quantile()` method 
  has been renamed to `kind` to avoid name clashes with `quantile.default()`.

# distributional 0.5.0

## New features

* `support()` now shows whether the interval of support is open or 
  closed (@venpopov, #97).
* Added default method for `cdf()` which estimates the CDF using Monte Carlo
  integration (@robjhyndman, #122).

### Probability distributions

* Added `dist_gk()` for g-and-k distributions.
* Added `dist_gh()` for g-and-h distributions.
* Added `dist_gev()` for the Generalised Extreme Value distribution and
  `dist_gpd()` for the Generalised Pareto distribution (@robjhyndman, #124).

## Improvements

* `dist_mixture()` now displays the components of the mixture when the output
  width is sufficiently wide (@statasaurus, #112).
* `generate()` now respects `dimnames()` for multivariate distributions.
* `dist_mixture()` now supports multivariate distributions (@robjhyndman, #122).

## Bug fixes

* Fixed error when using '-' as a unary operator on a distribution different from
 `dist_normal()` (@venpopov, #95)
* Density for transformed distributions now correctly gives 0 instead of NaNs for 
  values outside the support of the distribution (@venpopov, #97)
* Fixed `quantile()` and `cdf()` for transformed distributions with 
  monotonically decreasing transformations (#100).
* Fixed multivariate `dist_sample()` methods not structuring multivariate 
  results correctly as matrices.
* The `cdf()` method for `dist_multivariate_normal()` now gives the P(X <= q)
  rather than P(X > q) for consistency with all other `cdf()` methods.
* The `quantile()` method for `dist_multivariate_normal()` now correctly gives
  the boundaries when `p=0` or `p=1` when `type="equicoordinate"`.
* The `quantile()` method for `dist_multivariate_normal()` now only square roots
  the diagonal elements when `type="marginal"`.

# distributional 0.4.0

## Breaking changes

* All graphics related functionality has been removed from the package in favour
  of the ggdist (https://cran.r-project.org/package=ggdist) package. This
  breaking change was done to substantially reduce the package's dependencies,
  focusing the functionality on representing vectors of distributions.

# distributional 0.3.2

Small patch to resolve issues with CRAN checks.

## Bug fixes

* Fixed object structure resulting from transforming sample distributions (#81).
* Improved reliability of `quantile(<dist_mixture>)`.
* Defined `cdf(<dist_sample>)` as Pr(X <= x), not Pr(X < x).
* Fixed S3 generic argument name `p` for `log_quantile()`.

# distributional 0.3.1

## New features

* Add Math and Ops methods for sample distribution, which applies the functions
  directly to the samples.
* Added `mean` and `sd` as aliases for `mu` and `sigma` respectively in 
  `dist_normal()` and `dist_student_t()` to match arguments of the stats package
  interface (#76).
* Added `scale` argument for alternative specification for `dist_burr()` and
  `dist_gamma()`.

## Improvements

* Generics introduced by this package now allow `na.rm` and other parameters to
  be passed to distribution methods, even if these parameters aren't used. The
  package no longer checks the usage of `...` with the `ellipsis` package, if
  you'd like to check that all `...` are used, you can write your own wrapping
  functions.
* Lists of functions can now be used in `dist_transformed()`, allowing the
  transformation to differ for each distribution.
* `covariance()` and other matrix output functions of multivariate distributions
  now name the result using the distribution's dimension names.
* Improve handling of mixture distribution quantiles at boundaries {0,1}.

## Bug fixes

* Fixed issue with computing multiple values from a univariate distribution with
  named dimensions (#79).

# distributional 0.3.0

## New features

### Probability distributions

* Added `dist_categorical()` for the Categorical distribution.
* Added `dist_lognormal()` for the log-normal distribution. Mathematical 
  conversion shortcuts have also been added, so `exp(dist_normal())` produces
  `dist_lognormal()`.

### Generics

* Added `parameters()` generic for obtaining the distribution's parameters.
* Added `family(<distribution>)` for getting the distribution's family name.
* Added `covariance()` to return the covariance of a distribution.
* Added `support()` to identify the distribution's region of support (#8).
* Added `log_likelihood()` for computing the log-likelihood of observing a 
  sample from a distribution.
  
## Improvements

* `variance()` now always returns a variance. It will not default to providing
  a covariance matrix for matrices. This also applies to multivariate 
  distributions such as `dist_multivariate_normal()`. The covariance can now
  be obtained using the `covariance()` function.
* `dist_wrap()` can now search for distribution functions in any environment,
  not just packages. If the `package` argument is `NULL`, it will search the
  calling environment for the functions. You can also provide a package name as
  before, and additionally an arbitrary environment to this argument.
* `median()` methods will now ignore the `na.rm` option when it does not apply
  to that distribution type (#72).
* `dist_sample()` now allows for missing values to be stored. Note that 
  `density()`, `quantile()` and `cdf()` will remove these missing values by
  default. This behaviour can be changed with the `na.rm` argument.
* `<hilo>` objects now support non-numeric and multivariate distributions. 
  `<hilo>` vectors that have different bound types cannot be mixed (#74).
* Improved performance of default methods of `mean()` and `variance()`, which
  no longer use sampling based means and variances for univariate continuous
  distributions (#71, @mjskay)
* `dist_binomial()` distributions now return integers for `quantile()` and
  `generate()` methods.
* Added conditional examples for distributions using functions from supported
  packages.

## Bug fixes

* Fixed fallback `format()` function for distributions classes that have not
  defined this method (#67).

## Breaking changes

* `variance()` on a `dist_multivariate_normal()` will now return the diagonal
  instead of the complete variance-covariance matrix.
* `dist_bernoulli()` will now return logical values for `quantile()` and 
  `generate()`.

# distributional 0.2.2

## New features

* Added `is_distribution()` to identify if an object is a distribution.

## Improvements

* Improved NA structure of distributions, allowing it to work with `is.na()` and
  `vctrs` vector resizing / filling functionality.
* Added `as.character(<hilo>)` method, allowing datasets containing `hilo()`
  objects to be saved as a text file (#57).

## Bug fixes

* Fixed issue with `hdr()` range `size` incorrectly being treated as `100-size`,
  giving 5% ranges for 95% sizes and vice-versa (#61).

# distributional 0.2.1

A small performance and methods release. Some issues with truncated
distributions have been fixed, and some more distribution methods have been
added which improve performance of common tasks.

## New features

### Probability distributions

* Added `dist_missing()` for representing unknown or missing (NA) distributions.

## Improvements

* Documentation improvements.
* Added `cdf()` method for `dist_sample()` which uses the emperical cdf.
* `dist_mixture()` now preserves `dimnames()` if all distributions have the same
  `dimnames()`.
* Added `density()` and `generate()` methods for sample distributions.
* Added `skewness()` method for `dist_sample()`.
* Improved performance for truncated Normal and sample distributions (#49).
* Improved vectorisation of distribution methods.

## Bug fixes

* Fixed issue with computing the median of `dist_truncated()` distributions.
* Fixed format method for `dist_truncated()` distributions with no upper or 
  lower limit.
* Fixed issue with naming <hilo> objects giving an invalid structure. It now
  gives an informative error (#23).
* Fixed documentation for Negative Binomial distribution (#46).

# distributional 0.2.0

## New features

### Probability distributions

* Added `dist_wrap()` for wrapping distributions not yet added in the package.

### Methods

* Added `likelihood()` for computing the likelihood of observing a sample from a
  distribution.
* Added `skewness()` for computing the skewness of a distribution.
* Added `kurtosis()` for computing the kurtosis of a distribution.
* The `density()`, `cdf()` and `quantile()` methods now accept a `log` argument 
  which will use/return probabilities as log probabilities.
  
## Improvements

* Improved documentation for most distributions to include equations for the
  region of support, summary statistics, density functions and moments. This is
  the work of @alexpghayes in the `distributions3` package.
* Documentation improvements
* Added support for displaying distributions with `View()`.
* `hilo()` intervals can no longer be added to other intervals, as this is a
  common mistake when aggregating forecasts.
* Incremented `d` for `numDeriv::hessian()` when computing mean and variance of 
  transformed distributions.
  
## Deprecated features

* Graphics functionality provided by `autoplot.distribution()` is now deprecated
  in favour of using the `ggdist` package. The `ggdist` package allows 
  distributions produced by distributional to be used directly with ggplot2 as
  aesthetics.
  
# distributional 0.1.0

First release. 

## New features

### Object classes

* `distribution`: Distributions are represented in a vectorised format using the
  [vctrs](https://cran.r-project.org/package=vctrs) package. This makes 
  distributions suitable for inclusion in model prediction output. A 
  `distribution` is a container for distribution-specific S3 classes.
* `hilo`: Intervals are also stored in a vector. A `hilo` consists of a `lower`
  bound, `upper` bound, and confidence `level`. Each numerical element can be
  extracted using `$`, for example my_hilo$lower to obtain the lower bounds.
* `hdr`: Highest density regions are currently stored as lists of `hilo` values.
  This is an experimental feature, and is likely to be expanded upon in an
  upcoming release.

### Generic functions

Values of interest can be computed from the distribution using generic functions.
The first release provides 9 functions for interacting with distributions:

* `density()`: The probability density/mass function (equivalent to `d...()`).
* `cdf()`: The cumulative distribution function (equivalent to `p...()`).
* `generate()`: Random generation from the distribution (equivalent to `r...()`).
* `quantile()`: Compute quantiles of the distribution (equivalent to `q...()`).
* `hilo()`: Compute probability intervals of probability distribution(s).
* `hdr()`: Compute highest density regions of probability distribution(s).
* `mean()`: Obtain the mean(s) of probability distribution(s).
* `median()`: Obtain the median(s) of probability distribution(s).
* `variance()`: Obtain the variance(s) of probability distribution(s).

### Graphics

* Added an `autoplot()` method for visualising the probability density function
  ([`density()`]) or cumulative distribution function ([`cdf()`]) of one or more
  distribution.
* Added `geom_hilo_ribbon()` and `geom_hilo_linerange()` geometries for ggplot2.
  These geoms allow uncertainty to be shown graphically with `hilo()` intervals.

### Probability distributions

* Added 20 continuous probability distributions: 
  `dist_beta()`, `dist_burr()`, `dist_cauchy()`, `dist_chisq()`, 
  `dist_exponential()`, `dist_f()`, `dist_gamma()`, `dist_gumbel()`, 
  `dist_hypergeometric()`, `dist_inverse_exponential()`, `dist_inverse_gamma()`,
  `dist_inverse_gaussian()`, `dist_logistic()`, `dist_multivariate_normal()`, 
  `dist_normal()`, `dist_pareto()`, `dist_student_t()`, 
  `dist_studentized_range()`, `dist_uniform()`, `dist_weibull()`
* Added 8 discrete probability distributions: 
  `dist_bernoulli()`, `dist_binomial()`, `dist_geometric()`, 
  `dist_logarithmic()`, `dist_multinomial()`, `dist_negative_binomial()`,
  `dist_poisson()`, `dist_poisson_inverse_gaussian()`
* Added 3 miscellaneous probability distributions: 
  `dist_degenerate()`, `dist_percentile()`, `dist_sample()`

### Distribution modifiers

* Added `dist_inflated()` which inflates a specific value of a distribution by
  a given probability. This can be used to produce zero-inflated distributions.
* Added `dist_transformed()` for transforming distributions. This can be used
  to produce log distributions such as logNormal: 
  `dist_transformed(dist_normal(), transform = exp, inverse = log)`
* Added `dist_mixture()` for producing weighted mixtures of distributions.
* Added `dist_truncated()` to impose boundaries on a distribution's domain via
  truncation.
