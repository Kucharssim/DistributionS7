testthat::test_that("Distribution functions work", {
  n <- Normal(0, 1)

  testthat::expect_no_error(x <- rng(n, 100))
  testthat::expect_no_error(p <- rng(Uniform(0, 1), 100))

  testthat::expect_equal(pdf(n, x), dnorm(x))
  testthat::expect_equal(cdf(n, x), pnorm(x))
  testthat::expect_equal(qf (n, p), qnorm(p))
  testthat::expect_equal(likelihood(n, x, log=TRUE, factor=-2), -2*sum(dnorm(x, log=TRUE)))
})

testthat::test_that("Dynamic support works", {
  d <- Triangular(0, 1, 0.5)

  testthat::expect_false(d@support@numeric)
  testthat::expect_true(support(d)@numeric)
})

testthat::test_that("Parameter methods work", {
  d <- Normal(0, fixed(1))

  fixed <- parameter_properties(d, "fixed")
  testthat::expect_equal(fixed, list(mu=FALSE, sigma=TRUE))

  testthat::expect_equal(
    parameter_values(d),
    list(mu=0, sigma=1)
  )

  testthat::expect_equal(
    parameter_uvalues(d),
    list(mu=0, sigma=0)
  )

  parameter_values(d) <- list(mu=1)
  testthat::expect_equal(d@mu@value, 1)

})

testthat::test_that("distributions with jointly constrained parameters are validated", {
  testthat::expect_error(Uniform(min=3, max=1), "`min` must be smaller than `max`")
  testthat::expect_error(Uniform(min=1, max=1), "`min` must be smaller than `max`")
  testthat::expect_error(Triangular(a=2, b=1, c=1.5), "`a` \\(minimum\\) must be smaller than `b`")
  testthat::expect_error(Triangular(a=0, b=1, c=2), "`c` \\(mode\\) must be between")
  testthat::expect_error(Triangular(a=0, b=1, c=-1), "`c` \\(mode\\) must be between")
  testthat::expect_no_error(Triangular(a=0, b=1, c=0))

  # parameters are set at once, so intermediate invalid states do not fail the validation
  dist <- Uniform(min=0, max=1)
  parameter_values(dist) <- list(min=5, max=10)
  testthat::expect_equal(parameter_values(dist), list(min=5, max=10))
  testthat::expect_error(parameter_values(dist) <- list(min=20), "`min` must be smaller than `max`")

  x <- withr::with_seed(1, stats::runif(50, 5, 10))
  testthat::expect_equal(parameter_values(fit(Uniform(min=0, max=1), Mle(), x)), list(min=min(x), max=max(x)))

  y <- withr::with_seed(1, rng(Triangular(a=5, b=10, c=6), 200))
  fitted <- suppressMessages(fit(Triangular(a=0, b=1, c=0.5), Mle(), y))
  testthat::expect_lte(fitted@a@value, min(y))
  testthat::expect_gte(fitted@b@value, max(y))
})

testthat::test_that("`NegativeBinomial` moments match the probability mass function", {
  dist <- NegativeBinomial(p=0.3, k=4)
  x <- 0:2000
  p <- pdf(dist, x)
  m <- sum(x * p)
  v <- sum((x - m)^2 * p)

  testthat::expect_equal(expectation(dist), m)
  testthat::expect_equal(variance(dist), v)
  testthat::expect_equal(skewness(dist), sum((x - m)^3 * p) / v^1.5)
  testthat::expect_equal(excess_kurtosis(dist), sum((x - m)^4 * p) / v^2 - 3)
})
