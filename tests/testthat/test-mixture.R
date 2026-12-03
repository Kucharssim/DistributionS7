testthat::test_that("Mixture construction works", {
  mix <- MixtureContinuous(list(Normal(0, 1), Normal(3, 0.5)))
  testthat::expect_equal(mix@weights@value, c(0.5, 0.5))
  testthat::expect_s3_class(mix@weights@support, "DistributionS7::Simplex")

  testthat::expect_error(MixtureContinuous(list(Normal(0, 1), Normal(3, 0.5)), weights = c(0.2, 0.3, 0.5)))
  testthat::expect_error(MixtureContinuous(list(Normal(0, 1), Normal(3, 0.5)), weights = c(0.5, 0.6)))
  testthat::expect_error(MixtureContinuous(list(Normal(0, 1))))
  testthat::expect_error(MixtureContinuous(list(Normal(0, 1), Binomial(10, 0.5))))
})

testthat::test_that("Mixture pdf/cdf/qf/rng work", {
  w <- c(0.7, 0.3)
  mix <- MixtureContinuous(list(Normal(0, 1), Normal(3, 0.5)), weights = w)
  x <- c(-2, 0, 1.5, 3, 5)

  dens <- w[1] * stats::dnorm(x, 0, 1) + w[2] * stats::dnorm(x, 3, 0.5)
  testthat::expect_equal(pdf(mix, x), dens)
  testthat::expect_equal(pdf(mix, x, log = TRUE), log(dens))

  prob <- w[1] * stats::pnorm(x, 0, 1) + w[2] * stats::pnorm(x, 3, 0.5)
  testthat::expect_equal(cdf(mix, x), prob)
  testthat::expect_equal(cdf(mix, x, lower.tail = FALSE), 1 - prob)
  testthat::expect_equal(cdf(mix, x, log.p = TRUE), log(prob))

  p <- c(0.01, 0.25, 0.5, 0.9, 0.99)
  testthat::expect_equal(cdf(mix, qf(mix, p)), p, tolerance = 1e-8)
  testthat::expect_equal(qf(mix, 1 - p, lower.tail = FALSE), qf(mix, p), tolerance = 1e-8)
  testthat::expect_equal(qf(mix, c(0, 1)), c(-Inf, Inf))

  x <- withr::with_seed(1, rng(mix, 1e4))
  testthat::expect_length(x, 1e4)
  testthat::expect_equal(mean(x), 0.7 * 0 + 0.3 * 3, tolerance = 0.05)
})

testthat::test_that("Mixture handles components with different supports", {
  mix <- MixtureContinuous(list(Exponential(lambda = 1), Normal(0, 1)), weights = c(0.5, 0.5))
  testthat::expect_equal(pdf(mix, -1), 0.5 * stats::dnorm(-1))
  testthat::expect_equal(cdf(mix, -1), 0.5 * stats::pnorm(-1))

  mix <- MixtureContinuous(list(Exponential(lambda = 1), Exponential(lambda = 2)))
  testthat::expect_equal(pdf(mix, -1), 0)
  testthat::expect_equal(pdf(mix, -1, log = TRUE), -Inf)
  testthat::expect_equal(support(mix)@min, 0)
})

testthat::test_that("Mixture moments work", {
  w <- c(0.7, 0.3)
  mix <- MixtureContinuous(list(Normal(0, 1), Normal(3, 0.5)), weights = w)

  m <- w[1] * 0 + w[2] * 3
  v <- w[1] * (1 + 0^2) + w[2] * (0.25 + 3^2) - m^2
  testthat::expect_equal(suppressMessages(expectation(mix)), m, tolerance = 1e-6)
  testthat::expect_equal(suppressMessages(variance(mix)), v, tolerance = 1e-6)
})
