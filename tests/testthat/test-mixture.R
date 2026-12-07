testthat::test_that("Mixture construction works", {
  mix <- MixtureContinuous(Normal(0, 1), Normal(3, 0.5))
  testthat::expect_equal(mix@weights@value, c(0.5, 0.5))
  testthat::expect_s3_class(mix@weights@support, "DistributionS7::Simplex")

  testthat::expect_error(MixtureContinuous(Normal(0, 1), Normal(3, 0.5), weights = c(0.2, 0.3, 0.5)))
  testthat::expect_error(MixtureContinuous(Normal(0, 1), Normal(3, 0.5), weights = c(0.5, 0.6)))
  testthat::expect_error(MixtureContinuous(Normal(0, 1)))
  testthat::expect_error(MixtureContinuous(Normal(0, 1), Binomial(10, 0.5)))
})

testthat::test_that("Mixture pdf/cdf/qf/rng work", {
  w <- c(0.7, 0.3)
  mix <- MixtureContinuous(Normal(0, 1), Normal(3, 0.5), weights = w)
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
  mix <- MixtureContinuous(Exponential(lambda = 1), Normal(0, 1), weights = c(0.5, 0.5))
  testthat::expect_equal(pdf(mix, -1), 0.5 * stats::dnorm(-1))
  testthat::expect_equal(cdf(mix, -1), 0.5 * stats::pnorm(-1))

  mix <- MixtureContinuous(Exponential(lambda = 1), Exponential(lambda = 2))
  testthat::expect_equal(pdf(mix, -1), 0)
  testthat::expect_equal(pdf(mix, -1, log = TRUE), -Inf)
  testthat::expect_equal(support(mix)@min, 0)
})

testthat::test_that("Mixture moments work", {
  w <- c(0.7, 0.3)
  mix <- MixtureContinuous(Normal(0, 1), Normal(3, 0.5), weights = w)

  m <- w[1] * 0 + w[2] * 3
  v <- w[1] * (1 + 0^2) + w[2] * (0.25 + 3^2) - m^2
  testthat::expect_equal(suppressMessages(expectation(mix)), m, tolerance = 1e-6)
  testthat::expect_equal(suppressMessages(variance(mix)), v, tolerance = 1e-6)
})

testthat::test_that("Mixture components are named", {
  mix <- MixtureContinuous(Normal(0, 1), Normal(0, 1))
  testthat::expect_named(mix@components, c("c1", "c2"))

  mix <- MixtureContinuous(a = Normal(0, 1), Normal(3, 1))
  testthat::expect_named(mix@components, c("a", "c2"))

  testthat::expect_error(MixtureContinuous(a = Normal(0, 1), a = Normal(3, 1)))
})

testthat::test_that("Mixture parameter accessors work", {
  mix <- MixtureContinuous(a = Normal(0, 1), b = Normal(3, fixed(0.5)), weights = c(0.7, 0.3))

  testthat::expect_named(parameters(mix), c("weights", "a.mu", "a.sigma", "b.mu", "b.sigma"))
  testthat::expect_named(parameters(mix, "free"), c("weights", "a.mu", "a.sigma", "b.mu"))
  testthat::expect_named(parameters(mix, "fixed"), "b.sigma")
  testthat::expect_equal(unname(unlist(parameter_properties(mix, "key"))), names(parameters(mix)))

  parameter_values(mix) <- list(weights = c(0.4, 0.6), a.mu = 2, b.mu = -1)
  testthat::expect_equal(
    parameter_values(mix),
    list(weights = c(0.4, 0.6), a.mu = 2, a.sigma = 1, b.mu = -1, b.sigma = 0.5)
  )

  uvalues <- parameter_uvalues(mix)
  testthat::expect_length(uvalues[["weights"]], 1)
  mix2 <- MixtureContinuous(a = Normal(0, 1), b = Normal(3, fixed(0.5)))
  parameter_uvalues(mix2) <- uvalues
  testthat::expect_equal(parameter_values(mix2), parameter_values(mix))

  testthat::expect_warning(parameter_values(mix) <- list(zz = 1), "not found")

  mix <- MixtureContinuous(Normal(0, 1), Normal(3, 1), weights = fixed(c(0.5, 0.5)))
  testthat::expect_named(parameters(mix, "free"), c("c1.mu", "c1.sigma", "c2.mu", "c2.sigma"))
})

testthat::test_that("Mixture can be fitted with Mle", {
  x <- withr::with_seed(1, c(stats::rnorm(600, 0, 1), stats::rnorm(400, 4, 0.7)))

  fitted <- suppressMessages(fit(MixtureContinuous(a = Normal(-1, 1), b = Normal(5, 1)), Mle(), x))
  testthat::expect_true(S7::S7_inherits(fitted, MixtureContinuous))
  est <- parameter_values(fitted)
  testthat::expect_equal(est[["weights"]], c(0.6, 0.4), tolerance = 0.05)
  testthat::expect_equal(unlist(est[c("a.mu", "a.sigma", "b.mu", "b.sigma")]),
                         c(a.mu = 0, a.sigma = 1, b.mu = 4, b.sigma = 0.7), tolerance = 0.1)

  # fixed weights and fixed component parameters stay fixed
  mix <- MixtureContinuous(a = Normal(-1, 1), b = Normal(5, fixed(0.7)), weights = fixed(c(0.5, 0.5)))
  fitted <- suppressMessages(fit(mix, Mle(), x))
  testthat::expect_equal(fitted@weights@value, c(0.5, 0.5))
  testthat::expect_true(fitted@weights@fixed)
  testthat::expect_equal(fitted@components$b@sigma@value, 0.7)
  testthat::expect_true(fitted@components$b@sigma@fixed)

  testthat::expect_error(
    suppressMessages(parameter_estimates(MixtureContinuous(Normal(-1, 1), Normal(5, 1)), Mle(constrained = TRUE), x)),
    "simplex"
  )
})

testthat::test_that("Mixture counts free parameters by dimension", {
  mix <- MixtureContinuous(Normal(0, 1), Normal(3, 1), Normal(5, 1))
  testthat::expect_equal(nfree(mix), 2 + 6)
  testthat::expect_equal(nfixed(mix), 0)

  mix <- MixtureContinuous(Normal(0, 1), Normal(3, fixed(1)), Normal(5, 1), weights = fixed(c(0.2, 0.3, 0.5)))
  testthat::expect_equal(nfree(mix), 5)
  testthat::expect_equal(nfixed(mix), 2 + 1)
})

