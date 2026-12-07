testthat::test_that("parameter_estimates works", {
  dist <- Normal(mu=0, sigma2=2)
  x <- withr::with_seed(93235, rng(dist, 100))
  x_bar <- mean(x)

  # analytic
  pars <- parameter_estimates(dist, data=x, estimator=BiasCorrected())
  testthat::expect_equal(
    pars,
    list(mu = x_bar, sigma2 = var(x))
  )

  # analytic mle
  pars <- parameter_estimates(dist, data=x, estimator=Mle())
  testthat::expect_equal(
    pars, 
    list(mu = x_bar, sigma2 = mean((x-x_bar)^2))
  )

  # optimizing mle
  pars <- parameter_estimates(dist, data=x, estimator=Mle(optim=TRUE, start=list(mu=-1)))
  testthat::expect_equal(
    pars, 
    list(mu = x_bar, sigma2 = mean((x-x_bar)^2)),
    tolerance=1e-3
  )

  # constrained optimizing mle
  pars <- parameter_estimates(dist, data=x, estimator=Mle(optim=TRUE, constrained=TRUE))
  testthat::expect_equal(
    pars, 
    list(mu = x_bar, sigma2 = mean((x-x_bar)^2)),
    tolerance=1e-3
  )

})

testthat::test_that("parameter_inference works", {
  dist <- Wald(mu=1, lambda=2)
  x <- withr::with_seed(34698, rng(dist, 20))

  # DefaultMethod switches to NormalTheory
  testthat::expect_message(
    parameter_inference(dist, DefaultMethod(args=list(constrained=TRUE)), data=x),
    "Computing normal theory SE and CIs..."
  )
  
  # and passess args forward
  result_default <- parameter_inference(dist, DefaultMethod(args=list(constrained=TRUE)), data=x)
  result_normal <- parameter_inference(dist, NormalTheory(constrained=TRUE), data=x)

  testthat::expect_equal(result_default, result_normal)

  
  dist <- Normal(mu=0, sigma=1)
  
  # test analytic estimates + analytic ci
  result <- parameter_inference(dist, DefaultMethod(), data=x)
  testthat::expect_snapshot(result)

  # analytic estimates + normal theory cis
  result <- parameter_inference(dist, NormalTheory(), data=x)
  testthat::expect_snapshot(result)

  # analytic estimates + normal theory cis on constrained space
  result <- parameter_inference(dist, NormalTheory(constrained=TRUE), data=x)
  testthat::expect_snapshot(result)

  # optim estimates + normal theory cis
  result <- parameter_inference(dist, NormalTheory(estimator=Mle(optim=TRUE)), data=x)
  testthat::expect_snapshot(result)
})
testthat::test_that("DefaultMethod forwards estimator and ci_level to NormalTheory", {
  dist <- Wald(mu=1, lambda=2)
  x <- withr::with_seed(34698, rng(dist, 20))

  testthat::expect_equal(
    suppressMessages(parameter_inference(dist, DefaultMethod(ci_level=0.9, args=list(constrained=TRUE)), data=x)),
    parameter_inference(dist, NormalTheory(ci_level=0.9, constrained=TRUE), data=x)
  )
  testthat::expect_equal(
    suppressMessages(parameter_inference(dist, DefaultMethod(estimator=Mle(optim=TRUE, silent=TRUE)), data=x)),
    parameter_inference(dist, NormalTheory(estimator=Mle(optim=TRUE, silent=TRUE)), data=x)
  )
})

testthat::test_that("NormalTheory warns for non-MLE estimators", {
  dist <- Gamma(alpha=2, theta=1)
  x <- withr::with_seed(2025, rng(dist, 50))

  testthat::expect_warning(
    parameter_inference(dist, NormalTheory(estimator=Mme()), data=x),
    "maximum likelihood",
    class = "DistributionS7_warning_normal_theory"
  )
})

testthat::test_that("inference method classes are consistent", {
  testthat::expect_error(NormalTheory(ci_level=1))
  testthat::expect_error(NormalTheory(ci_level=0))
  testthat::expect_equal(S7::S7_class(ProfileLikelihood())@name, "ProfileLikelihood")

  dist <- Uniform(min=0, max=1)
  x <- withr::with_seed(2025, rng(dist, 20))
  result <- parameter_inference(dist, DefaultMethod(), data=x)
  testthat::expect_named(result, c("key", "label", "estimate", "se", "lower", "upper"))
})

testthat::test_that("Bootstrap class is validated", {
  testthat::expect_error(Bootstrap(type="jackknife"))
  testthat::expect_error(Bootstrap(ci_method="bca"))
  testthat::expect_equal(Bootstrap()@type, "parametric")
  testthat::expect_equal(Bootstrap()@ci_method, "percentile")
  testthat::expect_equal(Bootstrap(ci_method="basic")@ci_method, "basic")
})

testthat::test_that("nonparametric bootstrap inference works", {
  dist <- Normal(mu=0, sigma=1)
  x <- withr::with_seed(2025, rnorm(50, 1, 2))
  method <- Bootstrap(samples=200L, type="nonparametric")

  result <- withr::with_seed(1, parameter_inference(dist, method, data=x))
  boot <- attr(result, "bootstrap")

  testthat::expect_equal(result$estimate, unlist(parameter_estimates(dist, Mle(), x)), ignore_attr=TRUE)
  testthat::expect_true(all(result$lower < result$estimate & result$estimate < result$upper))
  testthat::expect_equal(boot$valid, 200)
  testthat::expect_equal(dim(boot$estimates), c(200, 2))
  testthat::expect_equal(
    result$lower,
    apply(boot$estimates, 2, stats::quantile, probs=0.025, names=FALSE),
    ignore_attr=TRUE
  )
  testthat::expect_equal(result$se, apply(boot$estimates, 2, stats::sd), ignore_attr=TRUE)

  # reproducible
  testthat::expect_equal(withr::with_seed(1, parameter_inference(dist, method, data=x)), result)
})

testthat::test_that("basic bootstrap intervals respect the parameter support", {
  dist <- Exponential(lambda=1)
  x <- withr::with_seed(2025, rexp(15, 5))

  result <- withr::with_seed(1, parameter_inference(dist, Bootstrap(samples=200L, ci_method="basic"), data=x))
  testthat::expect_gt(result$lower, 0)
  testthat::expect_lt(result$lower, result$upper)
})

testthat::test_that("bootstrap calls the callback on every sample", {
  dist <- Exponential(lambda=1)
  x <- withr::with_seed(2025, rexp(15, 5))

  counter <- 0
  method <- Bootstrap(samples=25L, type="nonparametric", callback=function() counter <<- counter + 1)
  withr::with_seed(1, parameter_inference(dist, method, data=x))
  testthat::expect_equal(counter, 25)
})

testthat::test_that("bias corrected exponential rate is unbiased", {
  dist <- Exponential(lambda=2)
  x <- withr::with_seed(2025, rexp(10, 2))
  testthat::expect_equal(parameter_estimates(dist, BiasCorrected(), x), list(lambda = 9/sum(x)))

  estimates <- withr::with_seed(1, replicate(2000, parameter_estimates(dist, BiasCorrected(), rexp(10, 2))[["lambda"]]))
  testthat::expect_equal(mean(estimates), 2, tolerance=0.03)
})

testthat::test_that("exponential default inference gives exact chi-squared intervals", {
  x <- withr::with_seed(2025, rexp(20, 2))
  n <- length(x)
  q <- stats::qchisq(c(0.025, 0.975), df=2*n)

  for (estimator in list(Mle(), Mme(), BiasCorrected())) {
    result <- testthat::expect_no_warning(
      parameter_inference(Exponential(lambda=1), DefaultMethod(estimator=estimator), x)
    )
    testthat::expect_equal(c(result$lower, result$upper), q / (2*sum(x)))

    result <- testthat::expect_no_warning(
      parameter_inference(Exponential(beta=1), DefaultMethod(estimator=estimator), x)
    )
    testthat::expect_equal(c(result$lower, result$upper), 2*sum(x) / rev(q))
  }

  covered <- withr::with_seed(1, replicate(1000, {
    result <- parameter_inference(Exponential(lambda=1), DefaultMethod(), rexp(10, 2))
    result$lower <= 2 && 2 <= result$upper
  }))
  testthat::expect_equal(mean(covered), 0.95, tolerance=0.03)
})

testthat::test_that("bias corrected normal variance with fixed mean is not corrected", {
  dist <- Normal(mu=fixed(1), sigma2=2)
  x <- withr::with_seed(2025, rnorm(15, 1, sqrt(2)))
  testthat::expect_equal(parameter_estimates(dist, BiasCorrected(), x), list(sigma2 = mean((x-1)^2)))
})

testthat::test_that("log-logistic fails clearly for unsupported estimators", {
  x <- withr::with_seed(2025, rexp(20))
  testthat::expect_error(parameter_estimates(LogLogistic(mu=0, sigma=1), BiasCorrected(), x), "LogLogistic")
  testthat::expect_error(parameter_estimates(LogLogistic(alpha=1, beta=1), BiasCorrected(), x), "LogLogistic")
})

testthat::test_that("normal precision parametrization evaluates", {
  testthat::expect_equal(pdf(Normal(mu=0, tau=2), 0.3), stats::dnorm(0.3, 0, 1/sqrt(2)))
})

testthat::test_that("Gamma MLE respects a fixed second parameter", {
  x <- withr::with_seed(1, stats::rgamma(200, shape=5, scale=1))
  estimate <- function(dist) suppressMessages(parameter_estimates(dist, Mle(), x))

  # conditional MLE of the shape by direct numerical maximization of the likelihood
  shape_mle <- function(loglik) stats::optimize(loglik, c(0.01, 100), maximum=TRUE, tol=1e-10)$maximum

  # second parameter fixed: falls back to numerical optimization
  testthat::expect_message(parameter_estimates(Gamma(alpha=1, theta=fixed(1)), Mle(), x), "numerical optimization")

  expected <- shape_mle(\(a) sum(stats::dgamma(x, shape=a, scale=1, log=TRUE)))
  testthat::expect_equal(estimate(Gamma(alpha=1, theta=fixed(1))), list(alpha=expected), tolerance=1e-5)

  expected <- shape_mle(\(a) sum(stats::dgamma(x, shape=a, rate=2, log=TRUE)))
  testthat::expect_equal(estimate(Gamma(alpha=1, lambda=fixed(2))), list(alpha=expected), tolerance=1e-5)

  expected <- shape_mle(\(a) sum(stats::dgamma(x, shape=a, scale=4/a, log=TRUE)))
  testthat::expect_equal(estimate(Gamma(alpha=1, mu=fixed(4))), list(alpha=expected), tolerance=1e-5)

  # both free: analytic, the shape solves log(alpha) - digamma(alpha) = log(mean(x)) - mean(log(x))
  alpha <- stats::uniroot(\(a) log(a) - digamma(a) - (log(mean(x)) - mean(log(x))), c(0.1, 100), tol=1e-12)$root
  testthat::expect_silent(parameter_estimates(Gamma(alpha=1, theta=1), Mle(), x))
  testthat::expect_equal(estimate(Gamma(alpha=1, theta=1)),  list(alpha=alpha, theta=mean(x)/alpha))
  testthat::expect_equal(estimate(Gamma(alpha=1, lambda=1)), list(alpha=alpha, lambda=alpha/mean(x)))
  testthat::expect_equal(estimate(Gamma(alpha=1, mu=1)),     list(alpha=alpha, mu=mean(x)))

  # shape fixed: closed form
  testthat::expect_equal(estimate(Gamma(alpha=fixed(5), theta=1)),  list(theta=mean(x)/5))
  testthat::expect_equal(estimate(Gamma(alpha=fixed(5), lambda=1)), list(lambda=5/mean(x)))
  testthat::expect_equal(estimate(Gamma(alpha=fixed(5), mu=1)),     list(mu=mean(x)))
})

testthat::test_that("InverseGamma MLE respects a fixed second parameter", {
  x <- withr::with_seed(1, 1/stats::rgamma(200, shape=5, scale=1))

  expected <- stats::optimize(
    \(a) sum(stats::dgamma(1/x, shape=a, scale=1, log=TRUE)), c(0.01, 100), maximum=TRUE, tol=1e-10
  )$maximum
  estimates <- suppressMessages(parameter_estimates(InverseGamma(alpha=1, theta=fixed(1)), Mle(), x))
  testthat::expect_equal(estimates, list(alpha=expected), tolerance=1e-5)
})

testthat::test_that("Weibull estimation respects fixed parameters", {
  x <- withr::with_seed(1, stats::rweibull(200, shape=2, scale=1.5))

  # Mme returns only the free parameters
  testthat::expect_named(parameter_estimates(Weibull(1, fixed(3)), Mme(), x), "shape")
  testthat::expect_equal(
    parameter_estimates(Weibull(fixed(2), 1), Mme(), x),
    list(scale = exp(log(mean(x)) - lgamma(1 + 1/2)))
  )

  # Mle with the scale fixed: the shape is estimated given the fixed scale
  expected <- stats::optimize(\(k) sum(stats::dweibull(x, k, 3, log=TRUE)), c(0.01, 20), maximum=TRUE, tol=1e-10)$maximum
  fitted <- suppressMessages(fit(Weibull(1, fixed(3)), Mle(), x))
  testthat::expect_equal(fitted@shape@value, expected, tolerance=1e-5)
  testthat::expect_equal(fitted@scale@value, 3)
  testthat::expect_true(fitted@scale@fixed)

  # Mle with the shape fixed: closed form of the scale
  fitted <- suppressMessages(fit(Weibull(fixed(2), 1), Mle(), x))
  testthat::expect_equal(fitted@scale@value, mean(x^2)^(1/2), tolerance=1e-5)
})

testthat::test_that("start values do not overwrite fixed parameters", {
  x <- withr::with_seed(1, stats::rweibull(200, shape=2, scale=1.5))
  dist <- Weibull(1, fixed(3))

  estimates <- suppressMessages(parameter_estimates(dist, Mle(start = list(shape = 1, scale = 99)), x))
  expected <- stats::optimize(\(k) sum(stats::dweibull(x, k, 3, log=TRUE)), c(0.01, 20), maximum=TRUE, tol=1e-10)$maximum
  testthat::expect_equal(estimates, list(shape = expected), tolerance=1e-5)

  testthat::expect_equal(parameter_values(set_start_values(dist, list(shape = 2, scale = 99))), list(shape = 2, scale = 3))
})

testthat::test_that("SkewT and SkewCauchy can be fitted", {
  x <- withr::with_seed(1, rng(SkewT(xi=1, omega=2, alpha=3, nu=5), 300))

  fitted <- suppressMessages(fit(SkewT(xi=0, omega=1, alpha=0, nu=10), Mle(), x))
  testthat::expect_equal(unlist(parameter_values(fitted)), c(xi=1, omega=2, alpha=3, nu=5), tolerance=0.2)

  # the start values keep fixed parameters
  start <- parameter_start(SkewT(xi=0, omega=1, alpha=0, nu=fixed(5)), x)
  testthat::expect_equal(start@nu@value, 5)
  testthat::expect_true(start@nu@fixed)
  start <- parameter_start(SkewT(xi=fixed(0), omega=1, alpha=0, nu=5), x)
  testthat::expect_equal(start@xi@value, 0)

  fitted <- suppressMessages(fit(SkewT(xi=0, omega=1, alpha=0, nu=fixed(5)), Mle(), x))
  testthat::expect_equal(fitted@nu@value, 5)
  testthat::expect_true(fitted@nu@fixed)

  y <- withr::with_seed(1, rng(SkewCauchy(xi=1, omega=2, alpha=3), 300))
  fitted <- suppressMessages(fit(SkewCauchy(xi=0, omega=1, alpha=0), Mle(), y))
  testthat::expect_equal(unlist(parameter_values(fitted)), c(xi=1, omega=2, alpha=3), tolerance=0.2)

  result <- suppressMessages(parameter_inference(SkewCauchy(xi=0, omega=1, alpha=0), DefaultMethod(), y))
  testthat::expect_equal(result$key, c("xi", "omega", "alpha"))
})

testthat::test_that("ShiftedExponential inference gives exact intervals", {
  x <- withr::with_seed(1, stats::rexp(100, 2) + 3)
  n <- length(x)
  m <- min(x)

  # both free
  result <- parameter_inference(ShiftedExponential(lambda=1, shift=0), DefaultMethod(), x)
  testthat::expect_equal(result$key, c("lambda", "shift"))
  S <- sum(x - m)
  testthat::expect_equal(result["lambda", "estimate"], n / S)
  testthat::expect_equal(c(result["lambda", "lower"], result["lambda", "upper"]), stats::qchisq(c(0.025, 0.975), 2*n - 2) / (2*S))
  testthat::expect_equal(result["shift", "estimate"], m)
  testthat::expect_equal(
    c(result["shift", "lower"], result["shift", "upper"]),
    m - rev(stats::qf(c(0.025, 0.975), 2, 2*n - 2)) * S / (n * (n - 1))
  )

  # scale parametrization: limits are the inverse of the rate limits
  result_scale <- parameter_inference(ShiftedExponential(beta=1, shift=0), DefaultMethod(), x)
  testthat::expect_equal(result_scale["beta", "lower"], 1 / result["lambda", "upper"])
  testthat::expect_equal(result_scale["beta", "upper"], 1 / result["lambda", "lower"])
  testthat::expect_equal(result_scale["shift", c("lower", "upper")], result["shift", c("lower", "upper")])

  # shift fixed: exponential intervals of the shifted data
  result <- parameter_inference(ShiftedExponential(lambda=1, shift=fixed(3)), DefaultMethod(), x)
  S <- sum(x - 3)
  testthat::expect_equal(c(result$lower, result$upper), stats::qchisq(c(0.025, 0.975), 2*n) / (2*S))

  # rate fixed
  result <- parameter_inference(ShiftedExponential(lambda=fixed(2), shift=0), DefaultMethod(), x)
  testthat::expect_equal(c(result$lower, result$upper), m - rev(stats::qexp(c(0.025, 0.975))) / (2*n))

  # coverage
  covered <- withr::with_seed(2, replicate(500, {
    y <- stats::rexp(20, 2) + 3
    r <- parameter_inference(ShiftedExponential(lambda=1, shift=0), DefaultMethod(), y)
    c(r["lambda", "lower"] <= 2 && 2 <= r["lambda", "upper"], r["shift", "lower"] <= 3 && 3 <= r["shift", "upper"])
  }))
  testthat::expect_equal(rowMeans(covered), c(0.95, 0.95), tolerance=0.04)
})
