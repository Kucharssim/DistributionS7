testthat::test_that("`Normal` distribution functions work", {
  dist <- Normal(mu=1, sigma=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dnorm(x, mean=dist@mu@value, sd=dist@sigma@value))
  testthat::expect_equal(cdf(dist, x), pnorm(x, mean=dist@mu@value, sd=dist@sigma@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Beta` distribution functions work", {
  dist <- Beta(alpha=2, beta=3)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dbeta(x, shape1=dist@alpha@value, shape2=dist@beta@value))
  testthat::expect_equal(cdf(dist, x), pbeta(x, shape1=dist@alpha@value, shape2=dist@beta@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`BetaPrime` distribution functions work", {
  dist <- BetaPrime(alpha=2, beta=3)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Cauchy` distribution functions work", {
  dist <- Cauchy(mu=1, sigma=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dcauchy(x, location=dist@mu@value, scale=dist@sigma@value))
  testthat::expect_equal(cdf(dist, x), pcauchy(x, location=dist@mu@value, scale=dist@sigma@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`ChiSquared` distribution functions work", {
  dist <- ChiSquared(nu=5)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dchisq(x, df=dist@nu@value))
  testthat::expect_equal(cdf(dist, x), pchisq(x, df=dist@nu@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`NoncentralChiSquared` distribution functions work", {
  dist <- NoncentralChiSquared(nu=5, kappa=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dchisq(x, df=dist@nu@value, ncp=dist@kappa@value))
  testthat::expect_equal(cdf(dist, x), pchisq(x, df=dist@nu@value, ncp=dist@kappa@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Exponential` distribution (rate parametrization) functions work", {
  dist <- Exponential(lambda=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dexp(x, rate=dist@lambda@value))
  testthat::expect_equal(cdf(dist, x), pexp(x, rate=dist@lambda@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Exponential` distribution (scale parametrization) functions work", {
  dist <- Exponential(beta=0.5)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dexp(x, rate=1/dist@beta@value))
  testthat::expect_equal(cdf(dist, x), pexp(x, rate=1/dist@beta@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Gamma` distribution (scale parametrization) functions work", {
  dist <- Gamma(alpha=2, theta=3)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dgamma(x, shape=dist@alpha@value, scale=dist@theta@value))
  testthat::expect_equal(cdf(dist, x), pgamma(x, shape=dist@alpha@value, scale=dist@theta@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Gamma` distribution (rate parametrization) functions work", {
  dist <- Gamma(alpha=2, lambda=0.5)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dgamma(x, shape=dist@alpha@value, rate=dist@lambda@value))
  testthat::expect_equal(cdf(dist, x), pgamma(x, shape=dist@alpha@value, rate=dist@lambda@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Gamma` distribution (mean parametrization) functions work", {
  dist <- Gamma(alpha=2, mu=6)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dgamma(x, shape=dist@alpha@value, scale=dist@mu@value/dist@alpha@value))
  testthat::expect_equal(cdf(dist, x), pgamma(x, shape=dist@alpha@value, scale=dist@mu@value/dist@alpha@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`InverseGamma` distribution functions work", {
  dist <- InverseGamma(alpha=2, theta=3)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Logistic` distribution functions work", {
  dist <- Logistic(mu=1, sigma=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dlogis(x, location=dist@mu@value, scale=dist@sigma@value))
  testthat::expect_equal(cdf(dist, x), plogis(x, location=dist@mu@value, scale=dist@sigma@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`LogLogistic` distribution (scale parametrization) functions work", {
  dist <- LogLogistic(alpha=2, beta=3)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`LogLogistic` distribution (location parametrization) functions work", {
  dist <- LogLogistic(mu=1, sigma=0.5)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`LogNormal` distribution functions work", {
  dist <- LogNormal(mu=1, sigma=0.5)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dlnorm(x, meanlog=dist@mu@value, sdlog=dist@sigma@value))
  testthat::expect_equal(cdf(dist, x), plnorm(x, meanlog=dist@mu@value, sdlog=dist@sigma@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Laplace` distribution functions work", {
  dist <- Laplace(mu=1, beta=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Gumbel` distribution functions work", {
  dist <- Gumbel(mu=1, beta=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Pareto` distribution functions work", {
  dist <- Pareto(alpha=2, beta=1)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Triangular` distribution functions work", {
  dist <- Triangular(a=0, b=5, c=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)

  # closed form: (q-a)^2 / ((b-a)(c-a)) left of the mode, 1 - (b-q)^2 / ((b-a)(b-c)) right of it
  q <- c(-1, 0, 1, 2, 3, 4.999, 5, 6)
  prob <- ifelse(q <= 2, pmax(q, 0)^2 / 10, 1 - pmax(5 - q, 0)^2 / 15)
  testthat::expect_equal(cdf(dist, q), prob)
  testthat::expect_equal(cdf(dist, q, lower.tail=FALSE), 1 - prob)
  testthat::expect_equal(cdf(dist, q, log.p=TRUE), log(prob))
  testthat::expect_equal(cdf(dist, q, lower.tail=FALSE, log.p=TRUE), log(1 - prob))
  testthat::expect_equal(qf(dist, cdf(dist, x, lower.tail=FALSE), lower.tail=FALSE), x)

  # the upper tail is computed directly, without cancellation
  testthat::expect_equal(cdf(dist, 5 - 1e-10, lower.tail=FALSE), 1e-20 / 15)

  # mode at a boundary
  dist <- Triangular(a=0, b=1, c=0)
  testthat::expect_equal(cdf(dist, c(0, 0.5, 1)), c(0, 0.75, 1))
  testthat::expect_equal(cdf(dist, c(0, 0.5, 1), lower.tail=FALSE), c(1, 0.25, 0))
})

testthat::test_that("`Uniform` distribution functions work", {
  dist <- Uniform(min=0, max=3)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dunif(x, min=dist@min@value, max=dist@max@value))
  testthat::expect_equal(cdf(dist, x), punif(x, min=dist@min@value, max=dist@max@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Weibull` distribution functions work", {
  dist <- Weibull(shape=2, scale=3)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dweibull(x, shape=dist@shape@value, scale=dist@scale@value))
  testthat::expect_equal(cdf(dist, x), pweibull(x, shape=dist@shape@value, scale=dist@scale@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Frechet` distribution functions work", {
  dist <- Frechet(alpha=2, sigma=1, theta=0)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Amoroso` distribution functions work", {
  dist <- Amoroso(a=fixed(0), theta=1, alpha=2, beta=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)

  # all sign combinations of theta and beta: X = a + theta * G^(1/beta), G ~ Gamma(alpha)
  for (theta in c(2, -2)) for (beta in c(-1, 1.5)) {
    dist <- Amoroso(a=fixed(1), theta=theta, alpha=3, beta=beta)
    q <- 1 + theta * stats::qgamma(c(0.1, 0.5, 0.8), shape=3)^(1/beta)
    G <- stats::pgamma(((q-1)/theta)^beta, shape=3)
    prob <- if (theta*beta > 0) G else 1-G

    testthat::expect_equal(cdf(dist, q), prob)
    testthat::expect_equal(cdf(dist, q, lower.tail=FALSE), 1-prob)
    testthat::expect_equal(cdf(dist, q, log.p=TRUE), log(prob))
    testthat::expect_equal(qf(dist, prob), q)
    testthat::expect_equal(qf(dist, 1-prob, lower.tail=FALSE), q)
    testthat::expect_equal(qf(dist, log(prob), log.p=TRUE), q)

    # cdf agrees with the simulated distribution and with the integrated density
    x <- withr::with_seed(1, rng(dist, 1e4))
    testthat::expect_equal(cdf(dist, q), ecdf(x)(q), tolerance=0.03)
    lower <- if (theta > 0) 1 else -Inf
    testthat::expect_equal(stats::integrate(\(x) pdf(dist, x), lower, q[2])$value, cdf(dist, q[2]), tolerance=1e-5)
  }
})

testthat::test_that("`StretchedBeta` distribution functions work", {
  dist <- StretchedBeta(alpha=2, beta=3, min=fixed(1), max=fixed(5))
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), stats::dbeta((x-1)/4, 2, 3) / 4)
  testthat::expect_equal(pdf(dist, x, log=TRUE), stats::dbeta((x-1)/4, 2, 3, log=TRUE) - log(4))
  testthat::expect_equal(cdf(dist, x), stats::pbeta((x-1)/4, 2, 3))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)

  # the density integrates to one
  testthat::expect_equal(stats::integrate(\(x) pdf(dist, x), 1, 5)$value, 1, tolerance=1e-6)
})

testthat::test_that("`SymmetricGeneralizedNormal` distribution functions work", {
  dist <- SymmetricGeneralizedNormal(mu=1, alpha=2, beta=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), gnorm::dgnorm(x, mu=dist@mu@value, alpha=dist@alpha@value, beta=dist@beta@value))
  testthat::expect_equal(cdf(dist, x), gnorm::pgnorm(x, mu=dist@mu@value, alpha=dist@alpha@value, beta=dist@beta@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`Shash` distribution functions work", {
  dist <- Shash(mu=1, sigma=2, epsilon=0.5, delta=1.5)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
  testthat::expect_equal(qf(dist, cdf(dist, x, lower.tail=FALSE), lower.tail=FALSE), x)

  # reduces to normal with epsilon = 0 and delta = 1
  dist <- Shash(mu=1, sigma=2, epsilon=0, delta=1)
  testthat::expect_equal(pdf(dist, x), dnorm(x, mean=1, sd=2))
  testthat::expect_equal(cdf(dist, x), pnorm(x, mean=1, sd=2))
})

testthat::test_that("`Shash` distribution matches `gamlss.dist::SHASHo`", {
  testthat::skip_if_not_installed("gamlss.dist")

  for (epsilon in c(-1, 0, 0.5)) {
    for (delta in c(0.5, 1, 2)) {
      dist <- Shash(mu=1, sigma=2, epsilon=epsilon, delta=delta)
      x <- rng(dist, 10)
      p <- c(0.01, 0.25, 0.5, 0.75, 0.99)

      testthat::expect_equal(pdf(dist, x), gamlss.dist::dSHASHo(x, mu=1, sigma=2, nu=epsilon, tau=delta))
      testthat::expect_equal(pdf(dist, x, log=TRUE), gamlss.dist::dSHASHo(x, mu=1, sigma=2, nu=epsilon, tau=delta, log=TRUE))
      testthat::expect_equal(cdf(dist, x), gamlss.dist::pSHASHo(x, mu=1, sigma=2, nu=epsilon, tau=delta))
      testthat::expect_equal(cdf(dist, x, lower.tail=FALSE), gamlss.dist::pSHASHo(x, mu=1, sigma=2, nu=epsilon, tau=delta, lower.tail=FALSE))
      testthat::expect_equal(qf(dist, p), gamlss.dist::qSHASHo(p, mu=1, sigma=2, nu=epsilon, tau=delta))
      testthat::expect_equal(qf(dist, p, lower.tail=FALSE), gamlss.dist::qSHASHo(p, mu=1, sigma=2, nu=epsilon, tau=delta, lower.tail=FALSE))
    }
  }
})

testthat::test_that("`Wald` distribution (mean parametrization) functions work", {
  dist <- Wald(mu=2, lambda=3)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
  testthat::expect_equal(cdf(dist, x, lower.tail=FALSE), 1 - cdf(dist, x))
  testthat::expect_equal(cdf(dist, x, log.p=TRUE), log(cdf(dist, x)))
  testthat::expect_equal(qf(dist, cdf(dist, x, lower.tail=FALSE, log.p=TRUE), lower.tail=FALSE, log.p=TRUE), x)
  testthat::expect_equal(cdf(dist, c(0, Inf)), c(0, 1))
  testthat::expect_equal(qf(dist, c(0, 1)), c(0, Inf))

  # cdf agrees with the integrated density, also for large lambda/mu where exp(2 lambda/mu) overflows
  for (lambda in c(3, 400, 1e5)) {
    dist <- Wald(mu=1, lambda=lambda)
    q <- qf(dist, c(1e-6, 0.3, 0.7, 1 - 1e-6))
    testthat::expect_false(anyNA(q))
    testthat::expect_equal(cdf(dist, q), c(1e-6, 0.3, 0.7, 1 - 1e-6))
    lower <- vapply(q, \(x) stats::integrate(\(t) pdf(dist, t), 0, x, rel.tol=1e-10)$value, numeric(1))
    upper <- vapply(q, \(x) stats::integrate(\(t) pdf(dist, t), x, Inf, rel.tol=1e-10)$value, numeric(1))
    testthat::expect_equal(cdf(dist, q), lower, tolerance=1e-8)
    testthat::expect_equal(cdf(dist, q, lower.tail=FALSE), upper, tolerance=1e-8)
  }
})

testthat::test_that("`Wald` distribution (drift parametrization) functions work", {
  dist <- Wald(nu=2, alpha=3, sigma=fixed(1))
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`CentralF` distribution functions work", {
  dist <- CentralF(nu1=5, nu2=10)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), df(x, df1=dist@nu1@value, df2=dist@nu2@value))
  testthat::expect_equal(cdf(dist, x), pf(x, df1=dist@nu1@value, df2=dist@nu2@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`NoncentralF` distribution functions work", {
  dist <- NoncentralF(nu1=5, nu2=10, kappa=3)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), df(x, df1=dist@nu1@value, df2=dist@nu2@value, ncp=dist@kappa@value))
  testthat::expect_equal(cdf(dist, x), pf(x, df1=dist@nu1@value, df2=dist@nu2@value, ncp=dist@kappa@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`StandardT` distribution functions work", {
  dist <- StandardT(nu=5)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dt(x, df=dist@nu@value))
  testthat::expect_equal(cdf(dist, x), pt(x, df=dist@nu@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`StudentT` distribution functions work", {
  dist <- StudentT(nu=5, mu=1, sigma=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`NoncentralT` distribution functions work", {
  dist <- NoncentralT(nu=5, kappa=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`NoncentralStudentT` distribution functions work", {
  dist <- NoncentralStudentT(nu=5, kappa=2, mu=1, sigma=2)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`SkewNormal` distribution functions work", {
  dist <- SkewNormal(xi=1, omega=2, alpha=3)
  x <- withr::with_seed(2345, rng(dist, 10))
  attributes(x) <- NULL

  testthat::expect_equal(pdf(dist, x), sn::dsn(x, xi=dist@xi@value, omega=dist@omega@value, alpha=dist@alpha@value))
  testthat::expect_equal(cdf(dist, x), sn::psn(x, xi=dist@xi@value, omega=dist@omega@value, alpha=dist@alpha@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`SkewCauchy` distribution functions work", {
  dist <- SkewCauchy(xi=1, omega=2, alpha=3)
  x <- withr::with_seed(2345, rng(dist, 10))
  attributes(x) <- NULL

  testthat::expect_equal(pdf(dist, x), sn::dsc(x, xi=dist@xi@value, omega=dist@omega@value, alpha=dist@alpha@value))
  testthat::expect_equal(cdf(dist, x), sn::psc(x, xi=dist@xi@value, omega=dist@omega@value, alpha=dist@alpha@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`SkewT` distribution functions work", {
  dist <- SkewT(xi=1, omega=2, alpha=3, nu=5)
  x <- withr::with_seed(2345, rng(dist, 10))
  attributes(x) <- NULL

  testthat::expect_equal(pdf(dist, x), sn::dst(x, xi=dist@xi@value, omega=dist@omega@value, alpha=dist@alpha@value, nu=dist@nu@value))
  testthat::expect_equal(cdf(dist, x), sn::pst(x, xi=dist@xi@value, omega=dist@omega@value, alpha=dist@alpha@value, nu=dist@nu@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`SkewedGeneralizedT` distribution functions work", {
  dist <- SkewedGeneralizedT(mu=1, sigma=2, lambda=0.3, p=2, q=3)
  x <- rng(dist, 10)

  testthat::expect_equal(
    pdf(dist, x),
    sgt::dsgt(x, mu=dist@mu@value, sigma=dist@sigma@value, lambda=dist@lambda@value,
              p=dist@p@value, q=dist@q@value, mean.cent=FALSE, var.adj=FALSE)
  )
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`SkewedGeneralizedT` log-density is numerically stable for extreme parameters", {
  # sgt::dsgt returns log-densities of ~1e113 here due to catastrophic cancellation
  dist <- SkewedGeneralizedT(mu=41.6, sigma=3.6e146, lambda=0.999999999995, p=2.2e-128, q=2.4e-46)
  testthat::expect_true(all(pdf(dist, c(-1, 0, 1), log=TRUE) < 0))

  dist <- SkewedGeneralizedT(mu=0, sigma=1, lambda=0, p=2, q=2)
  set.seed(1)
  x <- rng(dist, 200)
  unconstrained <- fit(dist, estimator=Mle(optim=FALSE, constrained=FALSE, silent=TRUE), data=x)
  constrained   <- fit(dist, estimator=Mle(optim=FALSE, constrained=TRUE, silent=TRUE), data=x)
  testthat::expect_equal(
    likelihood(unconstrained, x), likelihood(constrained, x), tolerance=1e-4
  )
})

testthat::test_that("`Gompertz` distribution functions work", {
  dist <- Gompertz(eta=2, beta=1)
  x <- rng(dist, 10)

  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`ShiftedLogNormal` distribution functions work", {
  dist <- ShiftedLogNormal(mu=1, sigma=0.5, shift=2)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dlnorm(x - dist@shift@value, meanlog=dist@distribution@mu@value, sdlog=dist@distribution@sigma@value))
  testthat::expect_equal(cdf(dist, x), plnorm(x - dist@shift@value, meanlog=dist@distribution@mu@value, sdlog=dist@distribution@sigma@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`ShiftedExponential` distribution (rate parametrization) functions work", {
  dist <- ShiftedExponential(lambda=2, shift=1)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dexp(x - dist@shift@value, rate=dist@lambda@value))
  testthat::expect_equal(cdf(dist, x), pexp(x - dist@shift@value, rate=dist@lambda@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`ShiftedExponential` distribution (scale parametrization) functions work", {
  dist <- ShiftedExponential(beta=0.5, shift=1)
  x <- rng(dist, 10)

  testthat::expect_equal(pdf(dist, x), dexp(x - dist@shift@value, rate=1/dist@beta@value))
  testthat::expect_equal(cdf(dist, x), pexp(x - dist@shift@value, rate=1/dist@beta@value))
  testthat::expect_equal(qf(dist, cdf(dist, x)), x)
})

testthat::test_that("`InverseGamma` parameters are defined on 1/x", {
  # usual parametrization: f(x) = beta^alpha / Gamma(alpha) x^(-alpha-1) exp(-beta/x)
  dinvgamma <- function(x, alpha, beta) exp(alpha*log(beta) - lgamma(alpha) - (alpha+1)*log(x) - beta/x)
  x <- c(0.2, 0.5, 1, 3)

  testthat::expect_equal(pdf(InverseGamma(alpha=3, lambda=2), x), dinvgamma(x, 3, beta=2))
  testthat::expect_equal(pdf(InverseGamma(alpha=3, theta=2),  x), dinvgamma(x, 3, beta=1/2))
  testthat::expect_equal(pdf(InverseGamma(alpha=3, mu=2),     x), dinvgamma(x, 3, beta=3/2))
})

testthat::test_that("quantile functions respect `lower.tail` and `log.p`", {
  dists <- list(
    SymmetricGeneralizedNormal(mu=1, alpha=2, beta=1.5),
    InverseGamma(alpha=3, theta=2), InverseGamma(alpha=3, lambda=2), InverseGamma(alpha=3, mu=2)
  )
  p <- c(0.01, 0.1, 0.5, 0.9, 0.99)

  for (dist in dists) {
    q <- qf(dist, p)
    testthat::expect_equal(cdf(dist, q), p)
    testthat::expect_equal(qf(dist, 1-p, lower.tail=FALSE), q)
    testthat::expect_equal(qf(dist, log(p), log.p=TRUE), q)
    testthat::expect_equal(qf(dist, log(1-p), lower.tail=FALSE, log.p=TRUE), q)
  }
})
