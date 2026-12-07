#' @title Skew distribution family
#' @description Create an object of the Skew distribution family.
#'
#' @param xi location parameter.
#' @param omega scale parameter.
#' @param alpha slant (skew) parameter.
#' @param nu degrees of freedom parameter.
#' @family distributions
#' @import sn
#' @name skew-distributions
NULL


SkewClass <- S7::new_class(
  "SkewDistribution",
  parent = DistributionContinuous,
  properties = list(
    xi = Parameter,
    omega = Parameter,
    alpha = Parameter
  ),
  abstract = TRUE
)

#' @rdname skew-distributions
#' @export
SkewNormal <- S7::new_class(
  "SkewNormal",
  parent = SkewClass,
  constructor = function(xi, omega, alpha) {
    S7::new_object(
      S7::S7_object(),
      name = "Skew normal",
      support = Real(),
      xi = Parameter("xi", "location", "\\xi", xi, Real()),
      omega = Parameter("omega", "scale", "\\omega", omega, Real(min=0)),
      alpha = Parameter("alpha", "slant", "\\alpha", alpha, Real())
    )
  }
)

#' @rdname skew-distributions
#' @export
SkewCauchy <- S7::new_class(
  "SkewCauchy",
  parent = SkewClass,
  constructor = function(xi, omega, alpha) {
    S7::new_object(
      S7::S7_object(),
      name = "Skew Cauchy",
      support = Real(),
      xi = Parameter("xi", "location", "\\xi", xi, Real()),
      omega = Parameter("omega", "scale", "\\omega", omega, Real(min=0)),
      alpha = Parameter("alpha", "slant", "\\alpha", alpha, Real())
    )
  }
)

#' @rdname skew-distributions
#' @export
SkewT <- S7::new_class(
  "SkewT",
  parent = SkewClass,
  properties = list(nu = Parameter),
  constructor = function(xi, omega, alpha, nu) {
    S7::new_object(
      S7::S7_object(),
      name = "Skew t",
      support = Real(),
      xi = Parameter("xi", "location", "\\xi", xi, Real()),
      omega = Parameter("omega", "scale", "\\omega", omega, Real(min=0)),
      alpha = Parameter("alpha", "slant", "\\alpha", alpha, Real()),
      nu = Parameter("nu", "degrees of freedom", "\\nu", nu, Real(min=0))
    )
  }
)

S7::method(pdf_fn, SkewNormal) <- function(distribution) sn::dsn
S7::method(cdf_fn, SkewNormal) <- function(distribution) function(q, xi, omega, alpha, lower.tail=TRUE, log.p=FALSE) {
  p <- sn::psn(q, xi, omega, alpha)
  if (!lower.tail) p <- 1-p
  if (log.p) return(log(p)) else return(p)
}
S7::method(qf_fn,  SkewNormal) <- function(distribution) function(p, xi, omega, alpha, lower.tail=TRUE, log.p=FALSE) {
  if (log.p) p <- exp(p)
  if (!lower.tail) p <- 1-p
  sn::qsn(p, xi, omega, alpha)
}

S7::method(rng_fn, SkewNormal) <- function(distribution) sn::rsn

S7::method(pdf_fn, SkewCauchy) <- function(distribution) sn::dsc
S7::method(cdf_fn, SkewCauchy) <- function(distribution) function(q, xi, omega, alpha, lower.tail=TRUE, log.p=FALSE) {
  p <- sn::psc(q, xi, omega, alpha)
  if (!lower.tail) p <- 1-p
  if (log.p) return(log(p)) else return(p)
}
S7::method(qf_fn,  SkewCauchy) <- function(distribution) function(p, xi, omega, alpha, lower.tail=TRUE, log.p=FALSE) {
  if (log.p) p <- exp(p)
  if (!lower.tail) p <- 1-p
  sn::qsc(p, xi, omega, alpha)
}
S7::method(rng_fn, SkewCauchy) <- function(distribution) sn::rsc

S7::method(pdf_fn, SkewT) <- function(distribution) sn::dst
S7::method(cdf_fn, SkewT) <- function(distribution) function(q, xi, omega, alpha, nu, lower.tail=TRUE, log.p=FALSE) {
  p <- sn::pst(q, xi, omega, alpha, nu)
  if (!lower.tail) p <- 1-p
  if (log.p) return(log(p)) else return(p)
}
S7::method(qf_fn,  SkewT) <- function(distribution) function(p, xi, omega, alpha, nu, lower.tail=TRUE, log.p=FALSE) {
  if (log.p) p <- exp(p)
  if (!lower.tail) p <- 1-p
  sn::qst(p, xi, omega, alpha, nu)
}
S7::method(rng_fn, SkewT) <- function(distribution) sn::rst

S7::method(rargs, SkewClass) <- function(distribution) parameter_values(distribution)

S7::method(parameter_estimates, list(SkewNormal, Mme)) <- function(distribution, estimator, data) {
  estimates <- list()
  m <- mean(data)
  v <- mean((data-m)^2)

  if (distribution@alpha@fixed) {
    alpha <- distribution@alpha@value
    delta <- alpha / sqrt(1 + alpha^2)
  } else {
    s <- mean(((data-m)/sqrt(v))^3)
    if(abs(s) > 0.995) {
      rlang::warn("Sample skewness is larger than the theoretical maximum")
      s <- sign(s) * 0.995
    }

    g <- abs(s)^(2/3)
    nom <- pi * g
    den <- 2*(g + ((4-pi)/2)^(2/3))
    delta <- sign(s) * sqrt(nom/den)

    estimates[["alpha"]] <- delta / sqrt(1-delta^2)
  }

  if (!distribution@omega@fixed) {
    omega <- sqrt(v) / sqrt(1 - 2 * delta^2/pi)
    estimates[["omega"]] <- omega
  } else {
    omega <- distribution@omega@value
  }

  if (!distribution@xi@fixed) estimates[["xi"]] <- m - omega * delta * sqrt(2/pi)

  return(estimates)
}

# start values of the location, scale and slant from the skew normal fitted by the method of moments; the remaining
# parameters (e.g., nu of the skew t) and fixed parameters are kept
skew_normal_start <- function(distribution, data) {
  d <- SkewNormal(distribution@xi@value, distribution@omega@value, distribution@alpha@value)
  for (key in c("xi", "omega", "alpha")) S7::prop(d, key)@fixed <- S7::prop(distribution, key)@fixed
  # heavy tailed data typically exceed the maximal skewness of the skew normal; the start values are still usable
  d <- suppressWarnings(parameter_start(d, data))
  set_start_values(distribution, parameter_values(d))
}

S7::method(parameter_start, SkewCauchy) <- function(distribution, data) skew_normal_start(distribution, data)

S7::method(parameter_start, SkewT) <- function(distribution, data) skew_normal_start(distribution, data)
