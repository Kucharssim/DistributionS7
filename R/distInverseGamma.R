#' @title Inverse gamma distribution
#' @description Create an inverse gamma distribution object.
#'
#' @param alpha shape parameter.
#' @param theta scale of 1/x; acts as a rate of x (`1/theta` is the scale \eqn{\beta} of the usual parametrization).
#' @param lambda rate of 1/x; acts as a scale of x (equals the scale \eqn{\beta} of the usual parametrization).
#' @param mu mean of 1/x.
#'
#' @details
#' The distribution is parametrized through the gamma distribution of \eqn{1/x}: if \eqn{x} follows the inverse gamma
#' distribution, \eqn{1/x} follows the [Gamma()] distribution with the same parameters (`alpha` and one of `theta`,
#' `lambda`, `mu`). The parameters other than the shape are therefore defined on the inverse scale.
#'
#' In terms of the usual parametrization with density
#' \deqn{f(x) = \frac{\beta^\alpha}{\Gamma(\alpha)} x^{-\alpha-1} \exp(-\beta / x),}
#' \eqn{\lambda = \beta}, \eqn{\theta = 1/\beta}, and \eqn{\mu = \alpha/\beta}. For example, the mean of \eqn{x} is
#' \eqn{\beta / (\alpha - 1) = \lambda / (\alpha - 1)} for \eqn{\alpha > 1}.
#' @family distributions
#' @export
InverseGamma <- function(alpha, theta, lambda, mu) {
  parametrization <- rlang::check_exclusive(theta, lambda, mu)
  distribution <- switch(
    parametrization,
    theta  = InverseGammaScale(alpha, theta),
    lambda = InverseGammaRate (alpha, lambda),
    mu     = InverseGammaMean (alpha, mu)
  )
  return(distribution)
}

InverseGammaClass <- S7::new_class(
  "InverseGammaClass",
  parent = DistributionContinuous,
  properties = list(
    alpha = Parameter
  ),
  abstract=TRUE
)

InverseGammaScale <- S7::new_class(
  "InverseGammaScale",
  parent = InverseGammaClass,
  properties = list(
    theta = Parameter
  ),
  constructor = function(alpha, theta) {
    S7::new_object(
      S7::S7_object(),
      name = "Inverse gamma",
      support = Real(min=0),
      alpha = Parameter("alpha", "shape", "\\alpha", alpha, Real(min=0)),
      theta = Parameter("theta", "scale of 1/x", "\\theta", theta, Real(min=0))
    )
  }
)

InverseGammaRate <- S7::new_class(
  "InverseGammaRate",
  parent = InverseGammaClass,
  properties = list(
    lambda = Parameter
  ),
  constructor = function(alpha, lambda) {
    S7::new_object(
      S7::S7_object(),
      name = "Inverse gamma",
      support = Real(min=0),
      alpha  = Parameter("alpha", "shape", "\\alpha",  alpha,  Real(min=0)),
      lambda = Parameter("lambda", "rate of 1/x", "\\lambda", lambda, Real(min=0))
    )
  }
)

InverseGammaMean <- S7::new_class(
  "InverseGammaMean",
  parent = InverseGammaClass,
  properties = list(
    mu = Parameter
  ),
  constructor = function(alpha, mu) {
    S7::new_object(
      S7::S7_object(),
      name = "Inverse gamma",
      support = Real(min=0),
      alpha  = Parameter("alpha", "shape", "\\alpha", alpha,  Real(min=0)),
      mu     = Parameter("mu",    "mean of 1/x",  "\\mu",    mu,     Real(min=0))
    )
  }
)

S7::method(pdf_fn, InverseGammaClass) <- function(distribution) function(x, ..., log=FALSE) {
  xinv <- 1/x
  infinite <- is.infinite(xinv)
  lpdf <- numeric(length(x))
  lpdf[infinite] <- -Inf
  lpdf[!infinite] <- stats::dgamma(xinv[!infinite], ..., log=TRUE) - 2*log(x[!infinite])

  if(log) return(lpdf) else return(exp(lpdf))
}

S7::method(cdf_fn, InverseGammaClass) <- function(distribution) function(q, ..., lower.tail=TRUE) {
  stats::pgamma(1/q, ..., lower.tail=!lower.tail)
}

# the lower tail of X is the upper tail of 1/X
S7::method(qf_fn, InverseGammaClass)  <- function(distribution) function(p, ..., lower.tail = TRUE, log.p = FALSE) {
  1/stats::qgamma(p, ..., lower.tail = !lower.tail, log.p = log.p)
}

S7::method(rng_fn, InverseGammaClass) <- function(distribution) function(n, ...) {
  1/stats::rgamma(n, ...)
}

S7::method(rargs, InverseGammaScale) <- function(distribution, ...) {
  return(list(shape=distribution@alpha@value, scale=distribution@theta@value))
}

S7::method(rargs, InverseGammaRate) <- function(distribution, ...) {
  return(list(shape=distribution@alpha@value, rate=distribution@lambda@value))
}

S7::method(rargs, InverseGammaMean) <- function(distribution, ...) {
  return(list(shape=distribution@alpha@value, scale=distribution@mu@value/distribution@alpha@value))
}

S7::method(parameter_estimates, list(InverseGammaClass, Estimator)) <- function(distribution, estimator, data) {
  parameters <- recreate_parameters(distribution)
  distribution <- do.call(Gamma, parameters)
  parameter_estimates(distribution, estimator, 1/data)
}
