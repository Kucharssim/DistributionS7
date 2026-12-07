#' @title Skewed generalized t-distribution
#' @description Create a skewed generalized t-distribution.
#'
#' @param mu location parameter.
#' @param sigma scale parameter.
#' @param lambda skew parameter.
#' @param p kurtosis parameter.
#' @param q kurtosis parameter.
#'
#' @importFrom sgt dsgt
#' @importFrom sgt dsgt
#' @importFrom sgt qsgt
#' @importFrom sgt rsgt

#' @family distributions
#' @export
SkewedGeneralizedT <- S7::new_class(
  "SkewedGeneralizedT",
  parent = DistributionContinuous,
  properties = list(
    mu = Parameter,
    sigma = Parameter,
    lambda = Parameter,
    p = Parameter,
    q = Parameter
  ),
  constructor = function(mu, sigma, lambda, p, q) {
    S7::new_object(
      S7::S7_object(),
      name = "Skewed generalized t",
      support = Real(),
      mu = Parameter("mu", "location", "\\mu", mu, Real()),
      sigma = Parameter("sigma", "scale", "\\sigma", sigma, Real(min=0)),
      lambda = Parameter("lambda", "skew", "\\lambda", lambda, Real(min=-1, max=1)),
      p = Parameter("p", "kurtosis", "p", p, Real(min=0)),
      q = Parameter("q", "kurtosis", "q", q, Real(min=0))
    )
  }
)

S7::method(pdf_fn, SkewedGeneralizedT) <- function(distribution) function(x, mu, sigma, lambda, pp, qq, log=FALSE){
  # limiting cases (generalized error and uniform distributions) are handled by sgt
  if (!is.finite(pp) || !is.finite(qq))
    return(sgt::dsgt(x, mu, sigma, lambda, pp, qq, mean.cent = FALSE, var.adj = FALSE, log=log))

  # sgt::dsgt computes the kernel as -(1/p)*log(q) - (q+1/p)*log1p(u^p/q), whose two terms cancel catastrophically
  # for small p and q (resulting in arbitrarily large log-densities); here the terms are combined analytically into
  # -(1/p)*log(q + u^p) - q*log1p(u^p/q) and evaluated on the log scale
  log_u <- log(abs(x - mu)) - log(sigma) - log1p(lambda * sign(x - mu))
  log_up <- pp * log_u # log(u^p)
  log_q <- log(qq)

  out <- log(pp) - log(2) - log(sigma) - lbeta(1/pp, qq) -
    log_add_exp(log_q, log_up) / pp -
    qq * log1p_exp(log_up - log_q)

  # x at the edge of the support (lambda = -1 or 1) or exactly at mu
  out[log_u == Inf]  <- -Inf
  out[log_u == -Inf] <- log(pp) - log(2) - log(sigma) - lbeta(1/pp, qq) - log_q / pp

  if (!log) out <- exp(out)

  return(out)
}

# log(exp(a) + exp(b))
log_add_exp <- function(a, b) {
  m <- pmax(a, b)
  out <- m + log1p(exp(-abs(a - b)))
  out[m == -Inf] <- -Inf
  out[m == Inf] <- Inf
  return(out)
}

# log(1 + exp(x))
log1p_exp <- function(x) ifelse(x > 0, x + log1p(exp(-x)), log1p(exp(x)))

S7::method(cdf_fn, SkewedGeneralizedT) <- function(distribution) function(q, mu, sigma, lambda, pp, qq, lower.tail=TRUE, log.p=FALSE){
  sgt::psgt(q, mu, sigma, lambda, pp, qq, mean.cent = FALSE, var.adj = FALSE, lower.tail=lower.tail, log.p=log.p)
}

S7::method(qf_fn, SkewedGeneralizedT) <- function(distribution) function(p, mu, sigma, lambda, pp, qq, lower.tail=TRUE, log.p=FALSE){
  sgt::qsgt(p, mu, sigma, lambda, pp, qq, mean.cent = FALSE, var.adj = FALSE, lower.tail=lower.tail, log.p=log.p)
}

S7::method(rng_fn, SkewedGeneralizedT) <- function(distribution) function(n, mu, sigma, lambda, pp, qq, lower.tail=TRUE, log.p=FALSE){
  sgt::rsgt(n, mu, sigma, lambda, pp, qq, mean.cent = FALSE, var.adj = FALSE)
}

S7::method(rargs, SkewedGeneralizedT) <- function(distribution) {
  pars <- parameter_values(distribution)
  pars[["pp"]] <- pars[["p"]]
  pars[["qq"]] <- pars[["q"]]
  pars[["p"]] <- pars[["q"]] <- NULL
  return(pars)
}

S7::method(parameter_start, SkewedGeneralizedT) <- function(distribution, data) {
  start = list()
  if (!distribution@mu@fixed)     start[["mu"]] <- median(data)
  if (!distribution@sigma@fixed)  start[["sigma"]] <- stats::IQR(data, type = 8)/2
  if (!distribution@lambda@fixed) start[["lambda"]] <- 0
  if (!distribution@p@fixed)      start[["p"]] <- 2
  if (!distribution@q@fixed)      start[["q"]] <- 2

  parameter_values(distribution) <- start
  return(distribution)
}
