#' @rdname Shifted
#' @export
ShiftedExponential <- function(lambda, beta, shift=0) {
  parametrization <- rlang::check_exclusive(lambda, beta)
  distribution <- switch(
    parametrization,
    lambda = ShiftedExponentialRate(lambda, shift),
    beta = ShiftedExponentialScale(beta, shift)
  )
  return(distribution)
}

ShiftedExponentialClass <- S7::new_class(
  "ShiftedExponential",
  parent = ExponentialClass,
  abstract = TRUE
)

ShiftedExponentialRate <- S7::new_class(
  "ShiftedExponentialRate",
  parent = ShiftedExponentialClass,
  properties = list(
    lambda = Parameter,
    shift = Parameter
  ),
  constructor = function(lambda, shift) {
    S7::new_object(
      S7::S7_object(),
      name = "Shifted Exponential",
      support = Real(min=expression(shift)),
      lambda = Parameter("lambda", "rate", "\\lambda", lambda, Real(min=0)),
      shift = Parameter("shift", "shift", "\\text{shift}", shift, Real())
    )
  }
)

ShiftedExponentialScale <- S7::new_class(
  "ShiftedExponentialScale",
  parent = ShiftedExponentialClass,
  properties = list(
    beta = Parameter,
    shift = Parameter
  ),
  constructor = function(beta, shift) {
    S7::new_object(
      S7::S7_object(),
      name = "Shifted Exponential",
      support = Real(min=expression(shift)),
      beta = Parameter("beta", "scale", "\\beta", beta, Real(min=0)),
      shift = Parameter("shift", "shift", "\\text{shift}", shift, Real())
    )
  }
)

S7::method(pdf_fn, ShiftedExponentialClass) <- function(distribution) function(x, rate, shift, log=FALSE) {
  stats::dexp(x - shift, rate, log)
}

S7::method(cdf_fn, ShiftedExponentialClass) <- function(distribution) function(q, rate, shift, lower.tail = TRUE, log.p = FALSE) {
  stats::pexp(q - shift, rate, lower.tail, log.p)
}

S7::method(qf_fn, ShiftedExponentialClass) <- function(distribution) function(p, rate, shift, lower.tail = TRUE, log.p = FALSE) {
  stats::qexp(p, rate, lower.tail, log.p) + shift
}

S7::method(rng_fn, ShiftedExponentialClass) <- function(distribution) function(n, rate, shift) {
  stats::rexp(n, rate) + shift
}

S7::method(rargs, ShiftedExponentialRate) <- function(distribution) {
  return(list(rate = distribution@lambda@value, shift=distribution@shift@value))
}

S7::method(rargs, ShiftedExponentialScale) <- function(distribution) {
  return(list(rate = 1/distribution@beta@value, shift=distribution@shift@value))
}

S7::method(parameter_estimates, list(ShiftedExponentialRate, Mle)) <- function(distribution, estimator, data) {
  estimates <- list()
  if (distribution@shift@free) {
    shift <- min(data)
    estimates[["shift"]] <- shift
  } else {
    shift <- distribution@shift@value
  }

  if (!distribution@lambda@fixed) {
    estimates[["lambda"]] <- 1 / mean(data-shift)
  }
  return(estimates)
}

S7::method(parameter_estimates, list(ShiftedExponentialScale, Mle)) <- function(distribution, estimator, data) {
  estimates <- list()
  if (distribution@shift@free) {
    shift <- min(data)
    estimates[["shift"]] <- shift
  } else {
    shift <- distribution@shift@value
  }

  if (!distribution@beta@fixed) {
    estimates[["beta"]] <- mean(data-shift)
  }
  return(estimates)
}

# Exact intervals based on pivots. With m = min(data), and S = sum(data - shift) (with shift = m if the shift is free):
#  - rate: 2 * rate * S ~ chi-squared(2k), with k = n if the shift is fixed and k = n - 1 if it is estimated
#  - shift, rate fixed: n * rate * (m - shift) ~ Exp(1)
#  - shift, rate free: n * (m - shift) / (S / (n-1)) ~ F(2, 2n - 2)
S7::method(parameter_inference, list(ShiftedExponentialClass, DefaultMethod)) <- function(distribution, inference_method, data) {
  estimates <- parameter_estimates(distribution, inference_method@estimator, data)
  if (length(estimates) == 0) {
    distribution <- S7::super(distribution, Distribution)
    return(parameter_inference(distribution, inference_method, data))
  }

  n <- length(data)
  probs <- c(inference_method@lower, inference_method@upper)
  rate_key <- if (S7::prop_exists(distribution, "lambda")) "lambda" else "beta"
  rate_free <- S7::prop(distribution, rate_key)@free
  shift_free <- distribution@shift@free

  if (shift_free && rate_free && n < 2)
    rlang::abort("Sample size must be greater than 1 to compute intervals for both the rate and the shift.")

  shift <- if (shift_free) estimates[["shift"]] else distribution@shift@value
  total <- sum(data - shift)
  k <- if (shift_free) n - 1 else n

  se <- lower <- upper <- list()

  if (rate_free) {
    q <- stats::qchisq(probs, df = 2*k)
    if (rate_key == "lambda") {
      limits <- q / (2*total)
    } else {
      limits <- 2*total / rev(q)
    }
    se[[rate_key]] <- estimates[[rate_key]] / sqrt(k)
    lower[[rate_key]] <- limits[1]
    upper[[rate_key]] <- limits[2]
  }

  if (shift_free) {
    m <- min(data)
    if (rate_free) {
      scale <- total / (n - 1)
      q <- stats::qf(probs, df1 = 2, df2 = 2*n - 2)
    } else {
      scale <- 1 / rargs(distribution)[["rate"]]
      q <- stats::qexp(probs)
    }
    se[["shift"]] <- scale / n
    lower[["shift"]] <- m - q[2] * scale / n
    upper[["shift"]] <- m - q[1] * scale / n
  }

  # estimates_table() takes the keys in the order of the parameters of the distribution
  keys <- names(parameters(distribution, which = "free"))
  estimates_table(distribution, estimates = estimates[keys], se = se[keys], lower = lower[keys], upper = upper[keys])
}
