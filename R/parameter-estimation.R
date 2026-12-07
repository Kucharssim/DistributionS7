#' @title Parameter estimation
#' @description
#' Methods for estimating parameters of a distribution.
#'
#' @param distribution Object of class [Distribution()].
#' @param object Object of class [Distribution()].
#' @param estimator Object of class [Estimator()].
#' @param data numeric vector.
#' @param inference_method Object of class [InferenceMethod()].
#' @param ... For S3 compatibility; not used.
#'
#' @returns
#' [parameter_estimates()] returns a named list with parameter values.
#' [parameter_inference()] returns a data.frame with parameter estimates, optionally SE and CI or other summaries.
#' [parameter_start()] and [fit()] return an object of class [Distribution()].
#'
#' @note
#' [fit()] is recommended if you want to fit a distribution to the data. In addition to estimating the parameters,
#' it also validates the final distribution object.
#'
#' @section Conditions:
#' [parameter_inference()] with [NormalTheory()] and an estimator other than [Mle()] signals a warning of class
#' `DistributionS7_warning_normal_theory`, which can be caught or muffled by its class, e.g.,
#' `withCallingHandlers(..., DistributionS7_warning_normal_theory = function(w) invokeRestart("muffleWarning"))`.
#'
#' @name parameter-estimation
NULL


#' @importFrom generics fit
#' @export
generics::fit

#' @rdname parameter-estimation
#' @export
fit.Distribution <- function(object, estimator=Mle(), data, ...) fit_distribution(object, estimator, data)

fit_distribution <- S7::new_generic("fit_distribution", c("distribution", "estimator"), function(distribution, estimator, data) {
  data <- stats::na.omit(data)
  S7::S7_dispatch()
})

S7::method(fit_distribution, list(Distribution, Estimator)) <- function(distribution, estimator, data) {
  estimates <- parameter_estimates(distribution, estimator, data)
  parameter_values(distribution) <- estimates


  # make a new dist object - this ensures all properties are valid
  dist_class <- S7::S7_class(distribution)
  parameters <- recreate_parameters(distribution)
  distribution <- do.call(dist_class, parameters)

  # check if data is inside of the support of the distribution
  assertthat::assert_that(all(inside(distribution, data)), msg = "data are outside of the distribution support")
  return(distribution)
}


#' @rdname parameter-estimation
#' @export
parameter_estimates <- S7::new_generic("parameter_estimates", c("distribution","estimator"), function(distribution, estimator, data) {
  if (distribution@support@numeric)
    assertthat::assert_that(all(inside(distribution, data)), msg = "data are outside of the distribution support")
  if (all(unlist(parameter_properties(distribution, property="fixed")))) {
    if (estimator@silent) rlang::inform("All parameters are fixed, nothing to estimate")
    return(list())
  }

  data <- stats::na.omit(data)
  # bypass custom methods if optim requested; the distribution keeps its class so that the parameter accessors of
  # distributions with nested parameters (e.g., mixtures) still apply
  if (S7::S7_inherits(estimator, Mle) && estimator@optim)
    return(optimize_parameters(distribution, estimator, data, mle_objective))

  S7::S7_dispatch()
})


S7::method(parameter_estimates, list(Distribution, Mle)) <- function(distribution, estimator, data) {
  if (!estimator@optim && !estimator@silent)
    rlang::inform(message = "Using numerical optimization to find parameter estimates...")

  optimize_parameters(distribution, estimator, data, mle_objective)
}

# -2 times the log-likelihood (objective of the maximum likelihood estimator)
mle_objective <- function(distribution, data) likelihood(distribution, data, log=TRUE, factor=-2)

S7::method(parameter_estimates, list(DistributionContinuous, Mse)) <- function(distribution, estimator, data) {
  optimize_parameters(distribution, estimator, data, spacings_objective)
}

# set start values of the free parameters; values of fixed parameters are dropped, so that start values (e.g., from an
# estimator that also returns fixed parameters) never overwrite them
set_start_values <- function(distribution, values) {
  free <- names(parameters(distribution, which="free"))
  values <- as.list(values)
  values <- values[names(values) %in% free]
  if (length(values) > 0) parameter_values(distribution) <- values
  return(distribution)
}

# numerical minimization of `objective(distribution, data)` over the free parameters of the distribution;
# `estimator` provides the start values and the settings of stats::optim
optimize_parameters <- function(distribution, estimator, data, objective) {
  # try to set intelligent starting values
  if (S7::S7_inherits(estimator@start, Estimator)) {
    estimates <- try(parameter_estimates(distribution, estimator@start, data), silent = TRUE)
    if (!inherits(estimates, "try-error")) distribution <- set_start_values(distribution, estimates)
  } else if (is.function(estimator@start)) {
    distribution <- estimator@start(distribution, data)
  } else if (is.list(estimator@start)) {
    distribution <- set_start_values(distribution, estimator@start)
  }

  if (estimator@constrained) {
    check_box_constraints(distribution)
    skeleton <- parameter_values(distribution, which="free")

    fn <- function(par, d, data) {
      parameter_values(d) <- utils::relist(par, skeleton)
      objective(d, data)
    }

    # determine limits of optimization
    support <- parameter_properties(distribution, "support", which="free")
    lower <- unlist(lapply(support, S7::prop, "min"))
    upper <- unlist(lapply(support, S7::prop, "max"))

    result <- try(
      stats::optim(
        par=unlist(skeleton), fn=fn, d=distribution, data=data,
        method=estimator@method, lower=lower, upper=upper,
        control=estimator@control, hessian=FALSE),
      silent=TRUE
    )
  } else {
    skeleton <- parameter_uvalues(distribution, which="free")

    fn <- function(par, d, data) {
      parameter_uvalues(d) <- utils::relist(par, skeleton)
      objective(d, data)
    }

    result <- try(
      stats::optim(
        par=unlist(skeleton), fn=fn, d=distribution, data=data,
        method=estimator@method,
        control=estimator@control, hessian=FALSE),
      silent=TRUE
    )
  }

  if (inherits(result, "try-error")) rlang::abort("Optimization failed")
  if (result[["convergence"]] != 0) rlang::warn(
    sprintf("Convergence code %i", result[["convergence"]])
  )

  if(estimator@constrained) {
    parameter_values(distribution) <- utils::relist(result[["par"]], skeleton)
  } else {
    parameter_uvalues(distribution) <- utils::relist(result[["par"]], skeleton)
  }

  estimates <- parameter_values(distribution, which="free")

  return(estimates)
}

# -2 times the sum of log spacings of the cdf at the ordered data (objective of the maximum spacing estimator)
spacings_objective <- function(distribution, data) {
  x <- sort(data)

  # spacings from the lower tail of the cdf where it is below 1/2 and from the upper tail otherwise, to avoid
  # cancellation when the cdf is close to 1
  lower <- c(0, cdf(distribution, x), 1)
  upper <- c(1, cdf(distribution, x, lower.tail=FALSE), 0)
  spacings <- ifelse(lower[-1] <= 0.5, diff(lower), -diff(upper))

  # ties: zero spacings between equal observations are replaced by the density at the tied value
  tied <- c(FALSE, diff(x) == 0, FALSE)
  if (any(tied)) spacings[tied] <- pdf(distribution, x[which(tied)])

  if (any(!is.finite(spacings)) || any(spacings <= 0)) return(Inf)

  -2 * sum(log(spacings))
}

#' @rdname parameter-estimation
#' @export
parameter_start <- S7::new_generic("parameter_start", "distribution", function(distribution, data) {
  S7::S7_dispatch()
})

S7::method(parameter_start, Distribution) <- function(distribution, data) {
  estimates <- try(parameter_estimates(distribution, Mme(), data), silent=TRUE)
  if (!inherits(estimates, "try-error")) distribution <- set_start_values(distribution, estimates)
  return(distribution)
}


#' @rdname parameter-estimation
#' @export
parameter_inference <- S7::new_generic("parameter_inference", c("distribution", "inference_method"), function(distribution, inference_method, data){
  data <- stats::na.omit(data)
  S7::S7_dispatch()
})

S7::method(parameter_inference, list(Distribution, DefaultMethod)) <- function(distribution, inference_method, data) {
  rlang::inform(message = "Computing normal theory SE and CIs...")
  # forward the estimator and ci_level, unless overriden in args
  args <- utils::modifyList(
    list(estimator = inference_method@estimator, ci_level = inference_method@ci_level),
    inference_method@args
  )
  inference_method <- do.call(NormalTheory, args)
  parameter_inference(distribution, inference_method, data)
}

S7::method(parameter_inference, list(Distribution, NormalTheory)) <- function(distribution, inference_method, data) {
  if (!S7::S7_inherits(inference_method@estimator, Mle)) {
    rlang::warn(
      sprintf(
        "Normal theory standard errors and confidence intervals assume maximum likelihood estimates; they may be invalid for %s estimates.",
        S7::S7_class(inference_method@estimator)@name
      ),
      class = "DistributionS7_warning_normal_theory"
    )
  }
  estimates <- parameter_estimates(distribution, inference_method@estimator, data)
  # in case we want to dynamically change support of pars
  distribution <- parameter_start(distribution, data)
  parameter_values(distribution) <- estimates
  vcov <- compute_vcov(distribution, data, inference_method@constrained, inference_method@control)

  npar <- length(estimates)
  keys <- names(estimates)

  if (inference_method@constrained) {
    se <- sqrt(diag(vcov))
    lower <- qnorm(inference_method@lower, unlist(estimates), se)
    upper <- qnorm(inference_method@upper, unlist(estimates), se)
    return(estimates_table(distribution, estimates=estimates, se=se, lower=lower, upper=upper))
  }

  # compute limits on the unconstrained space
  uestimates <- unlist(parameter_uvalues(distribution, which="free"))
  se <- sqrt(diag(vcov))
  lower <- setNames(qnorm(inference_method@lower, uestimates, se), keys)
  upper <- setNames(qnorm(inference_method@upper, uestimates, se), keys)

  # convert to constrained space; parameters are looked up by key, as they may belong to a nested distribution
  pars <- parameters(distribution)
  for (key in keys) {
    par <- pars[[key]]
    lower[[key]] <- constrain(par, lower[[key]])
    upper[[key]] <- constrain(par, upper[[key]])
    # reverse limits when they are fliped (due to max-exp(uvalue) transform)
    if (lower[[key]] > upper[[key]]) {
      tmp <- upper[[key]]
      upper[[key]] <- lower[[key]]
      lower[[key]] <- tmp
    }
  }

  # compute Jacobian of the inverse transform
  derivatives <- unlist(parameter_properties(distribution, property="derivative", which="free"))
  jac <- if (npar == 1) matrix(derivatives) else diag(derivatives)
  # compute SE on the constrained space using delta method
  vcov <- jac %*% vcov %*% jac
  se <- sqrt(diag(vcov))

  return(estimates_table(distribution, estimates=estimates, se=se, lower=lower, upper=upper))
}

S7::method(parameter_inference, list(Distribution, Bootstrap)) <- function(distribution, inference_method, data) {
  if (inference_method@samples < 1L) rlang::abort("Bootstrap requires at least one sample.")

  estimator <- inference_method@estimator
  estimator@silent <- TRUE

  fitted <- fit_distribution(distribution, estimator, data)
  estimates <- parameter_values(fitted, which="free")
  keys <- names(estimates)

  # warm start optimization from the estimates on the full data
  warm_estimator <- estimator
  if (S7::prop_exists(estimator, "start")) warm_estimator@start <- estimates

  boot_fn <- function() {
    data_boot <- bootstrap_data(inference_method, fitted, data)
    result <- try(parameter_estimates(fitted, warm_estimator, data_boot), silent=TRUE)
    if (inherits(result, "try-error"))
      result <- try(parameter_estimates(fitted, estimator, data_boot), silent=TRUE)
    inference_method@callback()

    if (inherits(result, "try-error")) return(rep(NA_real_, length(keys)))
    unlist(result)[keys]
  }

  draws <- replicate(inference_method@samples, boot_fn())
  draws <- matrix(draws, ncol=length(keys), byrow=length(keys) > 1, dimnames=list(NULL, keys))

  failed <- !stats::complete.cases(draws)
  if (all(failed)) rlang::abort("Estimation failed on all bootstrap samples.")
  if (any(failed))
    rlang::warn(sprintf("%i of %i bootstrap samples failed and were dropped.", sum(failed), length(failed)))
  valid_draws <- draws[!failed, , drop=FALSE]

  se <- apply(valid_draws, 2, stats::sd)
  probs <- c(inference_method@lower, inference_method@upper)
  lower <- setNames(numeric(length(keys)), keys)
  upper <- setNames(numeric(length(keys)), keys)

  for (key in keys) {
    if (inference_method@ci_method == "percentile") {
      # percentile intervals are invariant to monotone transformations, so they respect the parameter support
      limits <- stats::quantile(valid_draws[, key], probs, names=FALSE)
    } else {
      # basic intervals are computed on the unconstrained space and transformed back
      par <- parameters(fitted)[[key]]
      uestimate <- unconstrain(par, estimates[[key]])
      udraws <- unconstrain(par, valid_draws[, key])
      ulimits <- 2 * uestimate - stats::quantile(udraws, rev(probs), names=FALSE)
      limits <- sort(constrain(par, ulimits))
    }
    lower[[key]] <- limits[1]
    upper[[key]] <- limits[2]
  }

  result <- estimates_table(fitted, estimates=estimates, se=se, lower=lower, upper=upper)
  attr(result, "bootstrap") <- list(
    samples = inference_method@samples,
    valid = sum(!failed),
    type = inference_method@type,
    ci_method = inference_method@ci_method,
    estimates = draws
  )

  return(result)
}

# helpers----

# box constraints (e.g., L-BFGS-B) cannot express parameters whose support is not an interval
check_box_constraints <- function(distribution) {
  support <- parameter_properties(distribution, "support", which="free")
  simplex <- vapply(support, S7::S7_inherits, logical(1), class=Simplex)
  if (any(simplex)) rlang::abort(c(
    "Constrained optimization is not supported for parameters on a simplex.",
    i = sprintf("Parameter(s): %s.", paste0("`", names(support)[simplex], "`", collapse=", ")),
    i = "Use `constrained = FALSE`."
  ))
}

compute_vcov <- function(distribution, data, constrained, control) {
  if (constrained) {
    check_box_constraints(distribution)
    skeleton <- parameter_values(distribution, which="free")

    objective <- function(par, d, data) {
      parameter_values(d) <- utils::relist(par, skeleton)
      likelihood(d, data, log=TRUE, factor=-1)
    }
  } else {
    skeleton <- parameter_uvalues(distribution, which="free")

    objective <- function(par, d, data) {
      parameter_uvalues(d) <- utils::relist(par, skeleton)
      likelihood(d, data, log=TRUE, factor=-1)
    }
  }

  hessian <- try(
    stats::optimHess(par=unlist(skeleton), fn=objective, d=distribution, data=data, control=control),
    silent=TRUE
  )

  if (inherits(hessian, "try-error")) rlang::abort("Approximating the hessian failed.")

  vcov <- try(solve(hessian))

  if (inherits(vcov, "try-error")) rlang::abort("Could not compute the variance-covariance matrix.")

  return(vcov)
}

estimates_table <- function(distribution, estimates, se, lower, upper) {
  output <- data.frame(
    key = unlist(parameter_properties(distribution, property="key", which="free")),
    label = unlist(parameter_properties(distribution, property="label", which="free")),
    estimate = unlist(estimates)
  )
  if (!missing(se))
    output[["se"]] <- unlist(se)
  output[["lower"]] <- unlist(lower)
  output[["upper"]] <- unlist(upper)
  return(output)
}
