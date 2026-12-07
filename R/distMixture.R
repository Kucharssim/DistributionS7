#' @title Mixture distribution
#' @description Create a finite mixture of continuous distributions.
#'
#' @param ... At least two objects of class [DistributionContinuous][distributions], the mixture components.
#'   Components can be named (e.g., `a = Normal(0, 1)`); unnamed components are named by their position (`c1`, `c2`,
#'   ...). Names must be unique.
#' @param weights Mixture weights: a numeric vector with one element per component, with elements in \eqn{[0, 1]}
#'   that sum to 1. Defaults to equal weights. Can be fixed with [fixed()].
#'
#' @details
#' The density of the mixture is \eqn{f(x) = \sum_k \omega_k f_k(x)} and the distribution function is
#' \eqn{F(x) = \sum_k \omega_k F_k(x)}. The weights are a single [Parameter()] on a [Simplex()] support.
#'
#' The quantile function has no closed form and is computed by numerical root finding. The expectation and variance
#' are computed from the moments of the components.
#'
#' The support of the mixture spans from the smallest lower bound to the largest upper bound of the component
#' supports.
#'
#' The parameters of the components are accessed by the component name and the parameter key, separated by a dot
#' (e.g., `c1.mu`, `c2.sigma`); the mixture weights by `weights`.
#'
#' @examples
#' mix <- MixtureContinuous(Normal(0, 1), Normal(3, 0.5), weights = c(0.7, 0.3))
#' parameter_values(mix)
#' pdf(mix, c(0, 3))
#' cdf(mix, 1)
#' qf(mix, 0.5)
#' rng(mix, 5)
#'
#' @family distributions
#' @export
MixtureContinuous <- S7::new_class(
  name = "MixtureContinuous",
  parent = DistributionContinuous,
  properties = list(
    weights = Parameter,
    components = S7::new_property(
      class = S7::class_list,
      validator = function(value) {
        if (length(value) < 2) return("must contain at least two components")
        if (!all(vapply(value, S7::S7_inherits, logical(1), class = DistributionContinuous))) return("All components must be of class `DistributionContinuous`")
      }
    )
  ),
  constructor = function(..., weights) {
    components <- rlang::list2(...)
    K <- length(components)
    # unnamed components are named by their position
    nms <- if (is.null(names(components))) rep("", K) else names(components)
    nms[nms == ""] <- paste0("c", seq_len(K))[nms == ""]
    if (anyDuplicated(nms)) cli::cli_abort("Component names must be unique, found duplicated {.val {unique(nms[duplicated(nms)])}}.")
    names(components) <- nms
    if (missing(weights)) weights <- rep(1/K, K)
    if (length(weights) != K) cli::cli_abort("{.arg weights} must have the same length as {.arg components} ({K}).")

    S7::new_object(
      S7::S7_object(),
      name = "Mixture",
      support = mixture_support(components),
      weights = Parameter(key = "weights", name = "weights", label = "\\omega", value = weights, support = Simplex(K)),
      components = components
    )
  },
  validator = function(self) {
    if (length(self@weights@value) != length(self@components)) return("@weights must have the same length as @components")
  }
)

# union of the (evaluated) component supports
mixture_support <- function(components) {
  supports <- lapply(components, support)
  Real(
    min = min(vapply(supports, \(s) s@min, numeric(1))),
    max = max(vapply(supports, \(s) s@max, numeric(1)))
  )
}

# log(sum(exp(.))) over the rows of a matrix, safe when all elements of a row are -Inf
log_sum_exp_rows <- function(m) {
  mx <- apply(m, 1, max)
  out <- mx + log(rowSums(exp(m - mx)))
  out[is.infinite(mx) & mx < 0] <- -Inf
  out
}

# the component supports can depend on their parameters, so the support is recomputed on request
S7::method(support, MixtureContinuous) <- function(object) mixture_support(object@components)

S7::method(pdf, MixtureContinuous) <- function(distribution, x, log = FALSE) {
  log_w <- log(distribution@weights@value)
  lpds <- vapply(distribution@components, pdf, numeric(length(x)), x = x, log = TRUE)
  lpds <- matrix(lpds, nrow = length(x))
  out <- log_sum_exp_rows(sweep(lpds, 2, log_w, "+"))

  if (log) out else exp(out)
}

S7::method(cdf, MixtureContinuous) <- function(distribution, q, lower.tail = TRUE, log.p = FALSE) {
  log_w <- log(distribution@weights@value)
  lcdfs <- vapply(distribution@components, cdf, numeric(length(q)), q = q, lower.tail = lower.tail, log.p = TRUE)
  lcdfs <- matrix(lcdfs, nrow = length(q))
  out <- log_sum_exp_rows(sweep(lcdfs, 2, log_w, "+"))

  if (log.p) out else exp(out)
}

S7::method(qf, MixtureContinuous) <- function(distribution, p, lower.tail = TRUE, log.p = FALSE) {
  if (log.p) p <- exp(p)
  if (!lower.tail) p <- 1 - p

  support <- support(distribution)

  vapply(p, function(prob) {
    if (is.na(prob) || prob < 0 || prob > 1) return(NaN)
    if (prob == 0) return(support@min)
    if (prob == 1) return(support@max)

    # the mixture quantile lies between the smallest and the largest component quantile
    qs <- vapply(distribution@components, qf, numeric(1), p = prob)
    lower <- min(qs)
    upper <- max(qs)
    if (lower == upper) return(lower)

    stats::uniroot(
      \(q) cdf(distribution, q) - prob,
      lower = lower, upper = upper, tol = 1e-10
    )[["root"]]
  }, numeric(1))
}

S7::method(rng, MixtureContinuous) <- function(distribution, n) {
  K <- length(distribution@components)
  k <- sample.int(K, size = n, replace = TRUE, prob = distribution@weights@value)

  x <- numeric(n)
  for (i in seq_len(K)) {
    idx <- which(k == i)
    if (length(idx) > 0) x[idx] <- rng(distribution@components[[i]], n = length(idx))
  }

  x
}

S7::method(expectation, MixtureContinuous) <- function(distribution, ...) {
  means <- vapply(distribution@components, expectation, numeric(1), ...)
  sum(distribution@weights@value * means)
}

S7::method(variance, MixtureContinuous) <- function(distribution, ...) {
  w <- distribution@weights@value
  means <- vapply(distribution@components, expectation, numeric(1), ...)
  vars <- vapply(distribution@components, variance, numeric(1), ...)
  sum(w * (vars + means^2)) - sum(w * means)^2
}


# parameters of the mixture: the weights, followed by the parameters of the components; the parameters of a component
# are prefixed by the component name (e.g., `a.mu`), and the key of each returned parameter is set to that flat name
S7::method(parameters, MixtureContinuous) <- function(distribution, which = c("all", "free", "fixed"), ...) {
  which <- match.arg(which)

  weights <- distribution@weights
  include_weights <- which == "all" || (which == "free") == weights@free
  pars <- if (include_weights) list(weights = weights) else list()

  for (nm in names(distribution@components)) {
    comp_pars <- parameters(distribution@components[[nm]], which = which)
    keys <- paste0(nm, ".", names(comp_pars))
    for (i in seq_along(comp_pars)) {
      par <- comp_pars[[i]]
      par@key <- keys[[i]]
      pars[[keys[[i]]]] <- par
    }
  }

  return(pars)
}

# split named values by the component they belong to, and set them with `setter` (the values or the uvalues setter)
set_mixture_values <- function(distribution, value, setter) {
  value <- as.list(value)
  matched <- logical(length(value))

  if (!is.null(value[["weights"]])) {
    distribution@weights <- setter(distribution@weights, value[["weights"]])
    matched[names(value) == "weights"] <- TRUE
  }

  for (nm in names(distribution@components)) {
    prefix <- paste0(nm, ".")
    idx <- startsWith(names(value), prefix) & !matched
    if (!any(idx)) next
    sub <- value[idx]
    names(sub) <- substring(names(sub), nchar(prefix) + 1)
    distribution@components[[nm]] <- setter(distribution@components[[nm]], sub)
    matched <- matched | idx
  }

  for (key in names(value)[!matched]) rlang::warn(sprintf("Parameter `%s` was not found", key))

  return(distribution)
}

S7::method(`parameter_values<-`, MixtureContinuous) <- function(distribution, value) {
  set_mixture_values(distribution, value, function(object, value) {
    if (is.parameter(object)) object@value <- value else parameter_values(object) <- value
    object
  })
}

# the default method recreates the distribution from its (flat) parameter values, which does not apply to mixtures;
# the parameters are validated when they are set, so the estimates are set in place and the object is validated
S7::method(fit_distribution, list(MixtureContinuous, Estimator)) <- function(distribution, estimator, data) {
  estimates <- parameter_estimates(distribution, estimator, data)
  parameter_values(distribution) <- estimates

  distribution@support <- mixture_support(distribution@components)
  S7::validate(distribution)

  assertthat::assert_that(all(inside(distribution, data)), msg = "data are outside of the distribution support")
  return(distribution)
}

S7::method(`parameter_uvalues<-`, MixtureContinuous) <- function(distribution, value) {
  set_mixture_values(distribution, value, function(object, value) {
    if (is.parameter(object)) object@uvalue <- value else parameter_uvalues(object) <- value
    object
  })
}