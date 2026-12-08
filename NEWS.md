# DistributionS7 0.1.6

## Added
* Maximum spacing estimator `Mse()` for continuous distributions. Unlike the MLE, it remains well defined when the likelihood is unbounded, e.g., for the shift of shifted distributions with shape parameter below 1.
* Mixtures of continuous distributions via `MixtureContinuous(...)`, with the components passed as (optionally named) arguments; unnamed components are named `c1`, `c2`, ... The mixture weights are a parameter on the new `Simplex()` support.
  * Parameters of the components are accessed by flat keys `<component>.<parameter>` (e.g., `c1.mu`), and the weights by `weights`, in `parameters()`, `parameter_values()`, `parameter_values<-` and `parameter_uvalues<-`.
  * Mixtures can be fitted with `fit()` using numerical optimization (e.g., `Mle()`, `Mse()`). Constrained optimization (`constrained = TRUE`) is not supported for the weights.
* Numerical optimization supports vector-valued parameters.

## Fixed
* Setting parameter values of shifted distributions (`parameter_values<-`, `parameter_uvalues<-`) now also sets the parameters of the unshifted distribution. Previously, generic numerical optimization (e.g., `Mle(optim = TRUE)`) only estimated the shift.
* `Mle(optim = TRUE)` keeps the class of the distribution, such that all parameters of distributions with nested parameters (e.g., shifted distributions, mixtures) are estimated.
* Constrained optimization (`constrained = TRUE`) only uses the limits of the free parameters. Previously, the limits were misaligned with the parameters when some parameters were fixed.
* Improved stability of SkewedGeneralizedT
* Fixed stretched Beta pdf() (adjustment for jacobian term)
* Triangular `cdf()` respects `lower.tail = FALSE` (previously, the lower tail was returned), computes the upper tail without cancellation, and no longer returns `NaN` at the lower bound when the mode is at the lower bound.
* Amoroso `cdf()` and `qf()` were reversed when `theta` and `beta` have opposite signs (previously, only the sign of `theta` was taken into account). The tails are now computed directly instead of as complements.
* Gamma and inverse gamma `Mle()` respect a fixed scale, rate or mean. Previously, the shape was estimated as if the second parameter was free. In that case, the estimates are now found by numerical optimization of the likelihood; when both parameters are free, or the shape is fixed, the analytic solution is still used (the shape is now found by root finding instead of `optim()`).
* Weibull `Mme()` returned a scale estimate when the scale was fixed (and none when the shape was fixed). As a consequence, `Mle()` with a fixed scale overwrote it with the moment estimate during the start, and estimated the shape for the wrong scale.
* Wald `cdf()` no longer returns `NaN` for large `lambda / mu` (above ~355), where `exp(2 * lambda / mu)` overflowed; the cdf is computed on the log scale, and the upper tail directly instead of as `1 - cdf`. `cdf(..., log.p = TRUE)` no longer errors. As a consequence, `qf()` and plots work for such distributions.
* Wald `qf()` solves for the quantile to high precision (previously ~1e-4 relative error) and on the requested tail and scale.
* `fit()` and `parameter_inference()` of the skew t and skew Cauchy distributions no longer fail with "object 'skew_normal' not found". The start values come from the method of moments estimates of the skew normal, and keep the fixed parameters (previously, a fixed `nu` of the skew t would have become free).
* `parameter_inference()` with `DefaultMethod()` for the shifted exponential distribution failed with "subscript out of bounds" when both parameters were free, and gave wrong intervals when one was fixed (the shift was ignored). It now computes exact intervals for the rate/scale and the shift from pivotal quantities.
* `Bootstrap(ci_method = "basic")` no longer fails after resampling for distributions with nested parameters (e.g., shifted distributions).
* Laplace `Mme()` with a fixed `mu` no longer fails with "object 'mu' not found".
* `Uniform()` validates that `min < max`, and `Triangular()` that `a < b` and `a <= c <= b`, with clear error messages. Previously, invalid parameters were accepted (and Uniform failed later with an error about its support).
* `parameter_values<-` and `parameter_uvalues<-` set all parameters at once, so that the distribution is validated only after all parameters are updated. Previously, validators constraining several parameters jointly could fail on intermediate states (e.g., setting `min` above the old `max` before updating `max`).
* P-P plot (`plot_pp()`) axis labels were swapped: the x-axis shows the empirical probabilities of the ordered data ("Sample") and the y-axis the hypothesized cdf at the ordered data ("Theoretical"). The plotted points and the confidence band are unchanged.
* Plots of the pdf, cdf and quantile function with `density` or `probability` can be converted to interactive (plotly) plots, e.g., in JASP: the probability labels use a data frame as their data, the segment from a density point to zero has an explicit `xend`, and the tangent lines of the cdf no longer carry the point of tangency as `x`. The shaded probability areas of the cdf and quantile function plots still cannot be converted (plotly does not support ribbons in the y orientation).
* Start values of numerical optimization (from the `start` estimator, a start list, or `parameter_start()`) are only applied to free parameters, so they can no longer overwrite fixed parameters.
* Gamma (mean parametrization) `Mme()` with a fixed `mu` estimated the shape as `m / v` instead of `m^2 / v`. Inverse gamma (mean parametrization) inherited the error, as it is estimated as a gamma on 1/x.
* Wald (mean parametrization) `Mle()` of `lambda` with a fixed `mu` was only correct if `mu` equalled the sample mean; it now uses `n / sum((x - mu)^2 / (mu^2 * x))`.
* Wald (drift parametrization) `Mme()` with a fixed `sigma` ignored the fixed `nu` or `alpha`: the estimates are now `alpha = mean * nu` and `nu = alpha / mean` (previously `mean` and `1 / mean`).
* Noncentral chi-squared `Mme()` with a fixed `nu` no longer fails with "Property not found".
* Central F `Mme()` with a fixed `nu2` no longer fails with "Property not found", and estimates `nu1` given the mean implied by the fixed `nu2`. Noncentral F `Mme()` no longer fails (it passed an `S7::super()` object to `parameter_estimates()`).
* Negative binomial (probability parametrization) `Mme()` respects a fixed `p` or `k` (previously, the estimate of the other parameter ignored the fixed value). The (internal) skewness of the negative binomial had an operator precedence error.
* Symmetric generalized normal `qf()` with `lower.tail = FALSE` and `log.p = TRUE` returned wrong values or `NaN` (a bug in `gnorm::qgnorm()`, which is now worked around).
* Inverse gamma `qf()` with `log.p = TRUE` returned `NaN`.

## Changed
* The warning of `parameter_inference()` with `NormalTheory()` for estimators other than `Mle()` has the condition class `DistributionS7_warning_normal_theory`, so it can be caught by class instead of by its message.
* Inverse gamma: the documentation explains that `theta`, `lambda` and `mu` are defined on 1/x (the scale, rate, and mean of 1/x), and how they relate to the usual parametrization. The parameter names are now "scale of 1/x", "rate of 1/x", and "mean of 1/x". The parametrization itself is unchanged.
* `nfree()` and `nfixed()` count the dimensions of the unconstrained parameter space, i.e., vector-valued parameters count with their degrees of freedom (e.g., K-1 for the weights of a mixture of K components). This affects the degrees of freedom of information criteria for such distributions.
* Upgraded to be compatible with S7 1.0.0.
* Labels in PDF/CDF/QF plots are drawn after everything else, so they are layed on top of all layers (and always visible).
* Labels in PDF/CDF/QF are prettier (larger fontsize, unified style: colored background, black text and borders).
* Tangent density lines in CDF/QF plots are drawn after the CDF/QF, so they are not overlayed by it.
* Improved fitting shifted distributions with MLE; including warnings if the MLE does not exist.



# DistributionS7 0.1.5
## Added
* Theoretical plots are now exported for continuous distributions.
* Bootstrap parameter inference via `parameter_inference()` with `Bootstrap()`, which gains arguments `type` (`"parametric"` or `"nonparametric"`) and `ci_method` (`"percentile"` or `"basic"`). `gof_test()` always uses a parametric bootstrap.

## Changed
* Plots no longer set position scales; the plotted range is added as data (`ggplot2::expand_limits()`), and the theoretical curves follow the final limits of the x scale. Any position scale can be added to the plots without re-creating limits.
* `stat_pdf()`, `stat_cdf()`, and `stat_cdf_interval()` take the range to compute over as the parameter `xlim` (like `ggplot2::stat_function()`), instead of `xmin`/`xmax` aesthetics.
* `plot_hist()` now covers all histogram bins and the full density curve.
* `BiasCorrected()` for the Exponential rate is now the unbiased `(n-1)/sum(x)` (was `(n-2)/sum(x)`).
* `parameter_inference()` with `DefaultMethod()` for the Exponential distribution computes exact chi-squared intervals instead of normal theory intervals, and no longer warns for estimators other than `Mle()`.
* Log-logistic `parameter_estimates()` supports only `Mme()` and `Mle()`, and fails with a clear error for other estimators.

## Fixed
* `BiasCorrected()` for the Normal distribution no longer applies the degrees of freedom correction when the mean is fixed. The documentation states that only the variance estimate is unbiased.
* Bootstrap `gof_test()` no longer errors when re-fitting fails with an estimator that has no `start` (e.g., `BiasCorrected()` or `Mme()`).
* `Normal(mu, tau)` can evaluate the pdf, cdf, quantile function and random numbers.

# DistributionS7 0.1.4
* Added the Shash distribution.

# DistributionS7 0.1.3

* Removed dependency on `jaspGraphs`.
* Fixed implementation of bootstrap `gof_test` with `estimated=TRUE`. Previous implementation erroneously did not fit the distribution on each bootstrap replicate.
