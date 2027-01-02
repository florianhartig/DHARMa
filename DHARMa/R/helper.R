#' Modified ECDF function
#'
#' @details Ensures symmetric ECDF (standard ECDF is <), and that 0 / 1 values are only produced if the data is strictly < > than the observed data.
#'
#' @keywords internal
DHARMa.ecdf <- function (x)
{
  x <- sort(x)
  n <- length(x)
  if (n < 1)
    stop(paste("DHARMa.ecdf - length vector < 1", x))
  vals <- unique(x)
  rval <- approxfun(vals, cumsum(tabulate(match(x, vals)))/ (n +1),
                    method = "linear", yleft = 0, yright = 1, ties = "ordered")
  class(rval) <- c("ecdf", "stepfun", class(rval))
  assign("nobs", n, envir = environment(rval))
  attr(rval, "call") <- sys.call()
  rval
}



#' Calculate Residual Quantiles
#'
#' Calculates residual quantiles from a given simulation.
#'
#' @param simulations a matrix with simulations from a fitted model. Rows = observations, columns = replicate simulations.
#' @param observed a vector with the observed data.
#' @param integerResponse is the response integer-valued? Only has an effect for method = "traditional"; the rotation detects integer values itself (see details).
#' @param method the quantile randomization method used. See details.
#' @param rotation optional rotation of the residuals: either the covariance matrix of the response (e.g. from [getResponseCovariance]), or "estimated", in which case the covariance is estimated from the observed and simulated data. In [simulateResiduals] and [recalculateResiduals], "fitted" calculates the covariance with [getResponseCovariance]. See details.
#'
#' @details The function calculates residual quantiles from the simulated data. For continuous distributions and method = "traditional", this is the value of a linearly interpolated empirical distribution function of the simulations (see the history section).
#'
#' **Randomization procedure for discrete data**
#'
#' For discrete data, there are two options implemented.
#'
#' The current default (available since DHARMa 0.3.1, in its current form since DHARMa 0.6.0) is probability integral transform (PIT-) residuals (Smith, 1985; Dunn & Smyth, 1996; see also Warton, et al., 2017). With k the number of simulations smaller than the observed value and t the number of simulations equal to it, the residual is (k + U (t + 1)) / (nSim + 1), with U ~ U(0,1), i.e. the rank of the observation among the nSim + 1 values, with ties broken at random, spread uniformly within its cell. Under H0, this rank is uniform on 0, ..., nSim (shown for continuous values by Talts et al., 2018), and spreading it within its cell, as in randomized rank histograms (Heinrich, 2021), makes the residual exactly uniform on (0, 1) for continuous, discrete and mixed distributions, also for small nSim, if observations and simulations come from the same distribution, i.e. for a correct model with known parameters (for fitted models, the estimation of the parameters makes this approximate, as for all residuals). The same formula is the rank-cell randomized PIT of Wang et al. (2026, Eq. 8), and the rank of the observation, with ties broken at random, is the randomized conformal p-value used for outlier tests by Bates et al. (2023, Appendix A.3). Breaking ties at random corresponds to Monte Carlo tests (Dufour, 2006), and the denominator nSim + 1 instead of nSim corresponds to the exact Monte Carlo p-value (cf. Phipson & Smyth, 2010). They are never exactly 0 or 1; observations outside the simulation envelope have residuals < 1/(nSim + 1) or > nSim/(nSim + 1) (see [testOutliers]).
#'
#' \if{html}{\figure{residualCalculation.png}{options: width="700" alt="Four panels showing how a residual is calculated from nine simulated values"}}\if{latex}{\figure{residualCalculation.png}{options: width=5.5in}}
#'
#' The figure shows the calculation for one observation and nSim = 9 simulations: (a) PIT residual for a continuous response, (b) PIT residual for a discrete response with ties, (c) method = "traditional" for an integer response, (d) refit = TRUE. In (a) and (b), the black steps show the number of simulations below each value, divided by nSim + 1, and residuals in the red cells are simulation outliers (see [testOutliers]). In (c) and (d), the residual is read off the linearly interpolated empirical distribution function of the simulations (the dashed line shows the residual); the red bar in (c) shows the possible values of the observation after adding U(-0.5, 0.5). See also vignette("DHARMa", package = "DHARMa"), section "Exact definition and properties of the residuals".
#'
#' Before DHARMa 0.3.1, a different randomization procedure was used, in which uniform noise U(-0.5, 0.5) was added to observations and simulations for discrete distributions. For a completely discrete distribution, the two procedures should deliver equivalent results, but the second method has the disadvantage that (a) one has to know if the distribution is discrete (DHARMa tries to recognize this automatically), and (b) that it leads to inefficiencies for some distributions such as the Tweedie, which are partly continuous, partly discrete
#' (see e.g. [issue #168](https://github.com/florianhartig/DHARMa/issues/168) on DHARMa GitHub page).
#'
#' The traditional method remains available, e.g. to reproduce results of DHARMa <= 0.3.0, and is used internally for residuals with refit = TRUE (see below). For refit = FALSE, it is no longer recommended: observations below or above all simulations get residuals of exactly 0 or 1 (with probability 1/(nSim + 1) each under H0), so the residuals are not uniform under H0 (for 8000 observations simulated from the true model and nSim = 50, [testUniformity] rejected in all simulated cases), whereas PIT residuals are exactly uniform. [simulateResiduals], [recalculateResiduals] and [createDHARMa] therefore show a message when method = "traditional" is chosen with refit = FALSE ([issue #660](https://github.com/florianhartig/DHARMa/issues/660)).
#'
#' **History of the residual calculation**
#'
#' | Version | Residual calculation |
#' |:--------|:---------------------|
#' | up to 0.3.0 | method = "traditional" (0 / 1 outside the simulations) |
#' | 0.3.1 | PIT residuals as default, ties randomized between k / nSim and (k + t) / nSim (#168) |
#' | 0.3.3 to 0.5.1 | PIT, without ties k / nSim, not randomized within cells (#195) |
#' | since 0.4.1 | refit = TRUE uses method = "traditional" (#272) |
#' | since 0.5.1 | recalculateResiduals() does the same (#589) |
#' | since 0.6.0 | PIT residuals randomized within the cells (#653) |
#'
#' Numbers are DHARMa issues on GitHub (<https://github.com/florianhartig/DHARMa/issues>). The traditional method uses an empirical cumulative distribution function of the simulations that interpolates linearly between them (since DHARMa 0.2.1). DHARMa 0.3.1 used it also for PIT residuals without ties; because this failed for constant simulations, the interpolation was removed in 0.3.3. Residuals simulated with refits are continuous also for discrete responses, so that PIT would not randomize discrete observations; therefore, refit = TRUE uses the traditional method.
#'
#' The k / nSim residuals of DHARMa 0.3.3 to 0.5.1 lie on a grid of nSim + 1 values. Under H0, P(residual <= q) = (floor(q nSim) + 1) / (nSim + 1) instead of q (e.g. 0.51 instead of 0.5 for nSim = 50), so they are not uniform even for continuous responses. For 8000 observations simulated from the true model, [testUniformity] rejected in all simulated cases for nSim = 50 and in about 10% for nSim = 250 (alpha = 0.05). For discrete responses, an observation equal to the most extreme of its simulated values fell into the outer cell with probability of about 1/t instead of 1/(t + 1), so that [testOutliers] found too many outliers for a correct model (for 8000 Poisson observations, it rejected in 99.7% of the simulated cases for nSim = 50 and in 31% for nSim = 250). Since DHARMa 0.6.0, PIT residuals are randomized within the cells as described above, which removes this bias for all tests and plots that use the residuals ([issue #653](https://github.com/florianhartig/DHARMa/issues/653)). This does not make every test more powerful: at the same rate of false positives, tests on the old residuals can have more power against some alternatives and less against others, in particular with few simulations or small data sets.
#'
#' Residuals with refit = TRUE (method = "traditional") are not exactly uniform either: observations outside the simulation envelope get exactly 0 or 1 (with probability 1/(nSim + 1) each under H0). For 8000 observations and nSim = 50, [testUniformity] rejected in all simulated cases. For continuous responses with many exact zeros (e.g. Tweedie or hurdle Gamma models), the residuals of the zeros are not randomized, so that tests often reject correct models; use refit = FALSE for these (#608).
#'
#' **Rotation (optional)**
#'
#' The getQuantile function includes an additional option to rotate residuals prior to calculating the quantile residuals. This option should ONLY be used when the fitted model includes a temporal, spatial or phylogenetic covariance structure, such as an AR1, spatial or phylogenetic random effect.
#'
#' For these models, residuals calculated from unconditional simulations will include the specified covariance structure, which will trigger e.g. temporal autocorrelation tests and can inflate type I errors of other tests. The idea of the rotation is to rotate the residual space according to the covariance structure of the fitted model, such that the rotated residuals are uncorrelated, and for linear Gaussian models independent (provided the fitted model is correct).
#'
#' The rotation must use the covariance of the simulations, i.e. residuals should be simulated unconditionally (`simulateREs = "unconditional"` in [simulateResiduals]; not needed for `mgcv::bam` models with AR1 errors and `mmrm` models, whose simulations always contain the correlated errors). Observed and simulated data are both multiplied by \eqn{L^{-1}}, where \eqn{L} is the lower Cholesky factor of the covariance matrix, before the quantile residuals are calculated. There are two options for the covariance matrix:
#'
#' * The covariance of the response implied by the fitted model. For `glmmTMB` models, `mgcv::bam` models with AR1 errors and `mmrm` models, it is calculated by [getResponseCovariance] (`rotation = "fitted"` in [simulateResiduals]). Note that for non-Gaussian models, the covariance of the random effects on the link scale (e.g. from `VarCorr()`) is not the covariance of the response and over-corrects.
#' * `"estimated"`: the covariance is estimated from the observed data together with the simulations. Because observed and simulated data enter the estimate symmetrically, the rotated observation is exchangeable with the rotated simulations if the model is correct, so the residuals are uniform for any number of simulations (in earlier DHARMa versions, the estimate used only the simulations, which made the residuals too wide unless the number of simulations was much larger than the number of observations). The precision of the estimated covariance, and thus how well the rotation removes the correlation, still depends on the number of simulations relative to the number of observations; with fewer than 5 simulations per observation, DHARMa shows a message. Estimating the covariance may be slow for many observations.
#'
#' For integer responses (all observed and simulated values are whole numbers, e.g. counts), uniform noise U(-0.5, 0.5) is added to observations and simulations before the rotation, and its variance (1/12) to the diagonal of a supplied covariance matrix (which must therefore be a covariance, not a correlation matrix). Otherwise, the preceding observations would decide how ties between observed and simulated values are broken, which creates autocorrelation of the residuals in correct models. Other ties, e.g. of proportions, means of counts (`aggregateBy = mean` in [recalculateResiduals]; use the default `sum`), counts in steps larger than 1 or the zeros of Tweedie models, are not treated in this way, so tests on rotated residuals can be unreliable for them.
#'
#' The rows and columns of a covariance matrix must be in the order of the residuals. Because \eqn{L} is triangular, a rotated residual is a combination of its observation and the observations before it in the data. For spatial and phylogenetic data, which have no natural order, the individual rotated residuals therefore depend on the row order of the data (they are uncorrelated for any order). [testDispersion] uses the unrotated simulations and observations and is therefore not affected by the rotation.
#'
#' For Gaussian models, tests on rotated residuals are typically strongly conservative, because the covariance (fitted, or estimated from simulations with the fitted parameters) was estimated from the same data: the fitted correlation parameters absorb the correlation at short lags (e.g. lag 1 for an AR1 model), and the fitted variances and fixed effects fix the spread and mean of the rotated residuals. For correct Gaussian AR1 models, temporal autocorrelation and uniformity tests rejected rarely in simulations (0-2 % at the 5 % level), so a non-significant result says little. For non-Gaussian responses, the rotation removes the correlation of the rotated responses, but the quantile residuals calculated from them are not independent and can remain negatively correlated, in particular for random effects with a large variance, and more so with strong correlation. Tests are therefore only approximately valid and can reject correct models more often than nominal (see [getResponseCovariance] for rates in simulations). See [testTemporalAutocorrelation] for a practical example and vignette("DHARMaForCovarianceStructures", package = "DHARMa") for worked examples.
#'
#' The rotation corresponds to the "normalized" residuals of `nlme::gls()` models (`residuals(fit, type = "normalized")`; see also `nlme::Variogram()` and `nlme::ACF()` with `resType = "normalized"`).
#'
#' @references
#'
#' Smith, J. Q. "Diagnostic checks of non-standard time series models." Journal of Forecasting 4.3 (1985): 283-291.
#'
#' Dunn, P.K., & Smyth, G.K. (1996). Randomized quantile residuals. Journal of Computational and Graphical Statistics 5, 236-244.
#'
#' Warton, David I., Loïc Thibaut, and Yi Alice Wang. "The PIT-trap—A “model-free” bootstrap procedure for inference about regression models with discrete, multivariate responses." PloS one 12.7 (2017).
#'
#' Talts, S., Betancourt, M., Simpson, D., Vehtari, A., & Gelman, A. (2018). Validating Bayesian inference algorithms with simulation-based calibration. arXiv:1804.06788.
#'
#' Heinrich, C. (2021). On the number of bins in a rank histogram. Quarterly Journal of the Royal Meteorological Society 147, 544-556. doi:10.1002/qj.3932
#'
#' Dufour, J.-M. (2006). Monte Carlo tests with nuisance parameters: A general approach to finite-sample inference and nonstandard asymptotics. Journal of Econometrics 133, 443-477. doi:10.1016/j.jeconom.2005.06.007
#'
#' Phipson, B., & Smyth, G. K. (2010). Permutation p-values should never be zero: calculating exact p-values when permutations are randomly drawn. Statistical Applications in Genetics and Molecular Biology 9(1). doi:10.2202/1544-6115.1585
#'
#' Bates, S., Candès, E., Lei, L., Romano, Y., & Sesia, M. (2023). Testing for outliers with conformal p-values. The Annals of Statistics 51, 149-178. doi:10.1214/22-AOS2244
#'
#' Wang, W.-T., Tzeng, S., Fan, Y.-T., & Huang, H.-C. (2026). Calibrated predictive distributions from sample-based generators. arXiv:2609.19035.
#'
#' @return a numeric vector of residuals between 0 and 1, one per observation (row of simulations).
#' @seealso [simulateResiduals], [recalculateResiduals], [testOutliers]
#' @example inst/examples/getQuantileHelp.R
#' @export
getQuantile <- function(simulations, observed, integerResponse,
                        method = c("PIT", "traditional"), rotation = NULL){

  method = match.arg(method)

  n = length(observed)
  if(nrow(simulations) != n) stop("DHARMa::getquantile: wrong dimension of simulations")
  # the rotation mixes observations: NA observations are left out, with their rows of the covariance
  if(!is.null(rotation) && anyNA(observed)){
    ok = !is.na(observed)
    if(length(dim(rotation)) == 2 && all(dim(rotation) == n)) rotation = rotation[ok, ok]
    res = rep(NA_real_, n)
    res[ok] = getQuantile(simulations[ok, , drop = FALSE], observed[ok], integerResponse, method, rotation)
    return(res)
  }
  nSim = ncol(simulations)


  if(method == "traditional"){

    if(!is.null(rotation)) stop("rotation can only be used with PIT residuals")

    if(integerResponse == FALSE){

      if(any(duplicated(observed))) message("Model family was recognized or set as continuous, but duplicate values were detected in the response. Consider if you are fitting an appropriate model.")

      values = as.vector(simulations)[duplicated(as.vector(simulations))]
      values = values[!is.na(values)] # failed refits give NA simulations
      if(length(values) > 0){
        if(all(values%%1 == 0)){
          integerResponse = TRUE
          message("Model family was recognized or set as continuous, but duplicate values were detected in the simulation - changing to integer residuals (see ?simulateResiduals for details).")
        } else {
          message("Duplicate non-integer values found in the simulation. If this is because you are fitting a non-integer valued discrete response model, note that DHARMa does not perform appropriate randomization for such cases.")
        }

      }
    }

    scaledResiduals = rep(NA, n)
    for (i in 1:n){
      if(integerResponse == TRUE){
        scaledResiduals[i] <- DHARMa.ecdf(simulations[i,] + runif(nSim, -0.5, 0.5))(observed[i] + runif(1, -0.5, 0.5))
      }else{
        scaledResiduals[i] <- DHARMa.ecdf(simulations[i,])(observed[i])
      }
    }

  } else {

    if(anyNA(simulations)) stop("DHARMa::getQuantile: the simulations contain NA values, PIT residuals cannot be calculated. Please check the simulations of the fitted model.")

    # optional rotation before PIT
    if(!is.null(rotation)){
      # fixes #664 (the rotation orders tied counts by the preceding observations, which creates autocorrelation): break ties at random before the rotation
      if(isIntegerValued(simulations) && isIntegerValued(observed)){
        observed = observed + runif(n, -0.5, 0.5)
        simulations = simulations + runif(length(simulations), -0.5, 0.5)
        if(length(dim(rotation)) == 2 && all(dim(rotation) == n)) rotation = rotation + diag(n) / 12 # variance of the noise
      }
      if(is.character(rotation) && identical(rotation, "estimated")){
        if(nSim < 5 * n) message("DHARMa: rotation = \"estimated\" with ", nSim, " simulations for ", n, " residuals. With fewer than 5 simulations per residual, the estimated covariance is imprecise, which can reduce the power of residual tests. Consider increasing the number of simulations or using rotation = \"fitted\" (see ?getResponseCovariance).")
        # fixes #489 (covariance from observation and simulations together, so that the rotated observation is exchangeable with the rotated simulations)
        covar = Matrix::nearPD(cov(t(cbind(observed, simulations))))$mat
        L = t(as.matrix(Matrix::chol(covar)))
      }
      else if(is.matrix(rotation) || inherits(rotation, "Matrix")) {
        if(any(dim(rotation) != n)) stop("DHARMa::getQuantile - the rotation matrix must have one row and one column per residual (", n, ").")
        rotation = as.matrix(rotation)
        # fixes #664 (degenerate fitted covariance, e.g. correlation -> 1 with a very large variance, gave Inf / NaN and an uninformative chol() error)
        L = if(all(is.finite(rotation))) tryCatch(t(chol(rotation)), error = function(e) NULL) else NULL
        if(is.null(L)) stop("DHARMa::getQuantile - the covariance matrix for the rotation is degenerate (", if(all(is.finite(rotation))) "not positive definite" else "contains Inf, NaN or NA values", "). This happens, e.g., if the fitted covariance structure has a correlation near 1 or a very large variance. Check the convergence and the specification of the model. As a fallback, use rotation = \"estimated\".")
      }
      else if(is.character(rotation) && identical(rotation, "fitted")) stop("DHARMa::getQuantile - rotation = \"fitted\" is only available in simulateResiduals() and recalculateResiduals(). Otherwise, provide the covariance matrix, e.g. from getResponseCovariance().")
      else stop("DHARMa::getQuantile - wrong argument to rotation parameter.")
      observed <- forwardsolve(L, observed)
      simulations = forwardsolve(L, simulations)
    }

    # randomized PIT: rank of the observation among the nSim + 1 values, with ties
    # broken at random and a U(0,1) spread within the rank cell, exactly uniform under H0
    # fixes #653 (k / nSim lies on a grid and is not uniform)
    lower <- unname(rowSums(simulations < observed))
    ties <- unname(rowSums(simulations == observed))
    scaledResiduals <- (lower + runif(n) * (ties + 1)) / (nSim + 1)
  }
  return(scaledResiduals)
}

#' Simulation outliers
#'
#' @param res scaled residuals.
#' @param nSim number of simulations; if NULL (residuals given as a vector), only residuals equal to 0 or 1 are outliers.
#' @param margin lower, upper or both margins.
#'
#' @details Residuals below 1/(nSim + 1) or above nSim/(nSim + 1), i.e. in the outer cells of the randomized PIT (see [getQuantile]). For continuous responses and for method = "traditional", these are the observations outside the simulation envelope.
#'
#' @keywords internal
isOutlier <- function(res, nSim, margin = c("both", "upper", "lower")){
  margin = match.arg(margin)
  lower = if(is.null(nSim)) res <= 0 else res < 1/(nSim + 1)
  upper = if(is.null(nSim)) res >= 1 else res > nSim/(nSim + 1)
  switch(margin, both = lower | upper, upper = upper, lower = lower)
}

# outliers marked in plots: only observations strictly outside all simulations, because
# the outer cells also contain a random share of observations tied with the extreme simulations (#653).
# Rotated residuals: the stored observations and simulations are not rotated, so the residuals are used
plotOutlier <- function(simulationOutput){
  if(is.null(simulationOutput$simulatedResponse) || isTRUE(simulationOutput$rotated)) return(isOutlier(simulationOutput$scaledResiduals, simulationOutput$nSim) %in% TRUE)
  out = outliers(simulationOutput, strict = TRUE, return = "logical")
  !is.na(out) & out
}


#' Check dot operator
#'
#' @param name variable name
#' @param default variable default
#'
#' @details modified from https://github.com/lcolladotor/dots
#'
#' @keywords internal
checkDots <- function(name, default, ...) {
  args <- list(...)
  if(!name %in% names(args)) {
    ## Default value
    return(default)
  } else {
    ## If the argument was defined in the ... part, return it
    return(args[[name]])
  }
}


securityAssertion <- function(context = "Not provided", stop = FALSE){
  generalMessage = "Message from DHARMa: During the execution of a DHARMa function, some unexpected conditions occurred. Even if you didn't get an error, your results may not be reliable. Please check with the help if you use the functions as intended. If you think that the error is not on your side, I would be grateful if you could report the problem at https://github.com/florianhartig/DHARMa/issues \n\n Context:"
  if (stop == FALSE) warning(paste(generalMessage, context))
  else stop(paste(generalMessage, context))
}




#' Rank transform predictors
#'
#' @param x predictor variable
#'
#' @keywords internal

rankTransform <- function(x){
  if(all(is.na(x))) stop("no non-missing predictor values")
  pred = rank(x, ties.method = "average", na.last = "keep") # NA stays NA (omitted by the callers), not the highest rank
  pred = pred / max(pred, na.rm = TRUE)
  return(pred)
}
#rankTransform(rnorm(10))
#prs <- rankTransform(rnorm(10))

# text for "Last error:" in messages about failed refits, if the refits returned NA without an error
noRefitError <- "none, the refit returned NA (e.g. no convergence)"

# horizontal jitter of plotted points (jitterPoints, #616); fixed seed, user's random state restored
jitterPredictor <- function(x, jitterPoints){
  if(is.null(jitterPoints) || isFALSE(jitterPoints) || isTRUE(jitterPoints <= 0)) return(x)
  f = if(isTRUE(jitterPoints)) 0.3 else jitterPoints
  d = diff(sort(unique(x)))
  randomState = getRandomState(123)
  on.exit(randomState$restoreCurrent())
  jitter(x, amount = f * if(length(d) > 0) median(d) else 1)
}


#' Ensures the existence of a valid predictor to plot residuals against
#'
#' @param simulationOutput a DHARMa simulation output or an object that can be converted into a DHARMa simulation output.
#' @param predictor an optional predictor. If no predictor is provided, will try to extract the fitted value.
#' @keywords internal
ensurePredictor <- function(simulationOutput,
                            predictor = NULL){
  if(!is.null(predictor)){

    isFormula = inherits(predictor, "formula")
    predictor = getPredictor(simulationOutput, predictor)

    if(is.character(predictor)) {
      predictor = factor(predictor)
      # #612: no warning for character variables in the model data (e.g. form = ~.)
      if(!isFormula) warning("DHARMa: a character vector was provided as predictor and was converted to a factor. To remove this warning, please convert it to a factor before plotting.")
    }

  } else {

    predictor = simulationOutput$fittedPredictedResponse
    if(is.null(predictor)) stop("DHARMa: can't extract predictor from simulationOutput, and no predictor provided.")
  }
  return(predictor)
}


#' Get a predictor in the order of the residuals
#'
#' Evaluates a predictor for plotResiduals, recalculateResiduals, testCategorical, testQuantiles, testTemporalAutocorrelation and testSpatialAutocorrelation, and checks that it matches the residuals.
#'
#' A formula (e.g. ~x or ~log(x)) is evaluated in the data used to fit the model; other objects in the formula are taken from the environment of the formula. The data rows are taken in the order of the residuals, and rows that the model removed because of NAs are dropped. For models fitted without data argument, variables that are not in the model frame are taken from the environment of the formula, and an error is given if the model removed rows because of NAs. For mmrm models, which sort the rows, a formula with vectors from outside the data of the model (one value per observation or more) causes an error.
#'
#' A vector with one value per row of the data used to fit the model is reduced to the rows used in the fit (matched by row names, with a message). If tests or plots omitted observations with NA residuals, their values are dropped.
#'
#' For residuals grouped by [recalculateResiduals], a formula or a vector with one value per observation is aggregated per group, in the order of the grouped residuals. Values that are constant within groups are kept; numeric values that vary within groups are averaged (with a message); other values that vary within groups cause an error. Observations without group (NA) are dropped. A vector with one value per group is used as given, in the order of groupLevels, also if there is only one observation per group.
#'
#' @param simulationOutput a DHARMa object.
#' @param predictor a vector, or a one-sided formula with one variable or expression.
#' @param name the name of the argument, used in error messages.
#' @return the predictor as a vector with one value per residual, or NULL if predictor is NULL.
#' @keywords internal
getPredictor <- function(simulationOutput, predictor, name = "predictor"){

  if(is.null(predictor)) return(NULL)
  # observations with NA residuals were omitted, see omitNA(); vectors without them are used as given
  if(!is.null(simulationOutput$full)){
    if(!inherits(predictor, "formula") && length(predictor) == length(simulationOutput$scaledResiduals)) return(predictor)
    return(getPredictor(simulationOutput$full, predictor, name)[!is.na(simulationOutput$full$scaledResiduals)])
  }
  original = if(is.null(simulationOutput$original)) simulationOutput else simulationOutput$original
  isFormula = inherits(predictor, "formula")

  if(isFormula){
    expr = predictor[[2]]
    if(is.call(expr) && deparse(expr[[1]]) %in% c("+", "*", ":", if(name != "sel") "|")) stop("DHARMa: a formula ", name, " must contain exactly one variable or expression, e.g. ~x, ~log(x) or ~I(a + b).",
      if(name == "group") " To group by combinations of several variables, use e.g. ~interaction(a, b)." else " To plot residuals against several predictors (~a + b) or within groups (~x | g), use plotResiduals().", call. = FALSE)
    advice = paste0(" Please provide ", name, " as a vector in the order of the residuals", if(inherits(original$fittedModel, "mmrm")) " (as in model.frame() of the model)." else ", e.g. data$x instead of ~x.")
    if(is.null(original$fittedModel)) stop("DHARMa: a formula ", name, " needs the fitted model, which objects created with createDHARMa() do not contain.", advice, call. = FALSE) # #612
    data = tryCatch(getModelData(original$fittedModel, all.vars(expr)), error = function(e) stop("DHARMa: unable to get the data used to fit the model (", conditionMessage(e), ").", advice, call. = FALSE))
    env = environment(predictor)
    predictor = tryCatch(eval(expr, data, env), error = function(e) stop("DHARMa: unable to evaluate the formula predictor (", conditionMessage(e), ").", advice, call. = FALSE))
    # #358: mmrm sorts the rows, so vectors that are not in the data of the model cannot be matched
    if(inherits(original$fittedModel, "mmrm") && any(rapply(mget(setdiff(all.vars(expr), names(data)), envir = env, ifnotfound = list(NULL), inherits = TRUE), length) >= original$nObs)) stop("DHARMa: ", name, " given as formula contains variables that are not in the data of the model. mmrm sorts the rows, so they cannot be matched. Add them to the data of the model.", advice, call. = FALSE)
    if(!inherits(original$fittedModel, c("brmsfit", "inla")) && is.null(getCall(original$fittedModel)$data) && NROW(predictor) > original$nObs) stop("DHARMa: the model has no stored data, so ", name, " given as formula is taken from the environment of the formula, and rows removed in the fit (e.g. because of NAs) cannot be dropped. Fit the model with the data argument, or provide ", name, " as a vector without these rows.", call. = FALSE)
    # matrix-valued terms: one column (e.g. scale(x)) as vector, several columns (e.g. poly(x, 2)) as the untransformed variable
    if(is.matrix(predictor)) predictor = if(ncol(predictor) == 1) as.vector(predictor) else eval(as.name(all.vars(expr)[1]), data, env)
    # fixes #640 (formula results of the wrong length gave NA predictors after grouping)
    # other values, e.g. 0/1 or a factor, would be used as row indices
    if(name == "sel" && !is.logical(predictor)) stop("DHARMa: the formula sel returned ", class(predictor)[1], " values. A formula for sel must return TRUE or FALSE for each observation, e.g. ~x > 0.", call. = FALSE)
    if(NROW(predictor) != original$nObs) stop("DHARMa: the formula ", name, " returned ", NROW(predictor), " values, but the model has ", original$nObs, " observations.",
      if(name == "sel") " A formula for sel must return TRUE or FALSE for each observation, e.g. ~x > 0." else " Objects in the formula that are not in the data of the model must have one value per observation.", call. = FALSE)
  }

  # fixes #359 (aggregate predictors of grouped residuals)
  nRes = length(simulationOutput$scaledResiduals)
  if(is.character(predictor) && length(predictor) == 1 && nRes > 1) stop("DHARMa: ", name, " given as a character string (e.g. \"x\") is not supported. Use a formula (e.g. ~x) or a vector (e.g. data$x).", call. = FALSE) # #612
  # vectors with one value per row of the data used to fit the model: only the rows of the fit, as for formulas
  if(!isFormula && !is.null(original$fittedModel) && !length(predictor) %in% c(nRes, original$nObs)){
    data = tryCatch(getModelData(original$fittedModel, allRows = TRUE), error = function(e) NULL)
    if(!is.null(data) && nrow(data) == length(predictor)){
      frame = getModelFrame(original$fittedModel)
      rows = match(rownames(frame), rownames(data))
      # not if the data were sorted after the fit (the order of the vector is unknown), also if only the rows with NAs moved
      removed = attr(frame, "na.action")
      allRows = rows
      if(!is.null(names(removed))){
        allRows = integer(length(rows) + length(removed))
        allRows[removed] = match(names(removed), rownames(data))
        allRows[-removed] = rows
      }
      # rows with NA in subset are called "NA", "NA.1", ... in the model frame; their order, as that of rows removed by subset, cannot be checked
      noMatch = setdiff(names(removed), rownames(data))
      if(!anyNA(rows) && all(grepl("^NA(\\.[0-9]+)?$", noMatch)) && !is.unsorted(allRows, na.rm = TRUE)){
        message("DHARMa: ", name, " has one value per row of the data; the rows not used in the fit (", length(predictor) - length(rows), " of ", length(predictor), ") are omitted.")
        predictor = predictor[rows]
      }
    }
  }
  # vectors with one value per grouped residual are kept (getPredictor() is also applied to its own output, e.g. in testQuantiles)
  if(!is.null(simulationOutput$original) && (isFormula || (length(predictor) == original$nObs && length(predictor) != nRes))){
    group = factor(simulationOutput$group)[simulationOutput$sel]
    predictor = predictor[simulationOutput$sel][!is.na(group)] # observations without group are dropped, as in recalculateResiduals
    group = droplevels(group[!is.na(group)])
    first = match(levels(group), group) # groups in the order of aggregate() in recalculateResiduals
    if(!identical(unname(predictor), unname(predictor[first][as.integer(group)]))) {
      if(!is.numeric(predictor)) stop("DHARMa: the predictor is not constant within the groups of recalculateResiduals(). Please provide one value per group, in the order of the grouped residuals.")
      message("DHARMa: the predictor is not constant within the groups of recalculateResiduals() and was averaged per group.")
      predictor = as.vector(tapply(predictor, group, mean))
    } else predictor = predictor[first]
  }

  if(length(predictor) != nRes) stop("DHARMa: residuals and ", name, " do not have the same length. The issue is possibly that you have NAs in your ", name, " that were removed during the model fit. Remove the NA values from your ", name, ", or use formula syntax (e.g. ~x) to handle NAs automatically. After recalculateResiduals(), vectors need one value per observation or per group (in the order of simulationOutput$groupLevels).")
  return(predictor)
}

# rows and columns of a distance matrix that belong to the residuals, see getPredictor()
getPredictorMatrix <- function(simulationOutput, x, name){
  if(length(dim(x)) != 2 || nrow(x) != ncol(x)) stop("DHARMa: ", name, " must be a square matrix.")
  i = tryCatch(getPredictor(simulationOutput, factor(seq_len(nrow(x))), name),
               error = function(e) stop("DHARMa: ", name, " needs one row and column per residual (for grouped residuals: per group) or per row of the data.", call. = FALSE))
  i = as.integer(as.character(i))
  x[i, i, drop = FALSE]
}

# fixes #88: with na.action = na.exclude, fitted values, residuals and simulations are padded with NA to the rows of the data.
# Marking the removed rows as "omit" gives the same model fitted with na.omit; the fit itself is identical.
unpadModel <- function(fittedModel){
  unpad = function(x){
    if(inherits(attr(x, "na.action"), "exclude")) class(attr(x, "na.action")) = "omit"
    x
  }
  if(isS4(fittedModel)){
    if(!is.null(attr(fittedModel, "frame"))) fittedModel@frame = unpad(fittedModel@frame)
  } else if(is.list(fittedModel)) {
    if(inherits(fittedModel[["na.action"]], "exclude")) class(fittedModel[["na.action"]]) = "omit"
    for(i in c("model", "frame")) if(is.data.frame(fittedModel[[i]])) fittedModel[[i]] = unpad(fittedModel[[i]])
  }
  fittedModel
}

# model frame of a fitted model; phyloglm has none: response and columns of the design matrix, with the terms of the formula
getModelFrame <- function(fittedModel){
  if(inherits(fittedModel, "inla")) return(getData(fittedModel)[getInlaInfo(fittedModel)$rows, , drop = FALSE]) # #341 (no model.frame() for INLA)
  if(!inherits(fittedModel, "phyloglm")) return(model.frame(fittedModel))
  X = fittedModel$X[, colnames(fittedModel$X) != "(Intercept)", drop = FALSE]
  X = setNames(data.frame(fittedModel$y, X, row.names = rownames(X), check.names = FALSE), c(deparse(formula(fittedModel)[[2]]), colnames(X)))
  structure(X, terms = terms(formula(fittedModel), data = X)) # data: expands '.' in the formula
}

#' Get the data used in the model fit, in the order of the residuals
#'
#' Takes the model frame if `vars` are given and all of them are in the model frame. Otherwise, takes the copy of the data stored in the model (e.g. glm, GLMMadaptive, spaMM, brms) if it contains all variables in `vars`, or else the data from the environment ([getData]), and checks them against the model frame. For models fitted without data, the model frame is used. With `allRows = TRUE` (for refits), all rows of the data are returned in their original order, or NULL for models fitted without data.
#'
#' @param fittedModel a fitted model
#' @param vars the names of the variables needed.
#' @param allRows if TRUE, also the rows not used in the fit.
#' @keywords internal
getModelData <- function(fittedModel, vars = NULL, allRows = FALSE){
  mf = getModelFrame(fittedModel)
  rows = rownames(mf)
  # fixes #625 (data of the fit first, data from the environment second)
  if(length(vars) && all(vars %in% names(mf))) return(mf)
  data = if(!isS4(fittedModel) && is.data.frame(fittedModel$data) && all(vars %in% names(fittedModel$data))) fittedModel$data
  else tryCatch(getData(fittedModel), error = function(e) if(!inherits(fittedModel, c("brmsfit", "inla")) && is.null(getCall(fittedModel)$data)) NULL else stop(e)) # the call of inla fits is a character vector
  if(is.null(data)) return(if(!allRows) mf) # fixes #622 (models without data: other variables are taken from the environment of the formula)
  data = as.data.frame(data)
  checkRefitData(fittedModel, data, rows, mf)
  if(allRows) data else data[rows, , drop = FALSE]
}


#' Stop for binomial models with a cbind() response and prior weights
#'
#' For these models, observed and simulated responses would be on different scales (#568).
#'
#' @param fittedModel a fitted model
#' @keywords internal
checkBinomialMatrixWeights <- function(fittedModel){
  if(isBinomialFamily(fittedModel) && is.matrix(model.frame(fittedModel)[[1]]) && hasWeights(fittedModel)){
    stop("DHARMa: binomial models with a cbind(successes, failures) response and additional prior weights are not supported, because observed and simulated responses would be on different scales. Use a proportion response with the number of trials as weights, or a cbind() response without weights.")
  }
}


#' Stop for observations with 0 trials or prior weight 0
#'
#' These observations contain no information, and their residuals would be random (#325). nobs() of glm and gam does not count them; other model classes keep them, except for spaMM, which removes rows with 0 trials. In these other classes, prior weights of 0 are only detected in binomial lme4, glmmTMB and spaMM models.
#'
#' @param fittedModel a fitted model
#' @keywords internal
checkZeroTrials <- function(fittedModel){
  trials = if(inherits(fittedModel, "brmsfit")) brms::standata(fittedModel)$trials else getTrials(fittedModel)
  if(nobs(fittedModel) < length(getObservedResponse(fittedModel)) || 0 %in% trials) stop("DHARMa: observations with prior weight 0 (in binomial models: 0 trials) are not supported, because they contain no information about the model. Please remove them from your data and refit your model. If your data contain no such observations, please file an issue under https://github.com/florianhartig/DHARMa/issues")
}


#' Check if a model has (problematic) prior weights
#'
#' For n/k models, weights can either represent the number of trials or actual prior weights on the likelihood. This function distinguishes the two cases and returns TRUE if the model has prior weights that are not the number of trials. Weights that are all 1 are not prior weights.
#'
#' @param fittedModel a fitted model
#' @keywords internal
hasWeights <- function(fittedModel){

  modelFrame = model.frame(fittedModel)

  if(!("(weights)" %in% colnames(modelFrame))) return(FALSE)

  w = modelFrame[["(weights)"]]

  if(isBinomialFamily(fittedModel)){
    response = modelFrame[[1]]

    # if response is factor instead of 0/1
    if(is.factor(response)) response = as.numeric(response) - 1

    # if response is a 2-column matrix (cbind-syntax), weights other than 1 are prior weights
    if(is.matrix(response) && ncol(response) == 2) return(any(w != 1))

    # non-integer weights cannot be numbers of trials
    if(any(w %% 1 != 0)) return(TRUE)

    # 0/1 response with weights != 1: ambiguous, likely prior weights
    if(all(response %in% c(0, 1)) && any(w != 1)) return(TRUE)

    # otherwise, weights most likely represent the trials
    return(FALSE)
  }

  # for all other families, weights other than 1 are prior weights (gamm4 passes weights of 1)
  return(any(w != 1))
}

# texts of test results in plots: significant (with statistic above / below its expectation, if direction matters), not significant
testTexts = list(
  uniformity = c("Distribution problem", "No distribution problem"),
  dispersion = c("Overdispersion", "Underdispersion", "No dispersion problem"),
  outliers = c("Too many outliers", "Too few outliers", "No outlier problem"),
  zeroInflation = c("More zeros than expected", "Fewer zeros than expected", "No zero-inflation problem"),
  generic = c("Observed larger than simulated", "Observed smaller than simulated", "No deviation from simulations"),
  autocorrelation = c("Positive autocorrelation", "Negative autocorrelation", "No autocorrelation problem"),
  categorical = c("Distribution problem in at least one group", "No within-group distribution problem"),
  levene = c("Unequal variances between groups", "No variance problem"),
  quantiles = c("Quantile deviations", "No quantile problem"))

# interpretation and colour of a test result in all plots, one threshold p < 0.05 (#650)
interpretTest = function(p, texts, above = TRUE){
  significant = isTRUE(p < 0.05)
  list(text = if(is.na(p)) "Test not available" else texts[if(!significant) length(texts) else if(isTRUE(above) || length(texts) == 2) 1 else 2],
       col = if(significant) .Options$DHARMaSignalColor else "black")
}

# whether an outlier test found more outliers than expected (binomial: null.value, bootstrap: centre of the 95% bootstrap interval)
moreOutliers = function(test) isTRUE(test$estimate > if(is.null(test$null.value)) mean(test$conf.int) else test$null.value)

# fixes #660 (traditional residuals are exactly 0 or 1 under H0); not called for refit = TRUE, which uses "traditional" internally (#272)
traditionalMessage = function(method){
  if(identical(method, "traditional")) message("DHARMa: method = \"traditional\" is no longer recommended for refit = FALSE, because observations below or above all simulations get residuals of exactly 0 or 1, so the residuals are not uniform under H0. The default method = \"PIT\" gives exactly uniform residuals. See ?getQuantile.")
}
