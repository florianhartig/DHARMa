

#' @export
#' @references vignette("DHARMa", package="DHARMa")
#' @details
#' To get started with the package, look at the vignette and start with [simulateResiduals].
#'
#' An overview of the tests is in [testResiduals]; the supported model classes are listed in [simulateResiduals].
#' @section Funding: Development and maintenance of the DHARMa package has been supported by the **Deutsche Forschungsgemeinschaft (DFG)**, project number \href{https://gepris.dfg.de/project/528747641}{528747641} (2024-now).
#' @example inst/examples/dharma-package.R
"_PACKAGE"



#' Print simulated residuals
#'
#' @param x an object with simulated residuals created by [simulateResiduals].
#' @param ... optional arguments for compatibility with the generic function, no function implemented.
#' @return x, invisibly; called for printing a short summary of the residuals.
#' @seealso [simulateResiduals], [residuals.DHARMa]
#' @export
print.DHARMa <- function(x, ...){
  cat(paste("Object of Class DHARMa with simulated residuals based on", x$nSim, "simulations with refit =", x$refit , ". See ?DHARMa::simulateResiduals for help."), "\n", "\n")
  if (length(x$scaledResiduals) < 20) cat("Scaled residual values:", x$scaledResiduals, "\n")
  else {
    cat("Scaled residual values:", x$scaledResiduals[1:20], "...\n")
  }
  invisible(x)
}

#' Return residuals of a DHARMa simulation
#'
#' @param object an object with simulated residuals created by [simulateResiduals].
#' @param quantileFunction optional - a quantile function to transform the uniform 0/1 scaling of DHARMa to another distribution.
#' @param outlierValues if a quantile function with infinite support (such as qnorm) is used, residuals that are 0/1 (only possible for method = "traditional" or refit = TRUE, see [getQuantile]) are mapped to -Inf / Inf. outlierValues allows to convert -Inf / Inf values to an optional min / max value.
#' @param ... optional arguments for compatibility with the generic function, no function implemented.
#' @details The function accesses the element $scaledResiduals of a DHARMa object, and optionally transforms the standard DHARMa quantile residuals (which have a uniform distribution) to another distribution.
#'
#' @note Some papers on simulated quantile residuals transform the residuals (which are natively uniform) back to a normal distribution. I presume this is because of the larger familiarity of most users with normal residuals. Personally, I never considered this desirable, for the reasons explained in https://github.com/florianhartig/DHARMa/issues/39, but with this function, I wanted to give users the option to plot normal residuals if they so wish.
#'
#' @return a numeric vector with the scaled residuals (one per observation, or per group after [recalculateResiduals]), transformed with quantileFunction if provided.
#' @seealso [simulateResiduals], [getQuantile]
#' @export
#' @example inst/examples/simulateResidualsHelp.R
#'
residuals.DHARMa <- function(object, quantileFunction = NULL, outlierValues = NULL, ...){

  if(is.null(quantileFunction)){
    return(object$scaledResiduals)
  } else {
    res = quantileFunction(object$scaledResiduals)
    if(!is.null(outlierValues)){
      res = ifelse(res == -Inf, outlierValues[1], res)
      res = ifelse(res == Inf, outlierValues[2], res)
    }
    return(res)
  }
}



#' Return outliers
#'
#' Returns the outliers of a DHARMa object.
#'
#' @param object an object with simulated residuals created by [simulateResiduals].
#' @param lowerQuantile lower threshold for outliers (residuals <= lowerQuantile). Default NULL = residuals < 1/(nSim + 1), as in [testOutliers]. Note that PIT residuals are never exactly 0 or 1, so lowerQuantile = 0 (the default before DHARMa 0.6.0) returns no outliers.
#' @param upperQuantile upper threshold for outliers (residuals >= upperQuantile). Default NULL = residuals > nSim/(nSim + 1), as in [testOutliers].
#' @param return whether to return indices of outliers or a logical vector.
#' @param strict if TRUE, only observations strictly below or above all simulations are returned (for refit = TRUE: residuals of the fitted model strictly below or above those of all refitted models; rotation is not taken into account). Unlike the default, this set does not depend on the randomization of ties, but for discrete responses it contains fewer observations than expected under H0 (for refit = TRUE, it can also differ from the default set); use it to identify observations, not for testing (see [testOutliers]). Cannot be combined with lowerQuantile or upperQuantile.
#'
#' @details The figure in [getQuantile] shows the outer cells in which outliers fall. First of all, note that the standard definition of outlier in the DHARMa plots and outlier tests is an observation that is outside the simulation envelope (for discrete responses, also a randomly chosen share of the observations tied with the most extreme simulations, so the returned set depends on the seed; to identify individual observations, use strict = TRUE, see [testOutliers]). How far outside that is depends a lot on how many simulations you do. If you have 100 data points and do 100 simulations, you would expect to have about two "outliers" on average (one at each margin), even with a perfectly fitting model. This is in fact what the outlier test tests.
#'
#' Thus, keep in mind that for a small number of simulations, outliers are mostly a technical term: these are points that are outside our simulations, but we don't know how far away they are.
#'
#' If you are seriously interested in HOW FAR outside the expected distribution a data point is, you should increase the number of simulations in [simulateResiduals] to be sure to get the tail of the data distribution correctly. In this case, it may make sense to adjust lowerQuantile and upperQuantile, e.g. to 0.025, 0.975, which would define outliers as values outside the central 95% of the distribution.
#'
#' Also, note that outliers are particularly concerning if they have a strong influence on the model fit. One could test the influence, for example, by removing them from the data, or by some measures of leverage, e.g. generalizations for Cook's distance as in Pinho, L. G. B., Nobre, J. S., & Singer, J. M. (2015). Cook’s distance for generalized linear mixed models. Computational Statistics & Data Analysis, 82, 126–136. doi:10.1016/j.csda.2014.08.008. At the moment, however, no such function is provided in DHARMa.
#'
#' @return the indices of the outliers (return = "index"), or a logical vector with one value per residual (return = "logical"), which is NA for missing residuals.
#' @seealso [testOutliers], [plotResiduals]
#' @example inst/examples/outliersHelp.R
#' @export
#'
outliers <- function(object, lowerQuantile = NULL, upperQuantile = NULL, return = c("index", "logical"), strict = FALSE){

  return = match.arg(return)

  if(strict){
    if(!is.null(lowerQuantile) || !is.null(upperQuantile)) stop("DHARMa::outliers: strict = TRUE cannot be combined with lowerQuantile or upperQuantile.")
    if(is.null(object$simulatedResponse)) stop("DHARMa::outliers: strict = TRUE requires a DHARMa object with simulations.")
    obs = if(isTRUE(object$refit)) object$fittedResiduals else object$observedResponse
    sim = if(isTRUE(object$refit)) object$refittedResiduals else object$simulatedResponse
    out = unname(rowSums(sim <= obs, na.rm = TRUE) == 0 | rowSums(sim >= obs, na.rm = TRUE) == 0)
    out[is.na(obs) | rowSums(!is.na(sim)) == 0] = NA
  } else {
    res = residuals(object)
    out = (if(is.null(lowerQuantile)) isOutlier(res, object$nSim, "lower") else res <= lowerQuantile) |
      (if(is.null(upperQuantile)) isOutlier(res, object$nSim, "upper") else res >= upperQuantile)
  }

  if(return == "logical") return(out)
  else(return(which(out)))
}



#' Create a DHARMa object from hand-coded simulations or Bayesian posterior predictive simulations
#'
#' @param simulatedResponse matrix of observations simulated from the fitted model - row index for observations and column index for simulations.
#' @param observedResponse true observations. NA observations get NA residuals, which tests and plots omit, with a message.
#' @param fittedPredictedResponse optional fitted predicted response, on the scale of the observed response (e.g. predict(..., type = "response"); for binomial models with more than one trial, the expected number of successes). This is used e.g. by [testDispersion], which compares the scatter of observed and simulated data around these values. Do not combine predictions without random effects with simulations conditional on estimated random effects (e.g. from a maximum likelihood fit): [testDispersion] then flags correct models as overdispersed. Simulate new random effects instead. For Bayesian posterior predictive simulations, the median posterior prediction is recommended. If they are conditional on the posterior draws of the random effects of a hierarchical model, use the population-level prediction instead (without random effects, e.g. the median of brms::posterior_epred(re_formula = NA)), as [simulateResiduals] does; in simulations of random-intercept Poisson models, the median including random effects, or omitting this argument, gave spurious underdispersion in [testDispersion] (#341). If not provided, the mean simulatedResponse will be used; for many observations and few simulations (e.g. 5000 and 100), [testDispersion] then finds overdispersion too often, so provide it or use more simulations.
#' @param integerResponse only used for method = "traditional" (see [getQuantile]): if TRUE, uniform noise is added to the observed and simulated values before the residuals are calculated, to obtain uniform residuals for integer responses (such as Poisson or binomial). Unlike in [simulateResiduals], it is not detected automatically. Not needed for the default PIT residuals, also not with `rotation`.
#' @param seed the random seed to be used within DHARMa. The default setting, recommended for most users, is to keep the random seed on a fixed value 123. This means that you will always get the same randomization and thus the same result when running the same code. NULL = no new seed is set, but previous random state will be restored after simulation. FALSE = no seed is set, and random state will not be restored. The latter two options are only recommended for simulation experiments. See vignette for details.
#' @param method the quantile randomization method used. The two options implemented at the moment are probability integral transform (PIT-) residuals (current default), and the "traditional" randomization procedure, that was used in DHARMa until version 0.3.0 and is no longer recommended (it gives a message). For details, see [getQuantile].
#' @param rotation optional rotation of the residual space to remove residual autocorrelation: a covariance matrix of the response (rows and columns in the order of the observations, e.g. from [getResponseCovariance]), or "estimated" (covariance estimated from the observed and simulated data). See details in [simulateResiduals], section *Residual autocorrelation* for an extended explanation, and [getQuantile] for details.
#' @details The use of this function is to convert simulations from a fitted model (e.g. from a point estimate, or posterior predictive simulations of a Bayesian model) to a DHARMa object, to make use of the plotting / test functions in DHARMa.
#' @return an object of class DHARMa (see [simulateResiduals]), without a fitted model, which can be used with most plot and test functions of DHARMa (not with those that need the fitted model, e.g. testDispersion(type = "partialRefit")).
#' @seealso [simulateResiduals], [getQuantile]
#' @example inst/examples/createDharmaHelp.R
#' @export
createDHARMa <- function(simulatedResponse , observedResponse , fittedPredictedResponse = NULL, integerResponse = FALSE, seed = 123,  method = c("PIT", "traditional"), rotation = NULL){

  force(simulatedResponse); force(observedResponse); force(fittedPredictedResponse) # fixes #661 (evaluate data arguments before the seed is set)
  randomState <-getRandomState(seed)
  on.exit({randomState$restoreCurrent()})
  method = match.arg(method)
  traditionalMessage(method)

  if(is.data.frame(simulatedResponse)) simulatedResponse = as.matrix(simulatedResponse) # #612
  out = list()
  out$simulatedResponse = simulatedResponse
  out$refit = FALSE
  out$method = method
  out$integerResponse = integerResponse
  out$observedResponse = observedResponse

  if(!is.matrix(simulatedResponse) & !is.null(observedResponse)) stop("DHARMa::createDHARMa: simulatedResponse must be a matrix with one row per observation and one column per simulation.")
  if(ncol(simulatedResponse) < 2) stop("simulatedResponse with less than 2 simulations provided - cannot calculate residuals on that.")

  if(ncol(simulatedResponse) < 10) warning("simulatedResponse with less than 10 simulations provided. This rarely makes sense.")

  out$nObs = length(observedResponse)

  if (out$nObs < 3) stop("DHARMa::createDHARMa: residuals need at least 3 observations.")

  if(! (out$nObs == nrow(simulatedResponse))) stop("dimensions of observedResponse and simulatedResponse do not match.")

  out$nSim = ncol(simulatedResponse)

  # own seed for the randomization, as in simulateResiduals(): data simulated by the user with the same seed would otherwise use the same random numbers
  quantileState = getRandomState(sample.int(.Machine$integer.max, 1))
  on.exit(quantileState$restoreCurrent(), add = TRUE, after = FALSE)
  out$scaledResiduals = getQuantile(simulations = simulatedResponse , observed = observedResponse , integerResponse = integerResponse, method = method, rotation = rotation)
  out$rotated = !is.null(rotation)

  # makes sure that DHARM plots that rely on this vector won't crash
  if(is.null(fittedPredictedResponse)){
    message("No fitted predicted response provided, using the mean of the simulations")
    fittedPredictedResponse = apply(simulatedResponse, 1, mean)
  }
  if(!length(fittedPredictedResponse) %in% c(1, out$nObs)) warning("DHARMa::createDHARMa: fittedPredictedResponse should have one value per observation.")
  out$fittedPredictedResponse = fittedPredictedResponse
  out$randomState = randomState
  out$DHARMaVersion = utils::packageVersion("DHARMa") # residual definition changed in 0.6.0 (#653), see ensureDHARMa()
  class(out) = "DHARMa"
  return(out)
}


# state within a session, e.g. whether the warning for objects from DHARMa < 0.6.0 was shown
DHARMaState = new.env()

# fixes #134: DHARMa object without the observations with NA residuals (e.g. NA in the response), used by all tests and plots.
# $full is the object with all observations, from which getPredictor() takes predictors.
omitNA <- function(simulationOutput){
  isNA = is.na(simulationOutput$scaledResiduals)
  if(!any(isNA) || all(isNA)) return(simulationOutput)
  omitNAMessage(isNA)
  out = simulationOutput
  for(i in c("scaledResiduals", "observedResponse", "fittedPredictedResponse", "fittedResiduals")) if(!is.null(out[[i]])) out[[i]] = out[[i]][!isNA]
  for(i in c("simulatedResponse", "refittedPredictedResponse", "refittedResiduals", "refittedPearsonResiduals")) if(!is.null(out[[i]])) out[[i]] = out[[i]][!isNA, , drop = FALSE]
  out$nObs = sum(!isNA)
  out$full = simulationOutput
  out
}

omitNAMessage <- function(isNA) message("DHARMa: ", sum(isNA), " of ", length(isNA), " observations have no residual (e.g. because of missing values in the response) and are omitted.")

#' Ensures that an object is of class DHARMa
#'
#' @param simulationOutput a DHARMa simulation output or an object that can be converted into a DHARMa simulation output.
#' @param convert if TRUE, attempts to convert model + numeric to DHARMa, if "Model", converts only supported models to DHARMa.
#' @return an object of class DHARMa.
#' @keywords internal
ensureDHARMa <- function(simulationOutput,
                         convert = FALSE){

  if(inherits(simulationOutput, "DHARMa")){
    # PIT residuals of objects from DHARMa < 0.6.0 lie on a grid and do not fit the current outlier definition (#653)
    if(!is.null(simulationOutput$simulatedResponse) && !isTRUE(simulationOutput$refit) && !identical(simulationOutput$method, "traditional") &&
       (is.null(simulationOutput$DHARMaVersion) || simulationOutput$DHARMaVersion < "0.6.0") && !isTRUE(DHARMaState$oldObjectWarned)){
      DHARMaState$oldObjectWarned = TRUE
      warning("DHARMa: the residuals of this object were calculated with DHARMa < 0.6.0. Since 0.6.0, PIT residuals (the default) are calculated differently, and tests and plots assume the new definition. Please recalculate the residuals with simulateResiduals() or createDHARMa(), see news(package = 'DHARMa'). This warning is shown once per session.")
    }
    return(if(isFALSE(convert)) simulationOutput else omitNA(simulationOutput))
  } else {

    if(convert == FALSE) stop("wrong argument to function, simulationOutput must be a DHARMa object!")
    else {

      if (class(simulationOutput)[1] %in% getPossibleModels()){
        if (convert == "Model" | convert == TRUE) return(omitNA(simulateResiduals(simulationOutput)))
      } else if(is.vector(simulationOutput, mode = "numeric") & convert == TRUE) {
        out = list()
        out$scaledResiduals = simulationOutput
        out$nObs = length(out$scaledResiduals)
        class(out) = "DHARMa"
        return(omitNA(out))
      }
    }
  }
  stop("wrong argument to function, simulationOutput must be a DHARMa object (some functions also accept a numeric vector of quantile residuals)")
}


