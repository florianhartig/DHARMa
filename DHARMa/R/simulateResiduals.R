#' Create simulated residuals
#'
#' The function creates scaled residuals by simulating from the fitted model. Residuals can be extracted with [residuals.DHARMa]. See [testResiduals] for an overview of residual tests, [plot.DHARMa] for an overview of available plots.
#'
#' @param fittedModel a fitted model of a class supported by DHARMa.
#' @param n number of simulations. The smaller the number, the higher the stochastic error on the residuals. Also, for very small n, discretization artifacts can influence the tests (for method = "traditional" or refit = TRUE, see [getQuantile]). Default is 250, which is a relatively safe value. You can consider increasing to 1000 to stabilize the simulated values.
#' @param simulateREs decides which REs / hierarchical levels should be re-simulated. If \code{conditional}, simulations are done conditional on all fitted random effects (default). If \code{unconditional}, all REs or hierarchical levels are re-simulated. Setting \code{user-specified} allows supplying package-specific arguments to decide which REs are to be re-simulated. If none are supplied, the defaults of the respective fitted model object are used. See details and further comments in [getSimulations].
#' @param refit if FALSE, new data will be simulated and scaled residuals will be created by comparing observed data with new data. If TRUE, the model will be refitted on the simulated data (parametric bootstrap), and scaled residuals will be created by comparing observed with refitted residuals.
#' @param integerResponse if TRUE, uniform noise is added to the observed and simulated values (with refit = TRUE, to the observed and refitted residuals) before the scaled residuals are calculated, to obtain uniform residuals for integer responses (such as Poisson or binomial). If NULL (default), it is TRUE if all simulated values are whole numbers. Only used for method = "traditional" or refit = TRUE (see [getQuantile]); the default PIT residuals do not need it, also not with `rotation`, which detects integer values itself.
#' @param plot if TRUE, [plot.DHARMa] will be directly run after the residuals have been calculated.
#' @param ... further parameters to pass on to the simulate and update function of the model object (via DHARMa::getSimulations and DHARMa::getRefit). If simulateREs = "user-specified", an important use of this is to specify whether simulations should be conditional on all, some or none of the current random effect estimates, e.g. via re.form. Note that not all models support syntax to specify conditional or unconditional simulations. See details and [getSimulations].
#' @param seed the random seed to be used within DHARMa. The default setting, recommended for most users, is to keep the random seed on a fixed value of 123. This means that you will always get the same randomization and thus the same result when running the same code. If NULL, no new seed is set, but previous random state will be restored after simulation. If FALSE, no seed is set, and random state will not be restored. The latter two options are only recommended for simulation experiments. See vignette for details.
#' @param method the quantile randomization method used for refit = FALSE. The two options implemented at the moment are probability integral transform (PIT-) residuals (current default), and the "traditional" randomization procedure, that was used in DHARMa until version 0.3.0, which is no longer recommended for refit = FALSE (it gives a message, see details). refit = TRUE will always use "traditional", regardless of the value of method, and rotation is then not available. For details, see [getQuantile].
#' @param rotation optional rotation of the residual space prior to calculating the quantile residuals. The main purpose of this is to account for residual covariance as created by temporal, spatial or phylogenetic autocorrelation. Options are "fitted" (covariance of the response implied by the fitted model, see [getResponseCovariance]; for glmmTMB models, use with `simulateREs = "unconditional"`), "estimated" (covariance estimated from observed and simulated data), or a covariance matrix. For Gaussian models, tests on rotated residuals are typically strongly conservative, because the covariance was estimated from the same data (see [getQuantile]). See details below, section *Residual autocorrelation* as well as the help of [getQuantile] and, for a practical example, [testTemporalAutocorrelation].
#'
#' @details There are a number of important considerations when simulating from a more complex (hierarchical) model:
#'
#' \strong{Re-simulating random effects / hierarchical structure}: in a hierarchical or RE model, we have several stochastic processes on top of each other. For example, in a typical Poisson GLMM, we have a lower level normal distribution (random effect), whose result enters at the next hierarchical level into a Poisson distribution. For other hierarchical models such as state-space models, similar considerations apply. When simulating new data in such a situation, we have to decide if we want to re-simulate all stochastic levels (unconditional), only the top level conditional on all other levels (conditional), or if we want to re-simulate a specific subset of REs while conditioning on the others. As of DHARMa 0.5.0, the default was changed to simulating conditionally on all fitted REs. If this is not what you want, you can switch simulateREs to either "unconditional", or "user-specified", which allows to condition on a user-specified set of REs. With "user-specified", if no additional arguments are set, this results in the package behavior previous to version 0.5.0. Note that the syntax to change the behavior is different for each package. Also, specific packages may lack certain functionalities. For further details, please see vignette("DHARMaSupportedPackages", package = "DHARMa"), [getSimulations] and refer to the help of the different simulate functions (e.g. ?simulate.merMod).
#' 
#' **When to use conditional and unconditional simulations**: in principle, the residuals of a correctly specified model are flat regardless of which hierarchical levels are re-simulated (for an exception, see *Residual autocorrelation* below). The options differ in what they test:
#'
#' | simulateREs | Re-simulated | Advantage | Drawback |
#' |:------------|:-------------|:----------|:---------|
#' | "conditional" (default) | observation level only | often more power, e.g. for dispersion | RE distribution not tested |
#' | "unconditional" | all levels, incl. REs | tests the whole model structure | less power for upper levels |
#' | "user-specified" | set by package arguments | condition on some REs | syntax differs by package |
#'
#' Unconditional simulations test, e.g., whether REs are correlated with a predictor, but re-simulating the lower-level REs creates more variability and correlation in the residuals, which can reduce power and in some cases inflate type I error rates. In particular, dispersion tests can give different results for conditional and unconditional simulations. With conditional simulations and few observations per RE level, residuals of correct models concentrate around 0.5; [testUniformity] and [testQuantiles] can then be significant, see section "Mixed models" in [testQuantiles]. The default was switched to conditional in DHARMa 0.5.0, which we consider safer, but it can make sense to overrule it for specific tests.
#'
#' \strong{Refitting or not}: a third issue is how residuals are calculated. simulateResiduals has two options that are controlled by the refit parameter:
#'
#' 1. if refit = FALSE (default), new data is simulated from the fitted model, and residuals are calculated by comparing the observed data to the new data.
#'
#' 2. if refit = TRUE, a parametric bootstrap is performed, meaning that the model is refit on the new data, and residuals are created by comparing observed residuals against refitted residuals. As for refit = FALSE, the simulated responses are stored on the scale of the observed response; the simulations in the format used for the refits are returned by [getSimulations] (type = "refit"). I advise against using this method by default (see more comments in the vignette), unless you are really sure that you need it.
#'
#' \strong{Residuals per group}: In many situations, it can be useful to look at residuals per group, e.g. to see how much the model over / underpredicts per plot, year or subject. To do this, use [recalculateResiduals], together with a grouping variable (see also help). If the groups are a random effect of the model, use `simulateREs = "unconditional"`, see [recalculateResiduals].
#'
#' \strong{Transformation to other distributions}: DHARMa calculates residuals for which the theoretical expectation (assuming a correctly specified model) is uniform. To transform these residuals to another distribution (e.g. so that a correctly specified model will have normal residuals) see [residuals.DHARMa].
#'
#' \strong{Method "traditional"}: method = "traditional" remains available, e.g. to reproduce results of DHARMa <= 0.3.0, but is no longer recommended for refit = FALSE, and a message is shown when it is chosen: residuals of observations below or above all simulations are exactly 0 or 1, so they are not uniform under H0 (see [getQuantile]). The default method = "PIT" gives exactly uniform residuals.
#'
#' \strong{Integer responses}: this is only relevant if method = "traditional", in which case it activates the randomization of the residuals. Usually, this does not need to be changed, as DHARMa sets integerResponse = TRUE if all simulated values are whole numbers. In addition, if integerResponse = FALSE but the simulations contain duplicated whole numbers, DHARMa switches to integer randomization (with a message); duplicated non-integer values only give a message (see [testOutliers] for their effect).
#'
#' \strong{Residual autocorrelation}: spatial, temporal and phylogenetic autocorrelation can be tested with [testSpatialAutocorrelation], [testTemporalAutocorrelation] and [testPhylogeneticAutocorrelation]. For models with a covariance structure that accounts for such autocorrelation (e.g. an AR1, spatial or phylogenetic random effect), neither conditional nor unconditional residuals are suitable as they are: unconditional residuals keep the autocorrelation described by the model, and conditional residuals are too narrow and negatively autocorrelated, because the fitted random effects absorb part of the observation noise. Both types can make a correct model look misspecified, in the autocorrelation tests and in other tests such as [testUniformity]. The default residuals of models with correlated errors (Gaussian `mgcv::bam(rho = )` models, `mmrm`) behave like unconditional residuals. To check any of these models, rotate the residuals with the covariance of the response implied by the fitted model (rotation = "fitted", see [getResponseCovariance]), with a covariance matrix, or with an estimated covariance (rotation = "estimated"), and simulate unconditionally, except for models with correlated errors, where this is not needed. See [getQuantile] for details on the rotation and vignette("DHARMaForCovarianceStructures", package = "DHARMa") for worked examples.
#'
#' \strong{Missing values}: rows that the model removed because of missing values have no residual, also for models fitted with na.action = na.exclude, so residuals have one value per observation used in the fit. For models fitted with na.exclude, `naresid(na.action(model.frame(model)), residuals(res))` returns the residuals of a DHARMa object `res` with NA for the rows removed because of missing values (not for spaMM, GLMMadaptive, phylolm and gamm4). If observations in the DHARMa object have a missing response (e.g. in [createDHARMa]), their residual is NA; tests and plots omit them, with a message.
#'
#' \strong{Supported model classes}
#'
#' ```{r child = system.file("man/rmd/supportedModels.Rmd", package = "DHARMa")}
#' ```
#'
#' ```{r child = system.file("man/rmd/supportedModelsDetails.Rmd", package = "DHARMa")}
#' ```
#'
#' For conditioning on specific random effects with `simulateREs = "user-specified"`, and for limitations and workarounds for each package, see vignette("DHARMaSupportedPackages", package = "DHARMa").
#'
#' @return an S3 class of type "DHARMa". Among others, it contains observedResponse, simulatedResponse, fittedPredictedResponse and fittedResiduals (response residuals of the model, see [getResiduals]), and with refit = TRUE refittedResiduals, all on the scale of the observed response, i.e. for binomial models with more than one trial, the number of successes. For brms models with censored responses, observedResponse contains simulated values for the censored observations (see section *Supported model classes*), while fittedResiduals are calculated from the censoring limits. Implemented S3 functions include [plot.DHARMa], [print.DHARMa] and [residuals.DHARMa]. For other functions that can be used on a DHARMa object, see section "See Also" below.
#'
#' @seealso [testResiduals], [plotResiduals], [recalculateResiduals], [outliers]
#'
#' @example inst/examples/simulateResidualsHelp.R
#' @import stats
#' @export
simulateResiduals <- function(fittedModel, n = 250, simulateREs = c("conditional", "unconditional", "user-specified"), refit = FALSE,
                              integerResponse = NULL, plot = FALSE, seed = 123,
                              method = c("PIT", "traditional"), rotation = NULL,
                              ...){

  ######## general assertions and startup calculations ##########

  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2 || n %% 1 != 0) stop("error in DHARMa::simulateResiduals: n must be a whole number > 1 to calculate scaled residuals")
  checkModel(fittedModel)
  if(isTRUE(refit) && !missing(method) && match.arg(method) != "traditional") message("DHARMa::simulateResiduals: residuals with refit = TRUE are always calculated with method = \"traditional\".")
  if(isTRUE(refit) && !is.null(rotation)) stop("DHARMa::simulateResiduals: rotation is not available for residuals with refit = TRUE.")
  method = match.arg(method)
  if(!isTRUE(refit)) traditionalMessage(method)
  if(is.null(rotation) && hasCorrelatedErrors(fittedModel)) message("DHARMa: the residuals of models with correlated errors (mmrm, bam with rho) show the correlation that the model describes, so autocorrelation tests will reject correct models. To check whether the model accounts for the correlation in the data, use rotation = \"fitted\" with refit = FALSE (see ?getResponseCovariance).")
  randomState <- getRandomState(seed)
  on.exit({randomState$restoreCurrent()})
  # fixes #496 (own seed for the randomization, independent of the draws used by simulations and refits)
  randomizationSeed = sample.int(.Machine$integer.max, 1)
  ptm <- proc.time()

  ####### extract model info ############

  out = list()

  out$fittedModel = fittedModel = unpadModel(fittedModel) # fixes #88
  out$modelClass = class(fittedModel)[1]

  # smooth terms are random effects without "|" in their name
  if(inherits(fittedModel, "glmmTMB") && any(!grepl("|", unlist(lapply(fittedModel$obj$env$data[c("terms", "termszi", "termsdisp")], names)), fixed = TRUE)))
    warning("DHARMa: glmmTMB cannot keep smooth terms such as s(x) in simulations. They are re-simulated, so that residuals and tests usually indicate problems also for correct models. Alternatives: refit the model with mgcv::gam(), if mgcv supports it; or simulate new responses from the fitted distribution, with the means from predict(), and use createDHARMa(); or, for Gaussian models without smooth terms in dispformula, use simulateREs = \"unconditional\" and rotation = \"fitted\".")

  out$additionalParameters = list(...)

  out$nObs = nobs(fittedModel)
  out$nSim = n
  out$simulateREs = match.arg(simulateREs)
  out$refit = refit
  out$observedResponse = getObservedResponse(fittedModel)

  checkZeroTrials(fittedModel)

  out$problems = list()

  out$fittedPredictedResponse = getFittedResponse(fittedModel) # fixes #502 (k/n binomial: expected number of successes, as observedResponse)
  out$fittedFixedEffects = getFixedEffects(fittedModel)
  # brms warns for censored responses, which are imputed below (#687)
  fittedResiduals = withCallingHandlers(getResiduals(fittedModel), warning = function(w) if(grepl("not be meaningful for censored models", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning"))
  out$fittedResiduals = fittedResiduals * getTrials(fittedModel) # fixes #680 (k/n binomial: number of successes, as fittedPredictedResponse)

  ######## refit = F ##################

  if (refit == FALSE){

    out$method = method

    out$simulatedResponse <- getSimulations(fittedModel, nsim = n,
                                            simulateREs = simulateREs,
                                           type = "normal", ...)

    if(!is.null(attr(out$simulatedResponse, "simulateREs"))){ # fallback of glmmTMB models
      out$simulateREs = attr(out$simulatedResponse, "simulateREs")
      attr(out$simulatedResponse, "simulateREs") = NULL
    }

    checkSimulations(out$simulatedResponse, out$nObs, out$nSim)
    if(is.null(integerResponse)) integerResponse = isIntegerValued(out$simulatedResponse)
    if(inherits(fittedModel, "brmsfit")) out$observedResponse = imputeCensored(fittedModel, out$observedResponse) # #687

    if(is.character(rotation) && identical(rotation, "fitted")){
      rotation = getResponseCovariance(fittedModel)
      if(out$simulateREs != "unconditional" && !hasCorrelatedErrors(fittedModel)) warning("DHARMa::simulateResiduals: rotation = \"fitted\" uses the covariance of unconditional simulations, but simulateREs = \"", out$simulateREs, "\". Set simulateREs = \"unconditional\".")
    }

    quantileState = getRandomState(randomizationSeed)
    on.exit(quantileState$restoreCurrent(), add = TRUE, after = FALSE)
    out$scaledResiduals <- getQuantile(simulations = out$simulatedResponse ,
                                      observed = out$observedResponse ,
                                      integerResponse = integerResponse,
                                      method = method, rotation = rotation)

    ######## refit = T ##################
  } else {

    out$method = "traditional"

    # Adding new outputs

    out$refittedPredictedResponse <- matrix(nrow = out$nObs, ncol = n )
    out$refittedFixedEffects <- matrix(nrow = length(out$fittedFixedEffects),
                                       ncol = n )
    #out$refittedRandomEffects <- matrix(nrow = length(out$fittedRandomEffects), ncol = n )
    out$refittedResiduals <- matrix(nrow = out$nObs, ncol = n)
    out$refittedPearsonResiduals <- matrix(nrow = out$nObs, ncol = n)

    refitResponse <- getSimulations(fittedModel, nsim = n,
                                    simulateREs = simulateREs,
                                    type = "refit", ...)
    if(!is.null(attr(refitResponse, "simulateREs"))) out$simulateREs = attr(refitResponse, "simulateREs")
    out$simulatedResponse <- do.call(cbind, lapply(refitResponse, getResponseScale, object = fittedModel))

    lastError = noRefitError
    for (i in 1:n){

      simObserved <- refitResponse[[i]]

      refitTry = try({

        # for testing
        # if (i==3) stop("x")
        # Note: also set silent = T for production

        refittedModel <- unpadModel(getRefit(fittedModel, simObserved, ...))

        out$refittedPredictedResponse[,i] <- getFittedResponse(refittedModel)
        out$refittedFixedEffects[,i] <- getFixedEffects(refittedModel)
        out$refittedResiduals[,i] <- getResiduals(refittedModel)
        out$refittedPearsonResiduals[,i] <- getPearsonResiduals(refittedModel)
        #out$refittedRandomEffects[,i]  <- ranef(refittedModel)
      }, silent = TRUE)
      if(inherits(refitTry, "try-error")) lastError = attr(refitTry, "condition")$message
    }

    if(all(is.na(out$refittedResiduals))) stop("DHARMa::simulateResiduals: with refit = TRUE, all refits failed. Last error: ", lastError)

    ######### residual checks ###########



    if(anyNA(out$refittedResiduals)) warning("DHARMa::simulateResiduals warning: on refit = TRUE, at least one of the refitted models produced an error. Inspect the refitted model values. Results may not be reliable.")

    ## check for convergence problems

    ok = colSums(!is.na(out$refittedFixedEffects)) > 0 # fixes #592 (failed refits are not duplicate estimates)
    dup = sum(duplicated(out$refittedFixedEffects[, ok, drop = FALSE], MARGIN = 2))
    if (dup > 0){
      if (dup < sum(ok)/3){
        warning(paste("There were", dup, "of", sum(ok) ,"duplicate parameter estimates in the refitted models. This may hint towards a problem with optimizer convergence in the fitted models. Results may not be reliable. The suggested action is to not use the refitting procedure, and diagnose with tools available for the normal (not refitted) simulated residuals. If you absolutely require the refitting procedure, try changing tolerance / iterations in the optimizer settings."))
      } else {
        warning(paste("There were", dup, "of", sum(ok) ,"duplicate parameter estimates in the refitted models. This may hint towards a problem with optimizer convergence in the fitted models. Results are likely not reliable. The suggested action is to not use the refitting procedure, and diagnose with tools available for the normal (not refitted) simulated residuals. If you absolutely require the refitting procedure, try changing tolerance / iterations in the optimizer settings."))
        out$problems[[length(out$problems)+ 1]] = "error in refit"
      }
    }

    ######### residual calculations ###########

    # fixes #598 (k/n binomial: randomize residuals on the scale of the number of successes)
    trials = getTrials(fittedModel)
    if(is.null(integerResponse)) integerResponse = isIntegerValued(out$simulatedResponse)
    out$refittedResiduals = out$refittedResiduals * trials

    quantileState = getRandomState(randomizationSeed)
    on.exit(quantileState$restoreCurrent(), add = TRUE, after = FALSE)
    out$scaledResiduals = getQuantile(simulations = out$refittedResiduals,
                                      observed = out$fittedResiduals,
                                      integerResponse = integerResponse,
                                      method = "traditional",
                                      rotation = rotation)
  }

  ########### Wrapup ############

  out$integerResponse = integerResponse
  out$rotated = !is.null(rotation) # see recalculateResiduals() (#664)
  out$time = proc.time() - ptm
  out$randomState = randomState
  out$DHARMaVersion = utils::packageVersion("DHARMa") # residual definition changed in 0.6.0 (#653), see ensureDHARMa()

  class(out) = "DHARMa"

  if(plot == TRUE) plot(out)

  return(out)
}


#' Check simulated data
#'
#' The function checks if the simulated data seems fine.
#'
#' @param simulatedResponse the simulated response
#' @param nObs number of observations
#' @param nSim number of simulations
#'
#' @keywords internal
checkSimulations <- function(simulatedResponse, nObs, nSim){

  if(!inherits(simulatedResponse, "matrix")) securityAssertion("Simulation from the model produced wrong class.", stop = TRUE)

  if(any(dim(simulatedResponse) != c(nObs, nSim) )) securityAssertion("Simulations from the model do not have the same dimension as nObs.", stop = FALSE)

  if(any(!is.finite(simulatedResponse))) message("Simulations from your fitted model produce infinite values. Consider if this is sensible.")

  if(any(is.nan(simulatedResponse))) securityAssertion("Simulations from your fitted model produce NaN values. DHARMa cannot calculate residuals for this. This is nearly certainly an error of the regression package you are using.", stop = TRUE)
  if(any(is.na(simulatedResponse))) securityAssertion("Simulations from your fitted model produce NA values. DHARMa cannot calculate residuals for this. This is nearly certainly an error of the regression package you are using.", stop = TRUE)

}




#' Recalculate residuals with grouping
#'
#' The purpose of this function is to recalculate scaled residuals per group, based on the simulations done by [simulateResiduals].
#'
#' @param simulationOutput an object with simulated residuals created by [simulateResiduals].
#' @param group a grouping variable with one value per residual in simulationOutput. If specified as formula, e.g. group = ~group, NAs are handled automatically (recommended). A vector can also have one value per row of the data, see [testQuantiles].
#' @param aggregateBy function for the aggregation. Default is sum. This should only be changed if you know what you are doing. Note in particular that the expected residual distribution might not be flat anymore if you choose general functions, such as sd etc.
#' @param sel an optional selection of the observations to be aggregated: a logical vector, a vector of row indices, or a formula that returns TRUE or FALSE for each observation, e.g. sel = ~x > 0 (formulas that return row indices, such as ~which(x > 0), are not supported).
#' @param seed the random seed to be used within DHARMa. The default setting, recommended for most users, is to keep the random seed on a fixed value of 123. This means that you will always get the same randomization and thus the same result when running the same code. NULL = no new seed is set, but previous random state will be restored after simulation. FALSE = no seed is set, and random state will not be restored. The latter two options are only recommended for simulation experiments. See vignette for details.
#' @param method the quantile randomization method used. The two options implemented at the moment are probability integral transform (PIT-) residuals (current default), and the "traditional" randomization procedure, that was used in DHARMa until version 0.3.0 and is no longer recommended for refit = FALSE (it gives a message). For residuals simulated with refit = TRUE, "traditional" is always used, as in [simulateResiduals]; rotation is then not available. For details, see [getQuantile].
#' @param rotation optional rotation of the residual space to remove residual autocorrelation. See details in [simulateResiduals], section *Residual autocorrelation* for an extended explanation, and [getQuantile] for syntax. With "fitted", the covariance of the group sums is calculated from [getResponseCovariance] (only for aggregateBy = sum). The rotation used in simulationOutput is not taken over; if simulationOutput was rotated and rotation is not given, a message is shown. A covariance matrix must match the grouped or selected residuals (observations without a residual are not part of the group sums).
#' @return an object of class DHARMa, similar to what is returned by [simulateResiduals], but with additional outputs for the new grouped calculations. Its elements (e.g. $scaledResiduals) contain the results of the recalculation; elements that are not recalculated (e.g. $fittedModel and, with refit = FALSE, $fittedResiduals) are unchanged. The original object, without any recalculation, is kept in $original, and calling recalculateResiduals again starts from it. Moreover, there is a function 'aggregateByGroup', which aggregates a variable in the same way as the response (with aggregateBy), and 'groupLevels' gives the group of each grouped residual (residuals are in the order of levels(factor(group))). Predictors provided to plots and tests as formula or as vector with one value per observation are aggregated per group automatically (mean for numeric predictors that vary within groups); vectors with one value per group (also if there is only one observation per group) must be in the order of groupLevels.
#'
#' @details The function aggregates the observed and simulated data per group according to the function provided by the aggregateBy option. DHARMa residuals are then calculated exactly as for a single data point (see [getQuantile] for details). Observations without residual (NA, e.g. because of a missing response) are omitted from their group, with a message; groups without any residual stay NA. The function stops if fewer than 2 residuals remain after grouping and selection, and warns if fewer than 10 remain.
#'
#' \strong{Grouping by a random effect of the model}: with conditional simulations (the default of [simulateResiduals]), residuals grouped by a random effect, or by a coarser grouping of its levels (e.g. regions if plot is a random effect), concentrate around 0.5 even if the model is correct, because the random effects were fitted to the same group totals. The effect increases with the number of observations per group, and [testUniformity] and [testQuantiles] then often reject correct models. A message is shown for lme4, glmmTMB, spaMM, GLMMadaptive and brms models with random effect terms such as `(1 | group)`, for glmmTMB also in `ziformula`. No message is shown for terms without intercept such as `(0 + x | group)` and terms with a covariance structure such as `us(1 | group)`, and none at all for glmmTMB models that contain such a structure or a smooth term such as `s(x)`. For such groups, use `simulateResiduals(..., simulateREs = "unconditional")`. The grouped residuals then test the random effect level of the model, e.g. for a missing group-level predictor or a non-normal random effect distribution. For other groups, e.g. years that are not a random effect, keep conditional simulations, except in models with an observation-level random effect, where every grouping is affected. If unconditional simulations are not available (mgcv, INLA, inlabru), do not interpret tests on such groups. Residuals grouped by a categorical fixed effect of the model concentrate around 0.5 with both types of simulations.
#'
#' @seealso [simulateResiduals], [residuals.DHARMa]
#'
#' @example inst/examples/simulateResidualsHelp.R
#' @export
recalculateResiduals <- function(simulationOutput, group = NULL, aggregateBy = sum,
                                 sel = NULL, seed = 123,
                                 method = c("PIT", "traditional"),
                                 rotation = NULL){

  simulationOutput = ensureDHARMa(simulationOutput, convert = FALSE)
  force(group); force(sel) # fixes #661 (evaluate arguments before the seed is set)
  randomState <- getRandomState(seed)
  on.exit({randomState$restoreCurrent()})
  method = match.arg(method)
  if(isTRUE(simulationOutput$refit)) method = "traditional" # fixes #589 (as in simulateResiduals)

  wasRotated = isTRUE(simulationOutput$rotated) # before $original, which may be unrotated
  # ensures that the base simulation is always used for recalculate
  if(!is.null(simulationOutput$original)) simulationOutput = simulationOutput$original

  out = list()
  out$original = simulationOutput
  out$method = method
  out$aggregateBy = aggregateBy

  # group
  if(is.null(group) & is.null(sel) & is.null(rotation)) {return(simulationOutput)}
  else {
    if(wasRotated && is.null(rotation)) message("DHARMa::recalculateResiduals: the residuals in simulationOutput were rotated, but rotation is not given, so the recalculated residuals are not rotated. To rotate them, provide rotation (\"fitted\", \"estimated\", or a covariance matrix of the grouped or selected response).")
    if(!isTRUE(simulationOutput$refit)) traditionalMessage(method)
    if(is.null(group)) {group = 1:simulationOutput$nObs}
    else {
      group = getPredictor(simulationOutput, group, "group")
      if(identical(simulationOutput$simulateREs, "conditional") && groupsREs(simulationOutput$fittedModel, group)) # #383
        message("DHARMa::recalculateResiduals: the residuals are grouped by a random effect of the model (or by groups of its levels), but were simulated conditional on it. They concentrate around 0.5 even if the model is correct. For this grouping, use simulateResiduals(..., simulateREs = \"unconditional\"), see ?recalculateResiduals.")
    }
    out$group = group
    group = as.factor(group)

    # sel
    if(is.null(sel)) {
      sel = 1:simulationOutput$nObs
    } else {
      # formula (e.g. ~ Environment1 < 0.5) or logical (e.g. testData$group == 1)
      if(inherits(sel, "formula") || is.logical(sel)) sel = getPredictor(simulationOutput, sel, "sel")

      # if sel is numeric (e.g. 1:20)
      if(is.numeric(sel)){
        # models without data: rows removed because of NAs (#622)
        if(isTRUE(tryCatch(nrow(getData(simulationOutput$fittedModel)) != length(simulationOutput$scaledResiduals), error = function(e) tryCatch(length(attr(model.frame(simulationOutput$fittedModel), "na.action")) > 0, error = function(e) FALSE)))) warning("DHARMa: data used to fit the model and DHARMa residuals don't have the same length, probably because rows with NAs or rows excluded by subset were removed in the fit. sel will select rows based on the residuals and their order.")
      }
    }

    # fixes #134 (one NA residual made the whole group NA); groups without any residual stay NA
    isNA = is.na(simulationOutput$scaledResiduals)
    if(any(isNA)){
      rows = seq_len(simulationOutput$nObs)[sel]
      omit = isNA[rows] & group[rows] %in% group[rows][!isNA[rows]]
      if(any(omit, na.rm = TRUE)){
        omitNAMessage(omit %in% TRUE)
        sel = rows[!omit %in% TRUE]
      }
    }

    out$sel = sel
    if(nlevels(droplevels(group[sel])) < 2) stop("Calculations stopped - number of residuals < 2") # before aggregate(), which fails without rows

    aggregateByGroup <- function(x) aggregate(x[sel], by = list(group[sel]),
                                              FUN=aggregateBy)[,2]
    noResidual = aggregate(isNA[sel], by = list(group[sel]), FUN = all)[,2] # also NA if aggregateBy removes NAs

    out$observedResponse = aggregateByGroup(simulationOutput$observedResponse)
    out$observedResponse[noResidual] = NA
    if (length(out$observedResponse) < 10) warning("Residual calculations resulted in less than 10 residuals. Tests on such a low number of residuals rarely make sense.")
    out$fittedPredictedResponse = aggregateByGroup(simulationOutput$fittedPredictedResponse)
    out$simulatedResponse = apply(simulationOutput$simulatedResponse, 2,
                                  aggregateByGroup) # fixes #610 (also for refit = TRUE)

    # own seed for the randomization, as in simulateResiduals() and createDHARMa()
    quantileState = getRandomState(sample.int(.Machine$integer.max, 1))
    on.exit(quantileState$restoreCurrent(), add = TRUE, after = FALSE)

    if (simulationOutput$refit == FALSE){

      if(is.character(rotation) && identical(rotation, "fitted")){
        if(!identical(aggregateBy, sum)) stop("DHARMa::recalculateResiduals: rotation = \"fitted\" requires aggregateBy = sum.")
        if(is.null(simulationOutput$fittedModel)) stop("DHARMa::recalculateResiduals: rotation = \"fitted\" requires a fitted model. For residuals created with createDHARMa(), provide the covariance matrix of the response instead.")
        # covariance of the group sums: A V A', with A the aggregation matrix (rows in the order of the grouped residuals)
        keep = seq_len(simulationOutput$nObs)[sel]
        keep = keep[!is.na(keep) & !is.na(group[keep])]
        A = t(stats::model.matrix(~ g - 1, data = data.frame(g = droplevels(group[keep]))))
        V = getResponseCovariance(simulationOutput$fittedModel)[keep, keep, drop = FALSE]
        if(!identical(simulationOutput$simulateREs, "unconditional") && !hasCorrelatedErrors(simulationOutput$fittedModel)) warning("DHARMa::recalculateResiduals: rotation = \"fitted\" uses the covariance of unconditional simulations, but the residuals were simulated with simulateREs = \"", simulationOutput$simulateREs, "\".")
        rotation = A %*% V %*% t(A)
      }

      out$scaledResiduals = getQuantile(simulations = out$simulatedResponse ,
                                        observed = out$observedResponse,
                                        integerResponse = simulationOutput$integerResponse,
                                        method = method, rotation = rotation)

      ######## refit = T ##################
    } else {

      out$refittedPredictedResponse <- apply(simulationOutput$refittedPredictedResponse,
                                             2, aggregateByGroup)
      out$fittedResiduals = aggregateByGroup(simulationOutput$fittedResiduals)
      out$fittedResiduals[noResidual] = NA
      out$refittedResiduals = apply(simulationOutput$refittedResiduals, 2,
                                    aggregateByGroup)
      out$refittedPearsonResiduals = apply(simulationOutput$refittedPearsonResiduals,
                                           2, aggregateByGroup)

      out$scaledResiduals = getQuantile(simulations = out$refittedResiduals ,
                                        observed = out$fittedResiduals ,
                                        integerResponse = simulationOutput$integerResponse,
                                        method = method, rotation = rotation)
    }
    out$aggregateByGroup = aggregateByGroup
    out$groupLevels = levels(droplevels(group[sel])) # fixes #359 (group of each grouped residual)
    # one observation per group: vectors are taken in the order of groupLevels (#624)
    if(length(out$scaledResiduals) == sum(!is.na(group[sel])) && is.unsorted(match(out$groupLevels, as.character(group[sel]))))
      message("DHARMa: each group has one observation, and the grouped residuals are in the order of simulationOutput$groupLevels, not of the observations. Vectors with one value per grouped residual are used as given and must be in this order; formulas are reordered automatically.")
    out$nObs = out$nGroups = length(out$scaledResiduals) # fixes #603, #605 (nObs, nGroups after grouping and sel)
    out$rotated = !is.null(rotation)
    out$DHARMaVersion = utils::packageVersion("DHARMa")
    out = c(out, simulationOutput[setdiff(names(simulationOutput), names(out))]) # elements that are not recalculated
    out$randomState = randomState
    class(out) = "DHARMa"
    return(out)
  }
}


#' Is a grouping variable a random effect of the model?
#'
#' TRUE if each level of a random effect lies within one group, i.e. if the group is a random effect or a coarser grouping of its levels. Only terms such as (1 | group) or (x | group) in the model formula (glmmTMB: also ziformula) are considered, not random slopes without intercept, covariance structures such as us(1 | group), and mgcv or INLA models.
#'
#' @param fittedModel a fitted model
#' @param group a vector with one value per residual
#' @return TRUE or FALSE (also if the random effects cannot be extracted)
#' @keywords internal
groupsREs <- function(fittedModel, group){
  tryCatch({
    any(vapply(getREterms(fittedModel), function(term){
      if(attr(terms(as.formula(paste("~", sub("\\|.*", "", paste(deparse(term), collapse = ""))))), "intercept") == 0) return(FALSE)
      vars = all.vars(term[[3]])
      RE = getModelData(fittedModel, vars)[vars][!is.na(group), , drop = FALSE]
      nrow(unique(data.frame(group = group[!is.na(group)], RE))) == nrow(unique(RE))
    }, TRUE))
  }, error = function(e) FALSE)
}

# random effect terms such as (1 | group) in the model formula (glmmTMB: also ziformula), as calls; none if DHARMa may have simulated all random effects unconditionally
getREterms <- function(fittedModel){
  f = if(inherits(fittedModel, "MixMod")) formula(fittedModel, type = "random") else formula(fittedModel)
  if(inherits(f, "brmsformula")) f = f$formula
  getREs = function(f) lapply(grep("|", attr(terms(f), "term.labels"), fixed = TRUE, value = TRUE), str2lang)
  isBar = function(REs) vapply(REs, function(term) as.character(term[[1]])[1] %in% c("|", "||"), TRUE)
  REs = getREs(f)
  # with covariance structures or smooth terms (also in ziformula), DHARMa may have simulated all random effects unconditionally
  if(inherits(fittedModel, "glmmTMB")){
    REs = c(REs, getREs(fittedModel$modelInfo$allForm$ziformula))
    blocks = unlist(lapply(fittedModel$modelInfo$reStruc[c("condReStruc", "ziReStruc")], names)) # without "|": smooth terms, e.g. s(x)
    if(!all(isBar(REs)) || !all(grepl("|", blocks, fixed = TRUE))) return(list())
  }
  REs[isBar(REs)]
}

# number of random effects, e.g. two per level of g for (x | g), summed over the terms (0 if unknown)
countREs <- function(fittedModel){
  if(inherits(fittedModel, "gam")) return(sum(vapply(fittedModel$smooth, function(s) if(inherits(s, "random.effect")) s$bs.dim else 0, 0)))
  groups = function(g) c(if(is.call(g) && identical(g[[1]], as.name("/"))) groups(g[[2]]), list(all.vars(g))) # a/b: a and a:b
  tryCatch(sum(vapply(getREterms(fittedModel), function(term){
    data = getModelData(fittedModel, all.vars(term))
    effects = term[[2]]
    if(is.call(effects) && identical(effects[[1]], as.name("|"))) effects = effects[[2]] # brms: (1 | ID | g)
    ncol(model.matrix(as.formula(call("~", effects), environment(formula(fittedModel))), data)) * sum(vapply(groups(term[[3]]), function(g) nrow(unique(data[g])), 0L))
  }, 0)), error = function(e) 0)
}

# #707: message if a significant test can come from conditional simulations with many random effects compared to the number of observations
# (rules from simulations of correct models, see Code/DHARMaIssues/707_message.md); ratio: dispersion ratio, only for testDispersion()
manyREsMessage <- function(simulationOutput, p.value, test, ratio = NULL){
  model = simulationOutput$fittedModel
  conditional = identical(simulationOutput$simulateREs, "conditional") || inherits(model, "gam") # always for gam
  if(!isTRUE(p.value < 0.05) || !conditional || isTRUE(simulationOutput$refit) || !is.null(simulationOutput$group)) return(invisible())
  nObs = sum(!is.na(simulationOutput$scaledResiduals))
  nREs = countREs(model)
  if(nREs <= (if(isTRUE(ratio <= 1)) 1.5 else 3) * sqrt(nObs)) return(invisible())
  possible = if(is.null(ratio)) mean(abs(simulationOutput$scaledResiduals - 0.5), na.rm = TRUE) < 0.25 # residuals of correct models concentrate around 0.5
  else if(grepl("lognormal", getFamily(model)$family, ignore.case = TRUE)) TRUE # predictions can be far off
  else if(ratio > 1) FALSE
  else if(grepl("nbinom1?2|negative binomial|negbin(2|omial)?$|gamma", getFamily(model)$family, ignore.case = TRUE)) TRUE # strong dispersion
  else { # rare events
    events = mean(getObservedResponse(model), na.rm = TRUE)
    if(isBinomialFamily(model)) events = min(events, mean(getTrials(model)) - events)
    simulationOutput$integerResponse && events < 0.2
  }
  if(possible) message(structure(class = c("manyREsMessage", "message", "condition"), list(call = NULL, message = paste0(
    "DHARMa: the ", test, " is significant. This can have a real cause, but also occurs for correct models with many random effects compared to the number of observations (here ", nREs, " and ", nObs, "). ",
    if(!is.null(ratio)) "See ?testDispersion.\n" else paste0(if(!inherits(model, "gam")) "Compare with simulateResiduals(..., simulateREs = \"unconditional\") and see " else "See ", "section \"Mixed models\" in ?testQuantiles.\n")))))
}

# displays the message above only once per help page (?testDispersion, ?testQuantiles) for several tests or plots
onceManyREs <- function(expr){
  shown = character()
  withCallingHandlers(expr, manyREsMessage = function(m){
    page = sub(".*[?]", "", conditionMessage(m))
    if(page %in% shown) invokeRestart("muffleMessage") else shown <<- c(shown, page)
  })
}
