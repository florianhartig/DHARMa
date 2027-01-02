# General notes -----------------------------------------------------------


# This file contains the wrappers for the models supported by DHARMa.
# The design philosophy is that DHARMa interacts with packages ONLY via the wrappers,
# so that the internal package functions can rely on a standardized interface.
#
# The currently supported models can be returned via getPossibleModels().
#
# Below, you find under the section "Generic S3 Wrappers" the 6 Wrapper
# functions that need to be implemented to add a model to DHARMa.
#
# Each of these generics has a default, which may already work with a given
# model class. The general approach for integrating a package in DHARMa is
#
# i) test if the default DHARMa wrappers work as intended.
# ii) if not, define new class-specific S3 wrapper (e.g. getSimulations.gam).

# See comments in the help of the generic S3 functions for guidance about how to implement each function.


# Checks -----------------------------------------------------------

#' Check if the fitted model is supported by DHARMa
#'
#' The function checks if the fitted model is supported by DHARMa, and if there are other issues that could create problems.
#'
#' @param fittedModel a fitted model.
#' @param stop whether to throw an error if the model is not supported by DHARMa.
#'
#' @details The main purpose of this function is to check if the fitted model class is supported by DHARMa. The function additionally checks for properties of the fitted model that could create problems for calculating residuals or working with the results in DHARMa.
#'
#' GLMMadaptive beta-binomial models with more than one trial per observation require GLMMadaptive >= 0.9-9; earlier versions simulate a single trial regardless of the response.
#'
#'
#' @keywords internal
checkModel <- function(fittedModel, stop = FALSE){

  out = TRUE

  if(!(class(fittedModel)[1] %in% getPossibleModels())){
    if(stop == FALSE) warning("DHARMa: fittedModel not in class of supported models. Absolutely no guarantee that this will work!")
    else stop("DHARMa: fittedModel not in class of supported models.")

  }

  if(class(fittedModel)[1] == "brmsfit") {
    # #612 (these models stopped later with unclear errors); family()$family is NULL for multivariate models
    brmsFamily = family(fittedModel)$family
    if(is.null(brmsFamily) || brmsFamily %in% c("categorical", "multinomial", "dirichlet", "dirichlet2", "logistic_normal", "cumulative", "sratio", "cratio", "acat", "hurdle_cumulative"))
      stop("DHARMa: multivariate, categorical and ordinal brms models are not supported.")
    # #687 (the imputation ignores the correlation of the observations; for time series, standata() also sorts the rows)
    brmsTerms = brms::brmsterms(fittedModel$formula)
    if(!is.null(brmsTerms$adforms$cens) && any(sapply(brmsTerms$dpars, function(x) !is.null(x$ac))))
      stop("DHARMa: brms models that combine censored responses (cens()) with autocorrelation terms are not supported.")
    warning("DHARMa: only simple brms models are supported as of DHARMa version 0.5.0. Multivariate, categorical and ordinal models stop with an error; for other models, DHARMa doesn't check whether your model can be checked reliably.")
  }

  if(inherits(fittedModel, "gam") && inherits(fittedModel$family, "family") && (sub("\\(.*", "", fittedModel$family$family) %in% c("Multivariate normal", "multinom", "Cox PH", "twlss", "cnorm", "clog", "cpois") || startsWith(fittedModel$family$family, "gfam"))) stop("DHARMa: gam models with the families mvn(), multinom(), cox.ph(), twlss(), cnorm(), clog(), cpois() and gfam() are not supported.") # family names of cnorm() and clog() include the parameter, e.g. "cnorm(1.79)"

  # #612: gamm()$gam and gamm4()$gam lack the random effects of random = (and the glm class of gam() fits)
  if(inherits(fittedModel, "gam") && !inherits(fittedModel, "glm")) stop("DHARMa: the $gam part of gamm() and gamm4() models is not supported, because it does not contain the random effects specified in random =. For gamm4(), use the $mer part (see vignette(\"DHARMaSupportedPackages\", package = \"DHARMa\")); alternatively, fit the random effects in gam() with s(group, bs = \"re\").")

  # #565: earlier GLMMadaptive versions simulate one trial for grouped beta-binomial responses.
  if(inherits(fittedModel, "MixMod") && getFamily(fittedModel)$family == "beta binomial" &&
     utils::packageVersion("GLMMadaptive") < "0.9-9" && any(getTrials(fittedModel) > 1)){
    stop("DHARMa: simulations of GLMMadaptive beta.binomial() models with more than one trial are wrong in GLMMadaptive < 0.9-9; please update GLMMadaptive.")
  }

  # fixes #478 (phylolm provides no simulations for poisson_GEE)
  if(inherits(fittedModel, "phyloglm") && fittedModel$method == "poisson_GEE") stop("DHARMa: phyloglm models with method = \"poisson_GEE\" are not supported. A GEE specifies only the mean and variance, not a distribution from which DHARMa could simulate, and phylolm provides no simulations for this method. See https://github.com/florianhartig/DHARMa/issues/339")
  # see #339 (GEE objects inherit glm methods, but simulations ignore the GEE structure)
  if(inherits(fittedModel, "gee")) warning("DHARMa: GEE models are not supported. Simulations (if they run at all) are drawn from the marginal GLM and ignore the working correlation and the scale parameter. Plots of residuals against fitted values and predictors can show problems in the mean structure, but the tests assume independent data with the GLM dispersion and will therefore flag overdispersion and within-cluster correlation that the GEE accounts for. See https://github.com/florianhartig/DHARMa/issues/339")
}

#' get possible models
#'
#' returns a list of supported model classes
#'
#' @keywords internal
getPossibleModels <- function(){c("lm", "glm", "negbin", "lmerMod", "lmerModLmerTest", "glmerMod", "gam", "bam", "glmmTMB", "HLfit", "MixMod", "phylolm", "phyloglm", "mmrm", "brmsfit", "inla", "bru")}


weightsWarning = "Model was fit with prior weights. These will be ignored in the simulation. See ?getSimulations for details."


######### Generic S3 Wrappers #############

#' Get model response
#'
#' Extract the response of a fitted model.
#'
#' The purpose of this function is to safely extract the observed response (dependent variable) of the fitted model classes.
#'
#'
#' @param object a fitted model.
#' @param ... additional parameters.
#'
#' @return a vector with the observed response, on the scale of the simulations of [getSimulations] (e.g. the number of successes for binomial models with more than one trial, 0 / 1 for a factor response).
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getRefit], [getSimulations], [getFixedEffects], [getFitted]
#' @author Florian Hartig
#' @export
getObservedResponse <- function (object, ...) {
  UseMethod("getObservedResponse", object)
}


#' Get model simulations
#'
#' @description Wrapper to simulate from a fitted model.
#'
#' @param object a fitted model.
#' @param nsim number of simulations.
#' @param simulateREs which hierarchical levels should be re-simulated. If \code{conditional}, the simulations are done conditional on all fitted random effects (default). If \code{unconditional}, all hierarchical levels are re-simulated, including the random effects. With \code{user-specified}, the default simulate function of the respective fitted model object is used. See details and [simulateResiduals].
#' @param type if simulations should be prepared for getQuantile or for refit.
#' @param ... additional parameters to be passed on, usually to the simulate function of the respective model class.
#'
#' @return a matrix with simulations (type = "normal"), or a data.frame with one simulation per column in the format needed to refit the model (type = "refit"). If conditional simulations are not available for a glmmTMB model, the attribute "simulateREs" is "unconditional".
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getRefit], [getFixedEffects], [getFitted]
#'
#' @details The purpose of this function is to wrap or implement the simulate function of different model classes to return simulations from fitted models in a standardized way. The supported model classes and their simulation options (incl. prior weights) are listed in [simulateResiduals].
#'
#' One important parameter is simulateREs, which controls which hierarchical levels are held constant (conditioned on), and which are re-simulated. The default as of DHARMa 0.5.0 is to simulate "conditional" on all fitted random effects (for exceptions, e.g. in glmmTMB models, see [simulateResiduals]). The setting "unconditional" re-simulates all REs.
#'
#' With simulateREs = "user-specified", users can supply additional parameters to the simulate function of the respective model class and thus condition on specific REs or structures. The exact behavior will depend on the regression package. For details, please see vignette("DHARMaSupportedPackages", package = "DHARMa"), or consult the help of the different packages. If choosing simulateREs = "user-specified" with no additional parameters, the default simulation function of the respective regression package is used. This corresponds to the DHARMa behavior prior to 0.5.0.
#'
#' If the model was fit with weights and the respective model class does not include the weights in the simulations, getSimulations will throw a warning (except for spaMM). The background is if weights are used on the likelihood directly, then what is fitted is effectively a pseudo likelihood, and there is no way to directly simulate from the specified likelihood. Whether or not residuals can be used in this case depends very much on what is tested and how weights are used. I'm sorry to say that it is hard to give a general recommendation, you have to consult someone that understands how weights are processed in the respective model class.
#'
#' Binomial models with a cbind(successes, failures) response and prior weights are not supported for glm, lme4, glmmTMB and mgcv; getSimulations stops for them. For spaMM and GLMMadaptive, the simulations ignore the prior weights (for spaMM without a warning).
#'
#' For brms models with censored responses (cens()), the simulations are not censored. [simulateResiduals] therefore replaces the censored observations, see section *Supported model classes* there.
#'
#' @author Florian Hartig
#' @export
getSimulations <- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...) {
  UseMethod("getSimulations", object)
}

#' Extract fixed effects of a supported model
#'
#' A wrapper to extract fixed effects of a supported model.
#'
#' @param object a fitted model.
#' @param ... additional parameters.
#' @return a named numeric vector with the estimated fixed effects (for glmmTMB and GLMMadaptive models, of the conditional / main model).
#' @example inst/examples/wrappersHelp.R
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFitted]
#' @export
getFixedEffects <- function(object, ...){
  UseMethod("getFixedEffects", object)
}


#' Get model refit
#'
#' Wrapper to refit a fitted model.
#'
#' @param object a fitted model.
#' @param newresp the new response that should be used to refit the model.
#' @param ... additional parameters to be passed on to the refit or update function that is used to refit the model.
#'
#' @details The purpose of this wrapper is to standardize the refit of a model. The behavior of this function depends on the supplied model. When available, it uses the refit method, otherwise it will use update. For glmmTMB, the model call is evaluated again with the new response in the environment of the model formula.
#'
#' Refits based on update use the data stored in the model if available (e.g. glm, GLMMadaptive), otherwise the data object of the model call, or, for models fitted without data, the variables in the environment of the model formula. As in the fit, terms such as poly() are computed on all rows of these data. They must not be changed after fitting: if the refit detects that rows or values used in the fit were changed, it stops with an error.
#'
#' @return the model refitted to newresp.
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getFixedEffects], [getPartialRefit]
#' @author Florian Hartig
#' @export
getRefit <- function (object, newresp, ...) {
  UseMethod("getRefit", object)
}

#' Refit a mixed model with fixed parameters
#'
#' Wrapper to refit a fitted mixed model to a new response, with the parameters (fixed effects, random-effect variances and dispersion parameters) held at their fitted values, so that only the random effects (conditional modes) are estimated again. This function is used by [testDispersion] with type = "partialRefit"; for a dispersion test, there is no need to call it directly.
#'
#' @param object a fitted model.
#' @param newresp the new response that should be used to refit the model, in the format of [getSimulations] with type = "refit".
#' @param ... additional parameters to be passed on to the update function that is used to refit the model.
#'
#' @details Methods are available for mixed models fitted with lme4, glmmTMB and the function fitme of spaMM (except COMPoisson models). For other model classes, the function stops with an error.
#'
#' In the following cases, some parameters are estimated again:
#'
#' * lme4 linear mixed models: the fixed effects and the residual variance; only the relative random-effect covariance parameters (theta) are held fixed.
#' * glmer models with a dispersion parameter (e.g. Gamma): the dispersion parameter.
#' * glmer models with nAGQ = 0 and glmmTMB models with REML = TRUE: the fixed effects.
#'
#' @return the refitted model.
#'
#' @seealso [getRefit], [getSimulations], [testDispersion]
#' @example inst/examples/getPartialRefitHelp.R
#' @author Florian Hartig
#' @export
getPartialRefit <- function (object, newresp, ...) {
  UseMethod("getPartialRefit", object)
}

#' @rdname getPartialRefit
#' @export
getPartialRefit.default <- function (object, newresp, ...) {
  stop("DHARMa: refits with fixed parameters (testDispersion with type = \"partialRefit\") are not available for models of class ", class(object)[1], ". Available are lme4, glmmTMB and spaMM (fitme) models.", call. = FALSE)
}

#' Get fitted/predicted values
#'
#' Wrapper to get the fitted/predicted response of the model at the response scale.
#'
#' The purpose of this wrapper is to extract the fitted values, which is implemented via predict(model, type = "response") for most model classes.
#'
#' For mgcv models with several linear predictors (e.g. gaulss), the first column of the predictions is returned. This is the mean for gaulss and gammals, but the location parameter for gevlss and shash.
#'
#' If you implement this function for a new model class, you should include an option to modify which random effects (REs) are included in the predictions. If this option is not available, it is essential that predictions are provided marginally/unconditionally, i.e. without the RE estimates (because of https://github.com/florianhartig/DHARMa/issues/43), which corresponds to re.form = ~0 in lme4.
#'
#' @param object a fitted model.
#' @param ... additional parameters, passed on only for brms models (to brms::posterior_epred) and gam models with several linear predictors (to predict).
#'
#' @return a numeric vector with the fitted values on the response scale, one per observation.
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFixedEffects]
#'
#' @author Florian Hartig
#' @export
getFitted <- function (object, ...) {
  UseMethod("getFitted", object)
}

#' Get fitted/predicted values on the scale of the observed response
#'
#' Wrapper to get the fitted/predicted values of the model on the same scale as the observed response ([getObservedResponse]) and the simulations ([getSimulations]).
#'
#' For most models, this is identical to [getFitted]. The exceptions are binomial, beta-binomial and Conway-Maxwell-binomial models with more than one trial per observation (k/n models), specified either as cbind(successes, failures) or as proportions with the number of trials provided via weights. For these models, [getObservedResponse] and [getSimulations] return the number of successes, whereas [getFitted] returns the predicted proportions. getFittedResponse returns the predicted proportions multiplied by the number of trials, i.e. the expected number of successes.
#'
#' [simulateResiduals] stores the fitted response as fittedPredictedResponse, which is used e.g. by [testDispersion] (refit = FALSE) to calculate the raw residuals (see its help), and as default predictor in [plotResiduals] and [testQuantiles].
#'
#' @param object a fitted model.
#' @param ... additional parameters to be passed on, usually to [getFitted].
#'
#' @return a numeric vector with the fitted values on the scale of the observed response, one per observation.
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getFitted], [getObservedResponse], [getSimulations]
#' @export
getFittedResponse <- function (object, ...) {
  UseMethod("getFittedResponse", object)
}


#' Get model residuals
#'
#' Wrapper to get the residuals of a fitted model.
#'
#' The purpose of this wrapper is to standardize the extraction of model residuals. Whether the residuals are conditional on the fitted random effects depends on the model class, see Value.
#'
#' @param object a fitted model.
#' @param ... additional parameters to be passed on, usually to the residual function of the respective model class.
#'
#' @return a numeric vector with the residuals on the response scale (type = "response" of the residual function of the model class), one per observation: observed minus fitted values, for mixed models usually conditional on the fitted random effects (unlike [getFitted]; INLA and inlabru: population level, as [getFitted]), and for binomial models with more than one trial as proportions (brms: numbers of successes); [simulateResiduals] stores them as numbers of successes.
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFixedEffects], [getFitted]
#'
#' @author Florian Hartig
#' @export
getResiduals <- function (object, ...) {
  UseMethod("getResiduals", object)
}


#' Get Pearson residuals
#'
#' Wrapper to get the Pearson residuals of a fitted model.
#'
#' The purpose of this wrapper is to extract the Pearson residuals of a fitted model.
#'
#' @param object a fitted model.
#' @param ... additional parameters to be passed on, usually to the residual function of the respective model class.
#'
#' @return a numeric vector with the Pearson residuals, one per observation.
#' @note Pearson residuals are not supported for `brms` models.
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFixedEffects], [getFitted]
#'
#' @author Florian Hartig
#' @export
getPearsonResiduals <- function (object, ...) {
  UseMethod("getPearsonResiduals", object)
}

#' Get model family
#'
#' Wrapper to get the family of a fitted model.
#'
#' @param object a fitted model.
#' @param ... additional parameters to be passed on.
#'
#' @return the family of the model, usually an object of class family (see [stats::family]); for phylolm and phyloglm models, a list with the element family.
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFixedEffects], [getFitted]
#'
#' @author Florian Hartig
#' @export
getFamily <- function (object, ...) {
  UseMethod("getFamily", object)
}


#' Get model data
#'
#' Wrapper to get the data that was used to fit a model.
#'
#' @param object a fitted model.
#' @param ... additional parameters to be passed on.
#'
#' @note  The data is retrieved from the environment where the model was fit, which is usually your current environment. If you delete the data from the environment or change it after fitting the model this function will probably not work or get the wrong dataset, respectively. For models fitted without data argument, it stops with an error. For spaMM models, the data stored in the model object is returned (only the rows used in the fit, i.e. rows with NAs in model variables are removed).
#'
#' If 'lme4', 'nlme' or 'mgcv' are attached after DHARMa, `getData()` calls the function of the same name in 'nlme', which also works for the model classes supported by DHARMa. For models without a method in 'nlme', use `DHARMa::getData()`.
#'
#' @return the data used to fit the model, usually a data.frame.
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFixedEffects], [getFitted]
#'
#' @author Florian Hartig
#' @export
getData <- function (object, ...) {
  UseMethod("getData", object)
}



#' Get predictor names
#'
#' Wrapper to get the names of the predictors used in the model
#'
#' @param object a fitted model.
#' @param ... additional parameters to be passed on.
#'
#' @return a character vector with the names of the predictors (for most model classes, the columns of the model frame except the response).
#'
#' @example inst/examples/wrappersHelp.R
#'
#' @seealso [getObservedResponse], [getSimulations], [getRefit], [getFixedEffects], [getFitted]
#'
#' @author Florian Hartig
#' @export
getPredictorNames <- function (object, ...) {
  UseMethod("getPredictorNames", object)
}




# nObs

# default -----------------------------------------------------------------

#' @rdname getObservedResponse
#' @export
getObservedResponse.default <- function (object, ...){
  getResponseScale(model.frame(object)[,1], object)
}

# observed response or one refit-format simulation on the scale of observedResponse (#632)
getResponseScale <- function(out, object){

  # observation is factor - unlike lme4 and older, glmmTMB simulates nevertheless as numeric
  if(is.factor(out)) out = as.numeric(out) - 1

  # check for weights in k/n case
  if(isBinomialFamily(object) && "(weights)" %in% colnames(model.frame(object))){
    x = model.frame(object)
    out = roundCounts(out * x$`(weights)`)
  }

  if(is.matrix(out)){
    # case scaled variables or something like that
    if(ncol(out) == 1){
      out = as.vector(out)
    } else if(ncol(out) == 2) {
      # case k/n binomial
      if(!isBinomialFamily(object)) securityAssertion("nKcase - wrong family")
      out = out[,1]
    }
    else securityAssertion("Response in the model is a matrix with > 2 dim")
  }
  return(out)
}

# refit simulations (data.frame): for cbind(successes, failures) responses, convert numbers of successes (simulations * scale) to that format; otherwise unchanged
cbindRefitResponse <- function(out, object, scale = 1){
  resp = model.frame(object)[[1]]
  if(isBinomialFamily(object) && is.matrix(resp) && ncol(resp) == 2) for(i in seq_along(out)){
    k = round(out[[i]] * scale)
    out[[i]] = cbind(k, rowSums(resp) - k)
    colnames(out[[i]]) = colnames(resp)
  }
  out
}

#' @rdname getRefit
#' @importFrom lme4 refit
#' @export
getRefit.default <- function (object, newresp, ...){
  refit(object, newresp, ...)
}

#' @rdname getSimulations
#' @export
getSimulations.default <- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs)

  checkBinomialMatrixWeights(object)

  out = if(inherits(object, "merMod")) simulateMerMod(object, nsim = nsim, ...) else simulate(object, nsim = nsim, ...)

  if (type == "normal"){
    if(isBinomialFamily(object)){

      if(is.factor(out[[1]])){
        if(nlevels(out[[1]]) != 2){
          warning("The fitted model has a factor response with number of levels not equal to 2 - there is currently no sensible application in DHARMa that would lead to this situation. Likely, you are trying something that doesn't work.")
        }
        else{
          out = data.matrix(out) - 1
        }
      }

      if (is.matrix(out[[1]])){
        # k/n binomial case first (#568)
        out = as.matrix(out)[,seq(1, (2*nsim), by = 2)]
      } else if("(weights)" %in% colnames(model.frame(object))){
        x = model.frame(object)
        out = roundCounts(data.matrix(out) * x$`(weights)`)
      }
    }
    if(!is.matrix(out)) out = data.matrix(out)
  }

  return(out)
}


#' @rdname getFixedEffects
#' @importFrom lme4 fixef
#' @export
getFixedEffects.default <- function(object, ...){

  if(class(object)[1] %in% c("glm", "lm", "gam", "bam", "negbin") ){
    out  = coef(object)
  } else if(inherits(object, c("merMod", "HLfit"))){ # merMod includes subclasses such as lmerModLmerTest
    out = fixef(object)
  } else if(class(object)[1] %in% c("glmmTMB")){
    out = glmmTMB::fixef(object)
    out = out$cond
  } else {
    out = coef(object)
    if(is.null(out)) out = fixef(object)
  }
  return(out)
}

#' @rdname getFitted
#' @export
getFitted.default <- function (object,...){
  out = predict(object, type = "response", re.form = ~0)
  as.vector(out) # introduced because of phyr error
}

#' @rdname getFittedResponse
#' @export
getFittedResponse.default <- function (object, ...){
  # k/n binomial: getFitted returns proportions, here we return number of success
  getFitted(object, ...) * getTrials(object)
}

# binomial, beta-binomial and Conway-Maxwell-binomial families (names in glm/glmmTMB, spaMM and GLMMadaptive)
isBinomialFamily <- function(object) getFamily(object)$family %in% c("binomial", "betabinomial", "betabin", "beta binomial", "combinomial")

# fixes #620 (fixed lists of family names missed integer-valued families): TRUE if all simulations are whole numbers
isIntegerValued <- function(simulations){
  x = as.numeric(simulations)
  all(abs(x - round(x)) <= 1e-6 * pmin(1, abs(x)), na.rm = TRUE) # relative for values below 1: small continuous values are no integers
}

# proportions * trials: (k/n)*n is not always exactly k, so that ties between observed and simulated counts would be missed
roundCounts <- function(x){
  count = which(abs(x - round(x)) < 1e-6)
  x[count] = round(x[count])
  x
}

# number of trials per observation for k/n binomial models, 1 otherwise
getTrials <- function(object){
  if(inherits(object, "inla")) return(getInlaInfo(object)$Ntrials) # INLA has no model.frame(); Ntrials is 1 for non-binomial likelihoods (#341)
  out = 1
  if(isBinomialFamily(object)){
    x = model.frame(object)
    # number of trials given via cbind(successes, failures)
    if(is.matrix(x[[1]]) && ncol(x[[1]]) == 2) out = out * rowSums(x[[1]])
    # number of trials given via weights (response = proportion)
    if("(weights)" %in% colnames(x)) out = out * x$`(weights)`
  }
  return(out)
}

# Uncertainty of the linear predictor eta (including REs) given the data and the variance parameters, for the default test in testDispersion() (#663).
# Returns the variance of eta, the variance of the mean relative to its square, and getVariance(A), the variances of t(A) %*% eta for a sparse matrix A.
# NULL if not available, or if the simulations are not conditional on the REs. grouped: whether getVariance() is needed for groups of observations.
getLinearPredictor <- function(object, simulationOutput, grouped = FALSE){
  object = unpadModel(object)
  package = c(lm = "stats", merMod = "lme4", glmmTMB = "glmmTMB", HLfit = "spaMM", MixMod = "GLMMadaptive")
  package = package[inherits(object, names(package), which = TRUE) > 0]
  if(length(package) == 0 || any(is.infinite(simulationOutput$simulatedResponse))) return(NULL)
  requireNamespace(if(inherits(object, "gam")) "mgcv" else package[1], quietly = TRUE) # methods for models from saveRDS()
  n = simulationOutput$nObs
  fam = getFamily(object)
  getMean = fam$linkinv # mean of the response (without trials and zero-inflation) for given eta
  if(isTRUE(fam$zero_truncated)) getMean = function(eta) fam$linkinv(eta, mu_truncated = TRUE) # spaMM
  quadratic = function(V, B) Matrix::colSums(B * (V %*% B)) # diagonal of t(B) %*% V %*% B
  # fixed effects with design matrix X and covariance matrix V, REs with design matrix Z, sparse Hessian H and derivative with respect to the fixed effects
  joint = function(X, V, Z = NULL, H = NULL, derivative = NULL){
    if(is.null(H)) return(function(A) quadratic(V, Matrix::crossprod(X, A)))
    cholesky = Matrix::Cholesky(Matrix::forceSymmetric(H), LDL = FALSE)
    function(A){
      B = Matrix::crossprod(Z, A)
      out = Matrix::colSums(Matrix::solve(cholesky, Matrix::solve(cholesky, B, system = "P"), system = "L")^2)
      if(is.null(derivative)) out else out + quadratic(V, Matrix::crossprod(X, A) + Matrix::crossprod(derivative, B))
    }
  }
  out = tryCatch({
    out = if(inherits(object, "gam") && (is.matrix(object$linear.predictors) || startsWith(object$family$family, "Zero inflated"))) NULL
    else if(inherits(object, "lm")){ # also glm, gam
      X = Matrix::Matrix(model.matrix(object)) # sparse if most entries are 0 (REs with many levels)
      if(!inherits(object, "gam")) X = X[, !is.na(coef(object)), drop = FALSE]
      list(eta = if(is.null(object$linear.predictors)) fitted(object) else object$linear.predictors, # lm: fitted
           getVariance = joint(X, if(inherits(object, "gam")) vcov(object) else vcov(object, complete = FALSE)))
    } else if(inherits(object, "merMod")){
      get = function(name) lme4::getME(object, name)
      LambdatZt = get("Lambdat") %*% get("Zt")
      list(eta = predict(object, type = "link"), getVariance = function(A){
        CL = Matrix::solve(get("L"), Matrix::solve(get("L"), LambdatZt %*% A, system = "P"), system = "L")
        CR = Matrix::solve(t(get("RX")), Matrix::crossprod(get("X"), A) - Matrix::crossprod(get("RZX"), CL))
        (if(lme4::isLMM(object) || utils::packageVersion("lme4") < "2.1-0") sigma(object)^2 else 1) * (Matrix::colSums(CL^2) + Matrix::colSums(CR^2)) # since lme4 2.1-0, glmer() includes the dispersion parameter in the weights
      })
    } else if(inherits(object, "glmmTMB")){
      # before spHess(), which crashes R for models from saveRDS() or parallel workers unless predict() has restored them
      eta = predict(object, type = "link")
      if(fam$family == "ordbeta") return(NULL) # the mean depends on further parameters
      if(startsWith(fam$family, "truncated")){
        phi = predict(object, type = "disp")
        logP0 = switch(fam$family, truncated_poisson = function(mu) -mu, truncated_nbinom1 = function(mu) -mu / phi * log1p(phi), truncated_nbinom2 = function(mu) -phi * log1p(mu / phi))
        if(is.null(logP0)) return(NULL)
        getMean = function(eta) fam$linkinv(eta) / -expm1(logP0(fam$linkinv(eta)))
      }
      env = object$obj$env
      lastPar = env$last.par
      on.exit(env$last.par <- lastPar) # changed by env$f()
      par = env$last.par.best
      type = names(par)
      random = env$random # NULL without REs; also contains the fixed effects with REML = TRUE
      X = glmmTMB::getME(object, "X")
      fixed = env$map[["beta"]] # not $beta, which also matches betadisp
      if(!is.null(fixed)) X = X[, !is.na(fixed), drop = FALSE] # fixed by the user
      Z = H = derivative = V = NULL
      if(length(random) > 0){
        H = env$spHess(par, random = TRUE)
        Z = Matrix::Matrix(0, n, length(random), sparse = TRUE)
        if("b" %in% type) Z[, type[random] == "b"] = glmmTMB::getME(object, "Z")
        if("beta" %in% type[random]) Z[, type[random] == "beta"] = X
      }
      if(!"beta" %in% type[random]){
        beta = which(type == "beta")
        hessian = vapply(beta, function(i){
          step = replace(numeric(length(par)), i, 1e-4)
          as.vector(env$f(par + step, order = 1) - env$f(par - step, order = 1)) / 2e-4
        }, numeric(length(par)))
        if(length(random) > 0) derivative = -Matrix::solve(H, hessian[random, , drop = FALSE])
        V = vcov(object)$cond[colnames(X), colnames(X), drop = FALSE] # without coefficients of redundant predictors (NA)
        if(anyNA(V)) V = solve(hessian[beta, , drop = FALSE] + if(length(random) > 0) as.matrix(Matrix::crossprod(hessian[random, , drop = FALSE], derivative)) else 0) # singular fits
      }
      list(eta = eta, getVariance = joint(X, V, Z, H, derivative))
    } else if(inherits(object, "HLfit")){
      if(grouped && n > 5000) stop("spaMM needs too much memory for grouped residuals with more than 5000 observations")
      getVar = function(cov) suppressMessages(spaMM::get_predVar(object, variances = list(linPred = TRUE, disp = FALSE, cov = cov)))
      list(eta = predict(object, type = "link")[, 1], getVariance = function(A){
        if(length(A@x) == ncol(A)) as.vector(Matrix::crossprod(A^2, getVar(FALSE))) else quadratic(getVar(TRUE), A) # one observation per column: no covariances needed
      })
    } else if(inherits(object, "MixMod")){
      if(!is.null(object$Terms$termsX_zi)) return(NULL)
      if(length(object$Terms$termsZ) > 1) stop("not available for nested random effects")
      X = model.matrix(object$Terms$termsX, object$model_frames$mfX)
      Z = model.matrix(object$Terms$termsZ[[1]], object$model_frames$mfZ[[1]])
      q = ncol(Z)
      id = match(as.character(object$id[[1]]), names(object$post_vars))
      eta = as.vector(X %*% object$coefficients + rowSums(Z * object$post_modes[id, seq_len(q), drop = FALSE])) # predict() sorts the data differently and fails for NAs
      offset = model.offset(object$model_frames$mfX)
      if(!is.null(offset)) eta = eta + offset
      Z = Matrix::sparseMatrix(i = rep(seq_len(n), q), j = (rep(id, q) - 1) * q + rep(seq_len(q), each = n), x = as.vector(Z), dims = c(n, q * length(object$post_vars)))
      H = Matrix::bdiag(lapply(object$post_vars, function(V) solve(V[seq_len(q), seq_len(q), drop = FALSE])))
      variance = apply(simulationOutput$simulatedResponse, 1, var)
      slope = getTrials(object) * (object$family$linkinv(eta + 1e-4) - object$family$linkinv(eta - 1e-4)) / 2e-4
      weight = ifelse(variance > 0, slope^2 / variance, 0)
      list(eta = eta, getVariance = joint(X, vcov(object, parm = "fixed-effects"), Z, H, -Matrix::solve(H, Matrix::crossprod(Z, weight * X))))
    } else NULL
    if(is.null(out) || length(out$eta) != n) return(NULL)
    blocks = split(seq_len(n), ceiling(seq_len(n) / 2000)) # less memory
    out$variance = unlist(lapply(blocks, function(i) as.vector(out$getVariance(Matrix::sparseMatrix(i = i, j = seq_along(i), x = 1, dims = c(n, length(i)))))), use.names = FALSE)
    if(!all(is.finite(out$variance))) stop("not finite, e.g. because the model did not converge")
    out
  }, error = function(e){
    message("DHARMa::testDispersion: the uncertainty of the model predictions could not be calculated (", conditionMessage(e), "). The test uses an approximation instead, see ?testDispersion.")
    NULL
  })
  if(is.null(out)) return(NULL)
  eta = as.vector(out$eta)
  if(identical(simulationOutput$simulateREs, "user-specified")){ # simulations that are not conditional on the REs follow the fitted values instead of the predictions
    response = as.vector(if(inherits(object, "glmmTMB")) predict(object, type = "response") else getMean(eta))
    coefs = coef(lm(rowMeans(simulationOutput$simulatedResponse) ~ 0 + simulationOutput$fittedPredictedResponse + I(getTrials(object) * response)))
    if(isTRUE(coefs[2] < coefs[1])) return(NULL)
  }
  out$link = fam$link
  out$variance = pmax(out$variance, 0) # can be negative for models that did not converge
  # mean and variance of the mean for normally distributed eta
  z = seq(-8, 8, length.out = 65)
  density = dnorm(z) / sum(dnorm(z))
  means = vapply(z, function(z) as.vector(getMean(eta + z * sqrt(out$variance))), numeric(n))
  out$relativeVariance = pmax(as.vector(means^2 %*% density) / as.vector(means %*% density)^2 - 1, 0) # rounding errors
  # inverse links: infinite at eta = 0, therefore only the linear approximation
  if(fam$link %in% c("inverse", "1/mu^2")) out$relativeVariance = out$variance / eta^2 / (if(fam$link == "inverse") 1 else 4)
  out
}

#' @rdname getResiduals
#' @export
getResiduals.default <- function (object, ...){
  residuals(object, type = "response", ...)
}

#' @rdname getPearsonResiduals
#' @export
getPearsonResiduals.default <- function(object, ...) {
  tryCatch(
    residuals(object, type = "pearson", ...),
    error = function(e) {
      stop("DHARMa: the requested test requires Pearson residuals, but your model does not implement these. Error message: ", e$message)
    }
  )
}


#' @rdname getFamily
#' @export
getFamily.default <- function (object,...){
  family(object)
}

# fixes #676 (getData() calls the generic of nlme if lme4, mgcv or nlme are attached after DHARMa); no default method and no
# classes with methods in nlme or lme4, so that results of nlme::getData() for other models do not change. lm includes glm and gam, inla includes bru.
#' @rdname getData
#' @rawNamespace S3method(nlme::getData, lm, getData.default)
#' S3method(nlme::getData, glmmTMB, getData.default)
#' S3method(nlme::getData, MixMod, getData.default)
#' S3method(nlme::getData, phylolm, getData.default)
#' S3method(nlme::getData, phyloglm, getData.default)
#' S3method(nlme::getData, mmrm, getData.default)
#' S3method(nlme::getData, HLfit, getData.HLfit)
#' S3method(nlme::getData, brmsfit, getData.brmsfit)
#' S3method(nlme::getData, inla, getData.inla)
#' @export
getData.default <- function (object,...){
  getCallArg(object, "data", "DHARMa::getData: cannot locate the original data of the fitted model, probably because you are fitting your model inside a function or without a data argument.")
}

# Evaluates an argument of the model call in the environment of the formula, else in the calling frames (#478: models fitted inside a function)
getCallArg <- function(object, arg, msg, check = function(x) TRUE){
  for (e in c(list(environment(formula(object))), rev(sys.frames()))) {
    out = tryCatch(eval(getCall(object)[[arg]], envir = e), error = function(e) NULL)
    if (!is.null(out) && !is.function(out) && check(out)) return(out) # fixes #621 (e.g. utils::data for models fitted inside a function)
  }
  stop(msg)
}

#' @rdname getPredictorNames
#' @export
getPredictorNames.default <- function (object,...){
  colnames(model.frame(object))[-1]
}


######### LM #############

#' @rdname getRefit
#' @export
getRefit.lm <- function(object, newresp, ...){
  refitData = getRefitData(object, newresp)
  object$call$subset = refitData$subset # rows of the fit, in their order (#599, #636)
  object$call$model = NULL # #612 (with model = FALSE, model.frame() of the refit cannot find refitData)
  if(isTRUE(object$AR1.rho != 0)) object$call$rho = object$AR1.rho # #671 (rho given as a variable that was changed or is not found)
  update(object, formula. = refitData$formula, data = refitData$data, ...)
}

# fixes #351 (variables in offsets) and #571 (transformed and cbind() responses, models without data)
#' Data and formula for refitting a model to a new response
#'
#' Internal helper for [getRefit]. Returns a list with all rows of the model data (see [getModelData]), with the new response in column `.DHARMa_response` (NA in rows not used in the fit), the formula with this column as response, and `subset`, the positions of the rows used in the fit in the order of the residuals (NULL if these are all rows in their order). Refits with this subset compute terms such as poly() or scale() on the same rows as the fit and return the residuals in the same order.
#'
#' @param object a fitted model.
#' @param newresp the new response.
#' @keywords internal
getRefitData <- function(object, newresp){
  mf = getModelFrame(object)
  if(NROW(newresp) != nrow(mf)) stop("DHARMa: the new response must have one value per observation used in the fit (", nrow(mf), "), in the order of the residuals.", call. = FALSE)
  rows = rownames(mf)
  f = formula(object)
  newData = getModelData(object, allRows = TRUE) # fixes #636 (terms computed on the rows of the fit only)
  if(is.null(newData)){ # models without data
    s = getCall(object)$subset
    newData = mf
    # fixes #601 (rows removed: the model frame lacks e.g. z of log(z), which has more rows): only the response; all other
    # variables are taken from the environment of the formula, as in the fit. Rows of the fit as in model.frame(): subset, then na.action
    if(!is.null(s) || !is.null(attr(mf, "na.action"))){
      pos = seq_len(n <- NROW(eval(f[[2]], environment(f))))
      if(!is.null(s)) pos = pos[eval(s, environment(f))]
      if(!is.null(naa <- attr(mf, "na.action"))) pos = pos[-naa]
      if(length(pos) != nrow(mf) || anyNA(pos) || anyDuplicated(pos)) stop("DHARMa: unable to find the rows used in the fit of this model fitted without data argument. Please fit the model with the data argument.", call. = FALSE)
      rows = as.character(pos)
      newData = data.frame(row.names = seq_len(n))
      tryCatch(checkRefitData(object, newData, rows, mf), error = function(e) stop(conditionMessage(e), if(!is.null(s)) ". For models fitted without data, a subset that selects other rows when evaluated again (e.g. sample()) also causes this: fit the model with the data argument.", call. = FALSE))
    }
  }
  # expand '.' while the original response is on the left-hand side, so that it is not included in '.'
  if("." %in% all.vars(f)) f = formula(terms(f, data = newData))
  f[[2]] = quote(.DHARMa_response)
  # Hack to make the factor binomial case work
  if(is.factor(newresp)) newresp = as.numeric(newresp) - 1
  i = match(rownames(newData), rows)
  newData$.DHARMa_response = if(is.matrix(newresp)) newresp[i, , drop = FALSE] else newresp[i]
  # the refit selects the rows of the fit by subset, in the order of the residuals; terms are computed on all rows (#636)
  sel = match(rows, rownames(newData))
  return(list(data = newData, formula = f, subset = if(!identical(sel, seq_len(nrow(newData)))) sel))
}

# fixes #611 (data changed after fitting): stops if the data lack rows or contain other values than the model frame.
# Each column is evaluated on the full data and then restricted to the rows used in the fit, as in model.frame()
checkRefitData <- function(object, data, rows, mf){
  msg = "DHARMa: the data found for the fitted model do not match the data used for fitting, probably because they were changed after fitting or the model was fitted inside a function. Refits and formula predictors need the original data: restore them or fit the model again."
  i = match(rows, rownames(data))
  if(anyNA(i)) stop(msg, " Rows used in the fit are missing.", call. = FALSE)
  # expressions of the model-frame columns, named as in model.frame.default()
  vars = tryCatch(as.list(attr(terms(mf), "variables"))[-1], error = function(e) list())
  names(vars) = vapply(vars, function(e) paste(deparse(e, width.cutoff = 500L, backtick = !is.symbol(e) && is.language(e)), collapse = " "), "")
  for(v in names(mf)[-1]){ # the response is replaced in the refit
    ex = if(startsWith(v, "(")) getCall(object)[[substr(v, 2, nchar(v) - 1)]] else vars[[v]]
    x = tryCatch(eval(ex, data, environment(formula(object))), error = function(e) NULL)
    if(is.null(x) || NROW(x) != nrow(data)) next # cannot be checked
    x = if(is.matrix(x)) x[i, , drop = FALSE] else x[i]
    if(!isTRUE(all.equal(as.vector(x), as.vector(mf[[v]])))) stop(msg, " Values differ for: ", v, call. = FALSE)
  }
}


######### GLM #############

#' @rdname getSimulations
#' @export
getSimulations.negbin<- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs)

  if(hasWeights(object)) warning(weightsWarning)
  getSimulations.default(object = object, nsim = nsim, type = type, ...)
}


######## MGCV ############

checkGamOffset <- function(object){
  if(is.list(formula(object)) && "(offset)" %in% names(model.frame(object))) stop("DHARMa: for gam models with several linear predictors (a list of formulae), mgcv ignores offsets supplied via the offset argument. Please specify the offset in the formula instead, e.g. list(y ~ s(x) + offset(log(a)), ~ 1).")
  # fixes #572 (non-discrete bam drops offset = from fitted values)
  if(inherits(object, "bam") && !is.null(off <- model.frame(object)[["(offset)"]]) && any(off != 0)){
    eta = predict(object, type = "link")
    if(!isTRUE(all.equal(unname(object$linear.predictors - eta[!is.na(eta)]), unname(off)))) stop("DHARMa: the fitted values of this bam model do not include the offset supplied via the offset argument (a problem in mgcv). Please specify the offset in the formula instead, e.g. y ~ s(x) + offset(log(a)).")
  }
}

#' @rdname getFitted
#' @export
getFitted.gam <- function(object, ...){
  checkGamOffset(object)
  # unconditional predictions, excluding random effects and factor smooth interactions (fixes issue #544)
  isRE = sapply(object$smooth, function(x) any(class(x) %in% c("random.effect", "fs.interaction")))
  if(any(isRE)) excludeREs = sapply(object$smooth[isRE], `[[`, "label") else excludeREs =  NULL
  fam = object$family
  if(is.matrix(object$linear.predictors)){
    out = predict(object, type = "response", exclude = excludeREs, ...)
    # fixes #600 (one column per linear predictor, e.g. gaulss)
    if(is.matrix(out)) out = out[, 1]
  } else {
    # fixes #572 (keep offsets passed via offset =)
    eta = napredict(object$na.action, object$linear.predictors)
    if(any(isRE)) eta = eta - rowSums(predict(object, type = "terms", terms = excludeREs))
    out = fam$linkinv(eta)
    # ziP: expected response
    if(startsWith(fam$family, "Zero inflated Poisson")) out[!is.na(eta)] = fam$predict(fam, eta = matrix(eta[!is.na(eta)]))[[1]]
  }
  names(out) = as.character(1:length(out))
  out
}

# Check that this works
# plot(fitted(fittedModelGAM), predict(fittedModelGAM, type = "response"))




#' @rdname getPearsonResiduals
#' @export

# This needed to be adopted because for some reason, mgcv uses the argument "scaled.pearson" for what most packages define as "pearson". See comments in ?residuals.gam.
getPearsonResiduals.gam <- function(object, ...) {
  tryCatch(
    residuals(object, type = "scaled.pearson", ...),
    error = function(e) {
      stop("DHARMa: the requested test requires Pearson residuals, but your model does not implement these. Error message: ", e$message)
    }
  )
}


# Get Simulations of gam object

#' @rdname getSimulations
#' @param mgcViz whether simulations should be created with mgcViz (if mgcViz is available). Not used for Gaussian `bam(rho = )` models with identity link, whose AR1 errors are simulated by DHARMa. Without mgcViz, only families that can be simulated by the stats package (e.g. gaussian, poisson, binomial, Gamma) are supported.
#' @export
getSimulations.gam <- function(object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), mgcViz = TRUE, ...){

  type <- match.arg(type)
  simulateREs = match.arg(simulateREs)

  if(simulateREs == "unconditional") warning("DHARMa: Unconditional simulations are not available for gam. Note that simulations from your model will be conditional on the fitted random effects.")

  checkBinomialMatrixWeights(object)
  if(hasWeights(object) && object$family$family != "gaussian") warning(weightsWarning) # #672: Gaussian simulations use the weights

  checkGamOffset(object)
  # #664: for other models, rho is a GEE approximation without a model to simulate from
  if(isTRUE(object$AR1.rho != 0) && !hasAR1Errors(object)) message("DHARMa: the AR1 errors of bam(..., rho = ) are only simulated for Gaussian models with identity link. Residuals will therefore show the autocorrelation that rho describes, and autocorrelation tests will reject correct models (see https://github.com/florianhartig/DHARMa/issues/671).")
  # fixes #600 (getRefitData() would replace the second formula instead of the response)
  if(type == "refit" && is.list(formula(object))) stop("DHARMa: refit = TRUE is not supported for gam models with several linear predictors (a list of formulae).")

  # raw simulations: n x nsim matrix, binomial responses as proportions (#580)
  if(hasAR1Errors(object)){
    out = simulateGamAR1(object, nsim = nsim)
  } else if(isTRUE(mgcViz) && requireNamespace("mgcViz", quietly = TRUE)){
    out = as.matrix(mgcViz::simulate.gam(object, nsim = nsim , ...))
  } else {
    if(isTRUE(mgcViz)) message("It seems you don't have mgcViz installed on this computer. When using DHARMa with mgcv objects, it is highly recommended to also install mgcViz, which will extend the ability of DHARMa to simulate from various gam objects. Without mgcViz, simulations will fail in various situations. See vignette(\"DHARMaSupportedPackages\", package = \"DHARMa\") for details!")
    out = simulateGamStats(object, nsim = nsim, ...)
  }

  trials = getTrials(object)
  if (type == "normal"){
    # k/n binomial: number of successes (#590)
    out = out * trials
    if(!identical(trials, 1)) out = roundCounts(out)
  } else {
    out = cbindRefitResponse(as.data.frame(out), object, trials)
  }
  return(out)
}

# TRUE for bam(rho = ) models with AR1 errors, i.e. Gaussian with identity link
hasAR1Errors <- function(object) inherits(object, "bam") && isTRUE(object$AR1.rho != 0) && object$family$family == "gaussian" && object$family$link == "identity"

# models whose errors are correlated and always simulated with this correlation (no random effects involved, #358, #671)
hasCorrelatedErrors <- function(object) inherits(object, "mmrm") || hasAR1Errors(object)

# number of the AR1 series of each observation of a bam(rho = ) model; a new series starts at each TRUE of AR.start
getAR1Series <- function(object){
  start = model.frame(object)[["(AR.start)"]]
  if(is.null(start)) rep(0, length(object$y)) else cumsum(start %in% TRUE)
}

# fixes #671: simulations with AR1 errors, marginal variance sig2 / weights
simulateGamAR1 <- function(object, nsim){
  n = length(object$y)
  rho = object$AR1.rho
  errors = matrix(rnorm(n * nsim, sd = sqrt(object$sig2)), n)
  for(i in which(duplicated(getAR1Series(object)))) errors[i, ] = rho * errors[i - 1, ] + sqrt(1 - rho^2) * errors[i, ]
  as.vector(object$fitted.values) + errors / sqrt(object$prior.weights)
}

# simulations of gam models with stats:::simulate.lm, on the scale of mgcViz::simulate.gam
simulateGamStats <- function(object, nsim, ...){
  fam = object$family
  # simulate.lm needs a glm object, and simulates only from families with a simulate function or gaussian
  if(!inherits(object, "glm") || (fam$family != "gaussian" && is.null(fam$simulate))) stop("DHARMa: simulations for gam models with family ", fam$family, " require the package mgcViz. Please install mgcViz and do not set mgcViz = FALSE.")
  # fixes #567 (mgcViz's simulate.gam would be dispatched)
  out = getS3method("simulate", "lm")(object, nsim = nsim, ...)
  # factor responses as 0/1, cbind() responses as proportions; vapply over columns, as the data frame can have 0 rows (#567)
  vapply(out, function(x) if(is.factor(x)) as.numeric(x) - 1 else if(is.matrix(x)) x[, 1] / rowSums(x) else as.numeric(x), numeric(NROW(out[[1]])))
}



######## lme4 ############

#' @rdname getRefit
#' @importFrom lme4 refit
#' @export
getRefit.merMod <- function(object, newresp, ...) {
  # assign na.action attribute to newresp, otherwise refit fails on models which had NAs in data
  attr(newresp, "na.action") = attr(model.frame(object), "na.action")
  refit(object, newresp, ...)
}

# optimizer that keeps the starting values, for refits with fixed parameters (#663)
noOptimizer <- function(par, fn, lower, upper, control = list(), ...){
  list(par = par, fval = fn(par), conv = 0, message = "DHARMa: parameters fixed at starting values")
}

#' @rdname getPartialRefit
#' @export
getPartialRefit.merMod <- function(object, newresp, ...) {
  refitData = getRefitData(object, newresp)
  object@call$subset = refitData$subset # as in getRefit.lm
  start = list(theta = lme4::getME(object, "theta"))
  # lmer profiles the fixed effects; glmer with nAGQ = 0 does not accept them as start values
  if(lme4::isLMM(object)) control = lme4::lmerControl(optimizer = noOptimizer, calc.derivs = FALSE)
  else {
    control = lme4::glmerControl(optimizer = noOptimizer, calc.derivs = FALSE)
    if(object@devcomp$dims[["nAGQ"]] > 0) start$fixef = lme4::fixef(object)
  }
  update(object, formula. = refitData$formula, data = refitData$data, start = start, control = control, ...)
}

# Workaround for lme4 2.1-0: conditional simulations read the random effects from the data. If rows were removed in the fit or the data
# changed after it, they can be assigned to the wrong rows (NAs, #134, lme4/lme4#1072) or fail (subset, #679, lme4/lme4#1065). Here, lme4
# simulates from the linear predictor stored in the model.
simulateMerMod <- function(object, ...){
  args = list(...)
  conditional = isTRUE(args$use.u) || ("re.form" %in% names(args) && is.null(args$re.form))
  if(!conditional || any(c("newdata", "newparams") %in% names(args))) return(simulate(object, ...))
  simulateFun = lme4::.simulateFun
  environment(simulateFun) = list2env(list(predict = function(object, ...) stats::predict(object, type = "link", na.action = stats::na.omit)),
                                      parent = environment(simulateFun))
  simulateFun(object, ...)
}

#' @rdname getSimulations
#' @export

getSimulations.merMod <- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  simulateREs <- match.arg(simulateREs)

  checkBinomialMatrixWeights(object)
  if(hasWeights(object)) warning(weightsWarning)

  if(simulateREs != "user-specified" & any(c("re.form", "use.u") %in% names(list(...)))) stop("DHARMa: If you want to specify certain random effects to condition on, you need to set simulateREs = \"user-specified\".") # use.u: #612

  out = NULL

  # user-specified (as before)
  if (simulateREs == "user-specified") {
    out = getSimulations.default(object = object, nsim = nsim, type = type, ...)
  }

  # conditional
  if (simulateREs == "conditional") {
    out = getSimulations.default(object = object, nsim = nsim, type = type, re.form = NULL, ...)
  }

  # unconditional
  if (simulateREs == "unconditional") {
    out = getSimulations.default(object = object, nsim = nsim, type = type, re.form = NA, ...)
  }

  return(out)
}


######## glmmTMB ######

#' @rdname getRefit
#' @export
getRefit.glmmTMB <- function(object, newresp, ...){
  refitData = getRefitData(object, newresp)
  # fixes #664: update() evaluated the call from within DHARMa, so e.g. a propto() matrix named C was taken to be stats::C.
  # New arguments are inserted as values, and the call is evaluated in the environment of the model formula.
  call = getCall(object)
  call$subset = refitData$subset # as in getRefit.lm
  call$formula = refitData$formula
  call$data = refitData$data
  extras = list(...)
  for(a in names(extras)) call[[a]] = extras[[a]]
  eval(call, environment(formula(object)))
}

#' @rdname getPartialRefit
#' @export
getPartialRefit.glmmTMB <- function(object, newresp, ...) {
  env = object$obj$env
  if(length(env$random) == 0) stop("DHARMa: refits with fixed parameters (testDispersion with type = \"partialRefit\") need a glmmTMB model with random effects; for other models, use the default test.", call. = FALSE) # glmmTMB crashes the R session when all parameters are fixed
  start = env$parList(object$fit$par, env$last.par.best)
  start = start[setdiff(names(start), unique(names(env$last.par)[env$random]))] # all parameters except the random effects
  start = start[lengths(start) > 0]
  getRefit.glmmTMB(object, newresp, start = start, map = lapply(start, function(p) factor(rep(NA, length(p)))), ...)
}


# glmmTMB simulates normal counts (and not proportions in any case, so the check for the other models is not needed), see #158
# note that if observation is factor - unlike lme4 and older, glmmTMB simulates nevertheless as numeric

#' @rdname getSimulations
#' @export
getSimulations.glmmTMB <- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs)

  checkBinomialMatrixWeights(object)
  if(hasWeights(object)) warning(weightsWarning)
  if("re.form" %in% names(list(...))) stop("DHARMa: re.form is not available for glmmTMB models. Use simulateREs = \"conditional\" or \"unconditional\" to choose which random effects are re-simulated, see ?simulateResiduals.") # #612

  out = NULL

  if(utils::packageVersion("glmmTMB") < "1.1.11") stop("DHARMa: simulations of glmmTMB models require glmmTMB >= 1.1.11; please update glmmTMB.") # versions before 1.1.10 ignore simCode, 1.1.10 has no subset argument for refits

  # REs of the conditional and zero-inflation model; glmmTMB::set_simcodes() changes only the first (#700)
  # REs of dispformula (termsdisp) are always re-simulated: keeping them causes false overdispersion for many groups, in particular small ones
  env = object$obj$env
  originalTerms = env$data[c("terms", "termszi")]
  setTerms <- function(terms){
    env$data[names(terms)] = terms
    if(!is.null(env$rtmb_data_env)) env$rtmb_data_env$d = env$data # copy used by the RTMB backend
  }
  # simCode: 1 = keep fitted REs, 2 = re-simulate
  setSimcodes <- function(simCode) setTerms(lapply(originalTerms, lapply, function(x){ x$simCode = simCode; x }))
  on.exit(setTerms(originalTerms), add = TRUE) # fixes #538 (restore simcodes of model object)

  # user-specified (as before)
  if(simulateREs == "user-specified") {
    out = simulate(object, nsim = nsim, ...)
  }

  # conditional
  if(simulateREs == "conditional") {
    fallbackMessage <- function(structure) message("Conditional simulations are not yet implemented for glmmTMB models with ", structure, ". DHARMa will fall back to unconditional simulations for your model. Unconditional residuals contain the fitted correlation; to remove it (not for models with ziformula), use simulateResiduals(..., simulateREs = \"unconditional\", rotation = \"fitted\"), see ?getResponseCovariance.")
    # even with simCode "fix" and without an error, propto terms are re-simulated (#664), and rr terms are simulated without their loadings (#700)
    # equalto terms are also re-simulated; this is kept, because they usually describe a known sampling error (meta-analysis)
    blockNames = lapply(unlist(originalTerms, recursive = FALSE), function(x) names(x$blockCode))
    if(any(c("propto", "rr") %in% blockNames)) {
      fallbackMessage("propto() or rr() terms")
    } else out = tryCatch(
      {
        setSimcodes(1)
        simulate(object, nsim = nsim, ...)
      },
      error = function(e){
        fallbackMessage("smooth terms or certain (spatial) covariance structures")
        NULL
      }
    )
  }
  fallback = simulateREs == "conditional" && is.null(out)

  # unconditional
  if(simulateREs == "unconditional" || fallback) {
    setSimcodes(2)
    out = simulate(object, nsim = nsim, ...)
  }

  if (type == "normal"){
    if (is.matrix(out[[1]])){
      # this is for the k/n binomial case
      out = as.matrix(out)[,seq(1, (2*nsim), by = 2)]
    }
    if(!is.matrix(out)) out = data.matrix(out)
  }else{

    # check for weights in k/n case
    if(isBinomialFamily(object)){
      if("(weights)" %in% colnames(model.frame(object)) && !is.matrix(model.frame(object)[[1]])){
        w = model.frame(object)
        w = w$`(weights)`
        # fixes #571 (both columns of the 2-column matrices were kept)
        out = as.data.frame(lapply(out, function(x) as.matrix(x)[, 1] / w))
      }
      else if(is.matrix(out[[1]]) & !is.matrix(model.frame(object)[[1]])){
        out = as.data.frame(as.matrix(out)[,seq(1, (2*nsim), by = 2)])
      }
    }
  }

  if(fallback) attr(out, "simulateREs") = "unconditional" # used by simulateResiduals(): testDispersion() corrects only conditional simulations (#663)
  return(out)
}

#######  spaMM #########

#' @rdname getObservedResponse
#' @export
getObservedResponse.HLfit <- function(object, ...){
  out = spaMM::response(object, ...)

  nKcase = is.matrix(out)
  if(nKcase){
    if(!isBinomialFamily(object)) securityAssertion("nKcase - wrong family")
    if(! (ncol(out)==2)) securityAssertion("nKcase - wrong dimensions of response")
    out = out[,1]
  }

  if(!is.numeric(out)) out = as.numeric(out)

  return(out)

}

#' @rdname getSimulations
#' @export
getSimulations.HLfit <- function(object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs)

  if(simulateREs != "user-specified" & "re.form" %in% names(list(...))) stop("DHARMa: If you want to specify certain random effects to condition on, you need to set simulateREs = \"user-specified\".")

  # user-specified (as before)
  if(simulateREs == "user-specified"){
    re.form = list(...)$re.form
    if(inherits(re.form, "formula") && length(all.vars(re.form)) > 0) warning("DHARMa: for spaMM models with several random effects, a formula in re.form gives misleading residuals, because fitted and re-simulated random effects are added. Please use simulateREs = \"conditional\" or \"unconditional\".")
    capture.output({out = simulate(object, nsim = nsim, ...)})
  }

  # conditional
  if(simulateREs == "conditional"){
    capture.output({out = simulate(object, nsim = nsim, re.form = NULL, ...)})
  }

  # unconditional
  if(simulateREs == "unconditional"){
    capture.output({out = simulate(object, nsim = nsim, re.form = NA, ...)})
  }

  if(type == "normal"){
    if(!is.matrix(out)) out = data.matrix(out)
  }else{
    out = as.data.frame(out)
  }
  return(out)
}

#' @rdname getRefit
#' @export
getRefit.HLfit <- function(object, newresp, ...) {
  # fitmv (list of formulas), plain and cbind() responses: update_resp(); it fails for transformed responses such as log(y + 1), refitted as for lm
  if(inherits(object, "fitmv") || is.name(formula(object)[[2]]) || identical(formula(object)[[2]][[1]], quote(cbind))) {
    spaMM::update_resp(object, newresp, evaluate = TRUE, ...)
  } else getRefit.lm(object, newresp, ...)
}

#' @rdname getPartialRefit
#' @export
getPartialRefit.HLfit <- function(object, newresp, ...) {
  if(inherits(object, "fitmv") || !identical(object$how$fnname, "fitme")) stop("DHARMa: refits with fixed parameters (testDispersion with type = \"partialRefit\") are only available for spaMM models fitted with fitme().", call. = FALSE)
  # spaMM ignores COMP_nu in fixed; with nu fixed via the family, the test was still biased in a check (#663)
  if(object$family$family == "COMPoisson") stop("DHARMa: refits with fixed parameters (testDispersion with type = \"partialRefit\") are not available for spaMM COMPoisson models.", call. = FALSE)
  if(!is.matrix(newresp)) newresp = cbindRefitResponse(list(newresp), object)[[1]] # #663 (simulations for cbind() responses are numbers of successes, as needed by update_resp() in getRefit())
  fitted = spaMM::get_fittedPars(object) # variance, correlation and family parameters (e.g. NB_shape), and fixed effects in etaFix
  getRefit.lm(object, newresp, fixed = fitted[names(fitted) != "etaFix"], etaFix = list(beta = spaMM::fixef(object)), ...)
}

#' @rdname getData
#' @export
getData.HLfit <- function (object, ...){
  object$data # stored data (rows with NAs removed); evaluating the data argument again fails for models fitted inside a function (#621)
}

#' @rdname getFitted
#' @export
getFitted.HLfit <- function (object,...){
  predict(object, type = "response", re.form = ~0)[,1L]
}

####### GLMMadaptive #########

### getObservedResponse - seems getObservedResponse.default is working

#' @rdname getSimulations
#' @export
getSimulations.MixMod <- function(object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  if ("weights" %in% names(object)) warning(weightsWarning)

  if("re.form" %in% names(list(...))) warning("DHARMa: re.form is not available for GLMMadaptive mixed models. If you wish to switch to unconditional simulations, please use simulateREs = \"unconditional\".")

  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs)

  out = NULL

  # user-specified (as before)
  if (simulateREs == "user-specified"){
    out = simulate(object, nsim = nsim , ...)
  }

  # conditional
  if (simulateREs == "conditional"){
    out = simulate(object, nsim = nsim , type = "subject_specific", new_RE = FALSE, ...)
  }

  # unconditional
  if (simulateREs == "unconditional"){
    out = simulate(object, nsim = nsim , type = "subject_specific", new_RE = TRUE, ...)
  }


  if(type == "normal"){
    if(!is.matrix(out)) out = data.matrix(out)
  }else{
    out = cbindRefitResponse(as.data.frame(out), object)
  }
  return(out)
}

#' @rdname getFixedEffects
#' @export
getFixedEffects.MixMod <- function(object, ...){
  out <- fixef(object, sub_model = "main")
  return(out)
}

#' @rdname getRefit
#' @export
getRefit.MixMod <- function(object, newresp, ...) {
  refitData = getRefitData(object, newresp)
  update(object, fixed = refitData$formula, data = refitData$data, ...)
}

#' @rdname getFitted
#' @export
getFitted.MixMod <- function (object,...){
  fitted(object, type = "mean_subject")
}

#' @rdname getResiduals
#' @export
getResiduals.MixMod <- function (object,...){
  # fixes #655 (k/n models: residuals() returns an n x 2 matrix for cbind() responses; DHARMa needs proportions)
  trials = getTrials(object)
  if(!identical(trials, 1)) return(getObservedResponse(object) / trials - fitted(object, type = "subject_specific"))
  residuals(object, type = "subject_specific")
}


#' @rdname getPredictorNames
#' @export
getPredictorNames.MixMod <- function (object,...){
  c(colnames(model.frame(object))[-1], colnames(object$id))
}


####### phylolm  #########


#' @rdname getObservedResponse
#' @export
getObservedResponse.phylolm <- function (object, ...){
  out = object$y
  return(out)
}


#' @rdname getSimulations
#' @export
getSimulations.phylolm <- function(object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"),
                                    ...){
  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs)

  # fixes #478: draws as in the bootstrap of phylolm(), without its refits. For OU models on non-ultrametric trees, the
  # bootstrap extends the external edges (sometimes to negative lengths); simulations here use the tree of the fit.
  model = if(object$model %in% c("OUrandomRoot", "OUfixedRoot")) "OU" else object$model
  parameters = list(sigma2 = object$sigma2)
  if(!model %in% c("BM", "trend")) parameters[[switch(model, OU = "alpha", EB = "rate", model)]] = unname(object$optpar)
  out = object$fitted.values + phylolm::rTrait(n = nsim, phy = getPhylo(object), model = model, parameters = parameters)
  if(isTRUE(object$sigma2_error > 0)) out = out + stats::rnorm(nsim * length(object$y), sd = sqrt(object$sigma2_error))

  if(type == "normal"){
    if(!is.matrix(out)) out = data.matrix(out)
  }else{
    out = as.data.frame(out)
  }

  return(out)
}

#' @rdname getRefit
#' @export
getRefit.phylolm <- function(object, newresp, ...){
  refitData = getRefitData(object, newresp)
  updateFittedCall(object, formula = refitData$formula, data = refitData$data, ...)
}

# fixes #478 (models fitted inside a function): update() would evaluate the call outside that function. The arguments
# of the call (e.g. tree, covariance, data) are therefore located as in getData() and evaluated in a new environment.
updateFittedCall <- function(object, ...){
  call = getCall(object)
  args = list(...)
  vals = list()
  for(a in setdiff(names(call)[-1], c("", "formula", "data", names(args)))){
    if(is.language(call[[a]])) vals[[a]] = getCallArg(object, a, paste0("DHARMa: cannot locate the argument ", a, " of the fitted model, probably because you are fitting your model inside a function."), check = function(x) a != "phy" || inherits(x, "phylo"))
  }
  vals$formula = formula(object)
  if(!is.null(call$data)) vals$data = getModelData(object)
  vals[names(args)] = args
  env = new.env(parent = environment(formula(object)))
  environment(vals$formula) = env # also for later refits of the new model
  for(a in names(vals)){ # names that cannot clash with variables of the formula
    assign(paste0(".DHARMa_", a), vals[[a]], envir = env)
    call[[a]] = as.name(paste0(".DHARMa_", a))
  }
  eval(call, env)
}

# tree of a phylolm or phyloglm model as used in the fit (without tips without data, in pruningwise order)
getPhylo <- function(object){
  phy = getCallArg(object, "phy", "DHARMa: cannot locate the tree (argument phy) of the fitted model, probably because you are fitting your model inside a function.", check = function(x) inherits(x, "phylo"))
  tips = names(object$fitted.values)
  if(all(tips %in% phy$tip.label)){
    if(length(tips) < length(phy$tip.label)) phy = ape::drop.tip(phy, setdiff(phy$tip.label, tips))
    ok = identical(phy$tip.label, tips)
  } else ok = length(tips) == length(phy$tip.label) # data without names: same order as the tips
  if(!ok) stop("DHARMa: the tree found for the fitted model does not match the tree used for fitting, probably because it was changed after fitting. Restore it or fit the model again.")
  stats::reorder(phy, "pruningwise")
}



#' @rdname getFitted
#' @export
getFitted.phylolm  <- function (object,...){
  return(object$fitted.values)
}


#' @rdname getFamily
#' @export
getFamily.phylolm <- function (object,...){
  out = list()
  out$family = "gaussian"
  return(out)
}

####### phyloglm #########

#' @rdname getObservedResponse
#' @export
getObservedResponse.phyloglm <- function (object, ...){
  out = object$y
  return(out)
}


#' @rdname getSimulations
#' @export
getSimulations.phyloglm <- function(object, nsim = 1,
                                    simulateREs = c("conditional", "unconditional", "user-specified"),
                                    type = c("normal", "refit"), ...){
  type <- match.arg(type)
  if(object$method == "poisson_GEE") checkModel(object) # stops

  # fixes #478: draws as in the bootstrap of phyloglm(), without its refits, with the tips extended as in phyloglm()
  phy = getPhylo(object)
  n = length(phy$tip.label)
  dis = phylolm::pruningwise.distFromRoot(phy)[1:n]
  D = max(dis) - dis
  D = D - mean(D)
  external = phy$edge[, 2] <= n
  phy$edge.length[external] = phy$edge.length[external] + D[phy$edge[external, 2]]
  X = object$X
  beta = object$coefficients
  if(ncol(X) == 1 && any(X != 1)){ # y ~ x - 1, which rbinTrait() (and phyloglm's bootstrap) would treat as an intercept
    X = cbind(0, X)
    beta = c(0, beta)
  }
  out = phylolm::rbinTrait(n = nsim, phy = phy, beta = beta, alpha = object$alpha, X = if(ncol(X) == 1) NULL else X, model = "LogReg")

  if(type == "normal"){
    if(!is.matrix(out)) out = data.matrix(out)
  }else{
    out = as.data.frame(out)
  }

  return(out)
}


#' @rdname getRefit
#' @export
getRefit.phyloglm <- function(object, newresp, ...){
  getRefit.phylolm(object, newresp, ...)
}


#' @rdname getFitted
#' @export
getFitted.phyloglm  <- function (object,...){
  return(object$fitted.values)
}



#' @rdname getPredictorNames
#' @export
getPredictorNames.phyloglm <- function (object,...){
  all.vars(delete.response(terms(formula(object), data = getData(object)))) # data needed to expand y ~ .
}


#' @rdname getFamily
#' @export
getFamily.phyloglm <- function (object,...){
  out = list()
  # out$family = object$method
  out$family = "integer-valued" # all families of phyloglm are integer-valued
  return(out)
}



####### mmrm #########

# mmrm sorts the observations by subject and, except for spatial structures, by visit. All methods return this order,
# which is also the order of model.frame(), fitted() and residuals(), but not of predict() and simulate() (#358)

# observations, not subjects as in logLik() of mmrm
#' @exportS3Method stats::nobs
nobs.mmrm <- function(object, ...) nrow(model.frame(object))

#' @rdname getFamily
#' @export
getFamily.mmrm <- function(object, ...) gaussian()

#' @rdname getFitted
#' @export
getFitted.mmrm <- function(object, ...) as.vector(fitted(object))

# covariance of the errors per subject: list with the observations i of the subject and their covariance matrix V
getMmrmCovariances <- function(object){
  mf = model.frame(object)
  parts = object$formula_parts
  covs = mmrm::component(object, "varcor") # a list for models with one covariance matrix per group
  lapply(split(seq_len(nrow(mf)), mf[[parts$subject_var]], drop = TRUE), function(i){
    v = if(is.list(covs)) covs[[as.character(mf[i[1], parts$group_var])]] else covs
    if(parts$is_spatial){ # v contains the variance and the covariance at distance 1
      d = as.matrix(stats::dist(mf[i, parts$visit_var]))
      v = v[1, 1] * (v[1, 2] / v[1, 1])^(if(parts$cov_type == "sp_gau") d^2 else d)
    } else {
      visit = as.integer(mf[i, parts$visit_var])
      v = v[visit, visit, drop = FALSE]
    }
    list(i = i, V = v / sqrt(outer(object$weights[i], object$weights[i])))
  })
}

#' @rdname getSimulations
#' @export
getSimulations.mmrm <- function(object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){
  type <- match.arg(type)
  simulateREs <- match.arg(simulateREs) # no effect
  # #358: simulate.mmrm() returns observed responses unchanged and ignores the weights. If openpharma/mmrm#597 is fixed, check if it can be used here (with the response set to NA in newdata)
  out = matrix(getFitted(object), nobs(object), nsim)
  for(s in getMmrmCovariances(object)) out[s$i, ] = out[s$i, ] + t(chol(s$V)) %*% matrix(rnorm(length(s$i) * nsim), ncol = nsim)
  if(type == "refit") as.data.frame(out) else out
}

#' @rdname getRefit
#' @export
getRefit.mmrm <- function(object, newresp, ...){
  refitData = getRefitData(object, newresp) # the response is NA in rows not used in the fit (mmrm has no subset argument)
  w = rep(1, nrow(refitData$data))
  w[if(is.null(refitData$subset)) TRUE else refitData$subset] = object$weights
  # without the messages of mmrm, e.g. on dropped visit levels, which would be repeated for each refit
  suppressMessages(updateFittedCall(object, formula = refitData$formula, data = refitData$data, weights = w, ...))
}


####### brms #########


#' @rdname getRefit
#' @export
getRefit.brmsfit <- function(object, newresp, ...){
  newData = model.frame(object)
  newData[,1] = newresp
  update(object, newdata = newData, ...)
}


#' @rdname getFixedEffects
#' @export
#' @note For brms models, the mean is used as the measure of central tendency for the fixed effects as in brms::fixef.
getFixedEffects.brmsfit <- function(object, ...){
    out = fixef(object)[,1]
  return(out)
}




#' @rdname getSimulations
#' @export

getSimulations.brmsfit <- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){

  simulateREs <- match.arg(simulateREs)
  type <- match.arg(type)
  if(!is.null(brms::brmsterms(object$formula)$adforms$weights)) warning(weightsWarning) # fixes #638 (posterior_predict() ignores weights)
  if(any(c("draw_ids", "ndraws") %in% names(list(...)))) stop("DHARMa: for brms models, DHARMa chooses the posterior draws itself (one per simulation, set by n); draw_ids and ndraws cannot be passed.")

  if(type == "refit" && !is.null(brms::brmsterms(object$formula)$adforms$cens)) stop("DHARMa: refit = TRUE is not supported for brms models with censored responses (cens()), because the simulations are not censored.")

  out = NULL

  # fixes #591 (posterior_predict stops if nsim > ndraws): reuse draws
  nDraws = brms::ndraws(object)
  if(nsim > nDraws) message("DHARMa: n = ", nsim, " exceeds the number of posterior draws (", nDraws, "), draws are reused.")
  draws = sample(nDraws, nsim, replace = nsim > nDraws)

  # user-specified (as before)
  if (simulateREs == "user-specified") {
    out = t(brms::posterior_predict(object = object, draw_ids = draws, ...))
  }

  # conditional
  if (simulateREs == "conditional") {
    out = t(brms::posterior_predict(object = object, re_formula = NULL, draw_ids = draws, ...))
  }

  # unconditional
  if (simulateREs == "unconditional") {
    # fixes #574 (re_formula = NA sets the REs to zero): new levels for all groups, brms draws their REs
    re = object$ranef
    if(any(re$gtype == "mm" | nzchar(re$cov) | nzchar(re$by) | re$dist != "gaussian")) stop("DHARMa: unconditional simulations are not available for brms models with mm(), gr(..., cov = ), gr(..., by = ) or non-gaussian random effects. Use simulateREs = \"conditional\".")
    msg = "DHARMa: unconditional simulations are not available for brms models in which a grouping variable is also used outside the random effects. Use simulateREs = \"conditional\"."
    # per group, rename the grouping variables that are not used outside the random effects (e.g. block in treat + (1|block/treat))
    fixedVars = unlist(lapply(c(object$formula$formula, object$formula$pforms), function(f) {
      labels = attr(terms(f), "term.labels")
      all.vars(reformulate(c("0", labels[!grepl("|", labels, fixed = TRUE)])))
    }))
    newVars = lapply(strsplit(unique(re$group), ":"), setdiff, fixedVars)
    if(any(lengths(newVars) == 0)) stop(msg)
    newData = object$data
    for(v in unique(unlist(newVars))) newData[[v]] = paste0("DHARMa_new_", newData[[v]])
    # safety net: the new levels may only change the RE indices (J_1, J_2, ...)
    standataNoJ = function(d) {
      s = tryCatch(brms::standata(object, newdata = d, allow_new_levels = TRUE), error = function(e) stop(msg))
      unclass(s)[!grepl("^J_[0-9]", names(s))]
    }
    if(!isTRUE(all.equal(standataNoJ(object$data), standataNoJ(newData), check.attributes = FALSE))) stop(msg)
    out = t(brms::posterior_predict(object, newdata = newData, allow_new_levels = TRUE, sample_new_levels = "gaussian", draw_ids = draws, ...))
  }

  if(type == "normal"){
    if(!is.matrix(out)) out = data.matrix(out)
  }else{
    out = as.data.frame(out)
  }
  return(out)

}


# fixes #687 (posterior_predict() returns uncensored simulations): replaces each censored observation by a
# simulation from its censoring region, conditional on the fitted REs, so that observations and simulations
# are comparable. All values come from one posterior draw and are independent of the simulations of the
# residuals. See Code/DHARMaIssues/687.md
imputeCensored <- function(object, observed){
  if(is.null(brms::brmsterms(object$formula)$adforms$cens)) return(observed)
  s = suppressMessages(brms::standata(object))
  cens = as.vector(s$cens) # -1 = left, 0 = none, 1 = right, 2 = interval
  if(all(cens == 0)) return(observed)
  # as in the brms likelihood (also for discrete responses): lower < Y <= upper
  lower = ifelse(cens == -1, -Inf, observed)
  upper = ifelse(cens == 1, Inf, observed)
  if(any(cens == 2)) upper[cens == 2] = as.vector(s$rcens)[cens == 2]
  draw = sample(brms::ndraws(object), 1)
  sim = brms::posterior_predict(object, re_formula = NULL, draw_ids = rep(draw, 1000))
  message("DHARMa: ", sum(cens != 0), " of ", length(cens), " observations are censored and were replaced by simulations from their censoring region, see section \"Supported model classes\" in ?simulateResiduals.")
  imputeFromRegion(observed, sim, lower, upper, which(cens != 0))
}

# replaces observed[rows] by the first simulation (rows of sim) in (lower, upper], or by its bound if there is none
imputeFromRegion <- function(observed, sim, lower, upper, rows){
  step = as.numeric(isIntegerValued(sim)) # integers: the region starts at lower + 1
  for(i in rows){
    x = sim[which(sim[, i] > lower[i] & sim[, i] <= upper[i]), i]
    observed[i] = if(length(x) > 0) x[1] else if(is.finite(lower[i])) lower[i] + step else upper[i]
  }
  observed
}


#' @rdname getFitted
#' @export
getFitted.brmsfit  <- function (object,...){
  out = apply(t(brms::posterior_epred(object, re_formula = NA, ...)), 1, median)

  # for k/n models, posterior_epred does not predict proportions
  # divide predictions by number of trials
  if(object$family$family == "binomial" && suppressMessages(any(brms::standata(object)$trials > 1))) {
    out = out/suppressMessages(brms::standata(object)$trials)
  }

  return(out)
}

#' @rdname getFittedResponse
#' @export
getFittedResponse.brmsfit  <- function (object,...){
  # posterior_epred predicts on the scale of the observed response, i.e. the expected number of successes for k/n binomial models (see getFitted.brmsfit)
  apply(t(brms::posterior_epred(object, re_formula = NA, ...)), 1, median)
}



#' @rdname getResiduals
#' @export
getResiduals.brmsfit <- function (object,...){
  residuals(object, type = "ordinary", ...)[,1]
}

#' @rdname getPearsonResiduals
#' @export
getPearsonResiduals.brmsfit <- function (object, ...){
   stop("DHARMa: Pearson residuals are not supported for brms models.")
}


#' @rdname getData
#' @export
getData.brmsfit <- function (object, ...){
  out = eval(str2lang(attr(object$data, "data_name", TRUE)), envir = environment(formula(object$formula)))
  if(is.function(out)) stop("DHARMa::getData: cannot locate the original data of the fitted model, probably because you are fitting your model inside a function.") # fixes #621 (e.g. utils::data)
  out
}

#' @rdname getPredictorNames
#' @export
getPredictorNames.brmsfit <- function (object,...){
  # drop response variables (#542, #573)
  modelFrame = model.frame(object)
  responseName = names(modelFrame)[attr(attr(modelFrame, "terms"), "response")]
  rhsVars = unlist(lapply(c(list(object$formula$formula), object$formula$pforms), function(f) all.vars(f[[3]])))
  lhsVars = setdiff(all.vars(object$formula$formula[[2]]), rhsVars)
  predictorNames = colnames(modelFrame)
  predictorNames = predictorNames[!predictorNames %in% c(responseName, lhsVars)]
  return(predictorNames)
}



####### INLA and inlabru #########

# #341: INLA has no simulate() method. Observation noise per likelihood, in INLA's parametrisation
# (inla.doc(<family>); checked by parameter recovery in Code/DHARMaIssues/341_inlaImplementation.md).
# mu = inverse link of the predictor, h = likelihood hyperparameter of the posterior draw, selected
# by its name in inla.posterior.sample() (hyper)
inlaFamilies = list(
  poisson = list(hyper = NULL, sim = function(n, mu, h, E, Ntrials, scale) stats::rpois(n, E * mu)),
  binomial = list(hyper = NULL, sim = function(n, mu, h, E, Ntrials, scale) stats::rbinom(n, Ntrials, mu)),
  nbinomial = list(hyper = "size for the nbinomial observations (1/overdispersion)", sim = function(n, mu, h, E, Ntrials, scale) stats::rnbinom(n, mu = E * mu, size = h)),
  gaussian = list(hyper = "Precision for the Gaussian observations", sim = function(n, mu, h, E, Ntrials, scale) stats::rnorm(n, mu, 1 / sqrt(h * scale))),
  zeroinflatedpoisson1 = list(hyper = "zero-probability parameter for zero-inflated poisson_1", sim = function(n, mu, h, E, Ntrials, scale) stats::rpois(n, E * mu) * stats::rbinom(n, 1, 1 - h)),
  gamma = list(hyper = "Precision-parameter for the Gamma observations", sim = function(n, mu, h, E, Ntrials, scale) stats::rgamma(n, shape = h * scale, rate = h * scale / mu)),
  beta = list(hyper = "precision parameter for the beta observations", sim = function(n, mu, h, E, Ntrials, scale) stats::rbeta(n, mu * h * scale, (1 - mu) * h * scale))
)

# random-effect models (labels of fit$model.random) set to 0 for the population-level prediction, and
# smooth effects of covariates kept at their posterior mean (as smooth terms of gam models)
inlaZeroModels = c("IID model", "AR1 model", "AR(p) model", "Ornstein-Uhlenbeck model", "Besags ICAR model", "Proper version of Besags ICAR model", "BYM2 model", "SPDE2 model")
inlaKeepModels = c("RW1 model", "RW2 model")

# all information DHARMa needs from an inla or bru fit; stops for everything that is not supported
getInlaInfo <- function(object){
  if(!requireNamespace("INLA", quietly = TRUE)) stop("DHARMa: package INLA is needed for INLA and inlabru models.")
  args = object$.args
  cf = object$misc$configs
  if(is.null(cf)) stop("DHARMa: INLA models must be fitted with control.compute = list(config = TRUE), so that posterior samples can be drawn.")
  if(is.null(cf$A)) stop("DHARMa: only INLA models fitted with inla.mode = \"compact\" (the default) are supported.")
  family = args$family
  if(length(family) != 1) stop("DHARMa: INLA and inlabru models with several likelihoods are not supported.")
  if(is.null(inlaFamilies[[family]])) stop("DHARMa: the INLA likelihood ", family, " is not supported. Supported are ", paste(names(inlaFamilies), collapse = ", "), ".")
  if(isTRUE(args$control.family[[1]]$variant > 0)) stop("DHARMa: only variant 0 of INLA likelihoods is supported.")
  if(isTRUE(args$control.family[[1]]$beta.censor.value > 0)) stop("DHARMa: INLA beta models with beta.censor.value are not supported.")
  link = object$misc$linkfunctions$names
  if(length(link) != 1 || !link %in% c("log", "logit", "probit", "cloglog", "identity")) stop("DHARMa: the link of this INLA model is not supported. Supported are log, logit, probit, cloglog and identity.")
  if(inherits(object, "bru")){
    obs = inlabru::as_bru_obs_list(object)
    if(length(obs) != 1 || !isTRUE(obs[[1]]$is_additive)) stop("DHARMa: only inlabru models with one observation model and an additive predictor are supported.")
  }
  data = args$data
  y = eval(args$formula[[2]], data, environment(args$formula))
  if(!is.numeric(y) || !is.null(dim(y))) stop("DHARMa: the response of this INLA model is not supported.")
  rows = which(!is.na(y)) # rows with NA response are predictions
  value = function(name){ # E, Ntrials, scale and weights: argument of inla(), or column of the inlabru data
    v = args[[name]]
    if(is.null(v)) v = data[[paste0("BRU.", name)]]
    if(is.null(v)) v = 1
    v = rep_len(v, length(y))[rows]
    if(anyNA(v)) stop("DHARMa: ", name, " of this INLA model contains NA values.")
    v
  }
  if(any(value("weights") != 1)) stop("DHARMa: INLA models with weights are not supported, because likelihood weights do not define a distribution to simulate from.")
  out = list(family = family, sim = inlaFamilies[[family]]$sim, hyper = inlaFamilies[[family]]$hyper,
             invlink = get(paste0("inla.link.inv", link), envir = asNamespace("INLA")), y = y[rows], rows = rows,
             E = value("E"), Ntrials = value("Ntrials"), scale = value("scale"),
             predTag = if(cf$mpred > 0) "APredictor" else "Predictor")
  # E only for Poisson-type families, Ntrials only for binomial, scale only for gaussian, gamma and beta
  usedBy = list(E = c("poisson", "nbinomial", "zeroinflatedpoisson1"), Ntrials = "binomial", scale = c("gaussian", "gamma", "beta"))
  for(name in names(usedBy)) if(!family %in% usedBy[[name]] && any(out[[name]] != 1)) stop("DHARMa: ", name, " is not supported for the INLA likelihood ", family, ".")
  if(any(out$Ntrials == 0)) stop("DHARMa: observations with Ntrials = 0 are not supported. Please remove them from your data and refit your model.") # as for glm and gam (#325)
  if(!all(out$hyper %in% rownames(object$summary.hyperpar))) stop("DHARMa: INLA models with fixed likelihood hyperparameters are not supported.")
  out
}

# linear predictor of the observed rows from a latent field (without the predictor rows), as INLA computes it
getInlaPredictor <- function(object, latent, rows){
  cf = object$misc$configs
  eta = as.vector(cf$A %*% latent) + cf$offsets[cf$mpred + seq_len(cf$npred)]
  if(cf$mpred > 0) eta = as.vector(cf$pA %*% eta) + cf$offsets[seq_len(cf$mpred)]
  eta[rows]
}

# positions of a latent component in the latent field without the predictor rows
getInlaComponent <- function(object, tag){
  cf = object$misc$configs
  i = match(tag, cf$contents$tag)
  cf$contents$start[i] - cf$npred - cf$mpred + seq_len(cf$contents$length[i]) - 1
}

#' @rdname getSimulations
#' @export
getSimulations.inla <- function (object, nsim = 1, simulateREs = c("conditional", "unconditional", "user-specified"), type = c("normal", "refit"), ...){
  simulateREs <- match.arg(simulateREs)
  type <- match.arg(type)
  if(simulateREs != "conditional") stop("DHARMa: for INLA and inlabru models, only conditional simulations (simulateREs = \"conditional\") are available.")
  if(type == "refit") stop("DHARMa: refits are not supported for INLA and inlabru models.")
  info = getInlaInfo(object)
  # one joint posterior draw per simulation; the seed is taken from DHARMa's random stream, because INLA's draws are only reproducible with set.seed() and seed
  draws = INLA::inla.posterior.sample(nsim, object, seed = sample.int(.Machine$integer.max, 1))
  predRows = paste0(info$predTag, ":", info$rows)
  latentRows = !grepl("^(A?Predictor):", rownames(draws[[1]]$latent))
  # safety net: the observed rows must be the predictor that INLA computes from the latent field
  if(!isTRUE(all.equal(draws[[1]]$latent[predRows, 1], getInlaPredictor(object, draws[[1]]$latent[latentRows, 1], info$rows), check.attributes = FALSE)))
    stop("DHARMa: the observations of this INLA model could not be matched to its linear predictor.")
  out = sapply(draws, function(d){
    h = d$hyperpar[info$hyper]
    info$sim(length(info$rows), info$invlink(d$latent[predRows, 1]), h, info$E, info$Ntrials, info$scale)
  })
  data.matrix(out)
}

#' @rdname getFitted
#' @export
#' @note For INLA and inlabru models, the fitted values are the population-level predictions: fixed effects at their posterior means, random effects (iid, ar1, ar, ou, besag, besagproper, bym2, spde) set to zero, smooth effects (rw1, rw2) at their posterior means; multiplied by the exposure E, if given; for zeroinflatedpoisson1, multiplied by one minus the posterior mean of the zero probability.
getFitted.inla <- function (object, ...){
  info = getInlaInfo(object)
  cf = object$misc$configs
  latent = numeric(ncol(cf$A))
  for(tag in object$names.fixed) latent[getInlaComponent(object, tag)] = object$summary.fixed[tag, "mean"]
  models = stats::setNames(object$model.random, names(object$summary.random))
  for(tag in names(models)){
    if(models[[tag]] %in% inlaKeepModels){
      idx = getInlaComponent(object, tag)
      if(length(idx) != nrow(object$summary.random[[tag]])) stop("DHARMa: the latent block of the INLA model component ", tag, " does not match its summary.")
      latent[idx] = object$summary.random[[tag]]$mean
    }
    else if(!models[[tag]] %in% inlaZeroModels) stop("DHARMa: the population-level prediction is not available for the INLA model component ", tag, " (", models[[tag]], ").")
  }
  out = info$invlink(getInlaPredictor(object, latent, info$rows)) * info$E
  if(info$family == "zeroinflatedpoisson1") out = out * (1 - object$summary.hyperpar[info$hyper, "mean"])
  out
}

#' @rdname getObservedResponse
#' @export
getObservedResponse.inla <- function (object, ...){
  getInlaInfo(object)$y
}

#' @rdname getFixedEffects
#' @export
getFixedEffects.inla <- function(object, ...){
  stats::setNames(object$summary.fixed[, "mean"], rownames(object$summary.fixed))
}

#' @rdname getResiduals
#' @export
getResiduals.inla <- function (object, ...){
  getObservedResponse(object) / getTrials(object) - getFitted(object)
}

#' @rdname getPearsonResiduals
#' @export
getPearsonResiduals.inla <- function (object, ...){
  stop("DHARMa: Pearson residuals are not supported for INLA and inlabru models.")
}

#' @rdname getRefit
#' @export
getRefit.inla <- function(object, newresp, ...){
  stop("DHARMa: refits are not supported for INLA and inlabru models.")
}

#' @rdname getFamily
#' @export
getFamily.inla <- function (object, ...){
  list(family = object$.args$family, link = object$misc$linkfunctions$names)
}

#' @rdname getData
#' @export
getData.inla <- function (object, ...){
  data = object$.args$data
  if(inherits(object, "bru")) data = inlabru::as_bru_obs_list(object)[[1]]$data
  if(!is.data.frame(data)) stop("DHARMa: the data of this INLA model are not a data.frame (e.g. data given as a list or with inla.stack()); please pass predictors to plotResiduals() and the tests directly.")
  data
}

#' @rdname getPredictorNames
#' @export
getPredictorNames.inla <- function (object, ...){
  intersect(all.vars(object$.args$formula[[3]]), names(getData(object)))
}

#' @exportS3Method stats::nobs
nobs.inla <- function(object, ...) sum(!is.na(eval(object$.args$formula[[2]], object$.args$data, environment(object$.args$formula))))
