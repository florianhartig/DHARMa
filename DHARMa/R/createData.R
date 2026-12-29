#' Simulate test data
#' @description This function creates synthetic datasets with various problems such as overdispersion, zero-inflation, etc.
#' @param sampleSize sample size of the dataset.
#' @param intercept intercept (linear scale).
#' @param fixedEffects vector of fixed effects (linear scale).
#' @param quadraticFixedEffects vector of quadratic fixed effects (linear scale).
#' @param numGroups number of groups for the random effect.
#' @param randomEffectVariance variance of the random effect (intercept).
#' @param overdispersion if this is a numeric value, it will be used as the sd of a random normal variate that is added to the linear predictor. Alternatively, a random function can be provided that takes as input the linear predictor.
#' @param family the family of the response: gaussian(), binomial(), poisson() or MASS::negative.binomial(theta).
#' @param scale standard deviation of the Gaussian distribution (only used for family = gaussian()).
#' @param cor weight (0-1) of a component shared by all predictors; 0 = independent predictors. The resulting correlation is cor^2 / ((1 - cor)^2 + cor^2).
#' @param roundPoissonVariance if set, the response is drawn as round(rnorm(mean = expected value, sd = roundPoissonVariance)) instead of from a Poisson distribution, i.e. with constant instead of mean-dependent variance (used to create heteroscedasticity relative to a Poisson model).
#' @param pZeroInflation probability to set any data point to zero.
#' @param binomialTrials number of trials for the binomial. Only active if family == binomial. For binomialTrials > 1, the response is returned as two columns, observedResponse1 (successes) and observedResponse0 (failures), instead of observedResponse.
#' @param temporalAutocorrelation strength of temporal autocorrelation.
#' @param spatialAutocorrelation strength of spatial autocorrelation.
#' @param factorResponse should the response be transformed to a factor (intended to be used for 0/1 data).
#' @param replicates number of datasets to create.
#' @param hasNA if TRUE, the first value of Environment1 is set to NA (for test purposes).
#' @return a data.frame with the columns ID, observedResponse (or observedResponse1 and observedResponse0, see binomialTrials), the predictors Environment1, Environment2, ..., group, time, the coordinates x and y, and expectedMean (the inverse link of the linear predictor, e.g. the success probability for binomial data); for replicates > 1, a list of such data.frames.
#' @seealso [simulateResiduals]
#' @export
#' @example /inst/examples/createDataHelp.R
createData <- function(sampleSize = 100, intercept = 0, fixedEffects = 1,
                       quadraticFixedEffects = NULL, numGroups = 10,
                       randomEffectVariance = 1, overdispersion = 0,
                       family = poisson(), scale = 1, cor = 0,
                       roundPoissonVariance = NULL,  pZeroInflation = 0,
                       binomialTrials = 1, temporalAutocorrelation = 0,
                       spatialAutocorrelation = 0, factorResponse = FALSE,
                       replicates = 1, hasNA = FALSE){

  if(sampleSize %% numGroups != 0) stop("DHARMa::createData: sampleSize (", sampleSize, ") must be a multiple of numGroups (", numGroups, ").") # #612
  nPredictors = length(fixedEffects)

  out = list()

  time = sample.int(sampleSize) #change to random order because of issue #436
  x = runif(sampleSize)
  y = runif(sampleSize)

  for (i in 1:replicates){

    ########################################################################
    # Create predictors

    predictors = matrix(runif(nPredictors*sampleSize, min = -1), ncol = nPredictors)

    if (cor != 0){
      predTemp <- runif(sampleSize, min = -1)
      predictors  = (1-cor) * predictors + cor * matrix(rep(predTemp, nPredictors), ncol = nPredictors)
    }

    colnames(predictors) = paste("Environment", 1:nPredictors, sep = "")

    ########################################################################
    # Create random effects

    group = rep(1:numGroups, each = sampleSize/numGroups)
    groupRandom = rnorm(numGroups, sd = sqrt(randomEffectVariance))

    ########################################################################
    # Creation of linear prediction

    linearResponse = intercept + predictors %*% fixedEffects + groupRandom[group]

    if(!is.null(quadraticFixedEffects)){
      linearResponse = linearResponse + predictors^2 %*% quadraticFixedEffects
    }

    ########################################################################
    # Overdispersion on linear predictor


    if(is.numeric(overdispersion)) linearResponse = linearResponse + rnorm(sampleSize, sd = overdispersion)
    if(is.function(overdispersion)) linearResponse = linearResponse + overdispersion(linearResponse)


    ########################################################################
    # Autocorrelation

    if(!(temporalAutocorrelation == 0)){
      distMat <- as.matrix(dist(time))

      invDistMat <- 1/distMat * 5000
      diag(invDistMat) <- 0
      invDistMat = sfsmisc::posdefify(invDistMat)

      temporalError <- MASS::mvrnorm(n = 1, mu = rep(0,sampleSize), Sigma = invDistMat)

      linearResponse = linearResponse + temporalAutocorrelation * temporalError
    }


    if(!(spatialAutocorrelation == 0)) {
      distMat <- as.matrix(dist(cbind(x, y)))

      invDistMat <- 1/distMat * 5000
      diag(invDistMat) <- 0
      invDistMat = sfsmisc::posdefify(invDistMat)

      spatialError <- MASS::mvrnorm(n = 1, mu = rep(0,sampleSize), Sigma = invDistMat)

      linearResponse = linearResponse + spatialAutocorrelation * spatialError
    }


    ########################################################################
    # Link and distribution

    linkResponse = family$linkinv(linearResponse)

    if (family$family == "gaussian") observedResponse = rnorm(n = sampleSize, mean = linkResponse, sd = scale)
    # need checking else if (family$family == "gamma") observedResponse = rgamma(n = sampleSize, shape = linkResponse / scale, scale = scale)
    else if (family$family == "binomial"){
      observedResponse = rbinom(n = sampleSize, binomialTrials, prob = linkResponse)
      if (binomialTrials > 1) observedResponse = cbind(observedResponse1 = observedResponse, observedResponse0 = binomialTrials - observedResponse)
    }
    else if (family$family == "poisson") {
      if(is.null(roundPoissonVariance)) observedResponse = rpois(n = sampleSize, lambda = linkResponse)
      else observedResponse = round(rnorm(n = length(linkResponse), mean = linkResponse, sd = roundPoissonVariance))
    }
    else if (grepl("Negative Binomial",family$family)) {
      theta = as.numeric(gsub("[\\(\\)]", "", regmatches(family$family, gregexpr("\\(.*?\\)", family$family))[[1]]))
      observedResponse = MASS::rnegbin(linkResponse, theta = theta)
    }
    else stop("DHARMa::createData: unsupported family, use gaussian(), binomial(), poisson() or MASS::negative.binomial(theta).")

    ########################################################################
    # Zero-inflation

    if(pZeroInflation != 0){
      artificialZeros = rbinom(n = length(observedResponse), size = 1, prob = 1-pZeroInflation)
      observedResponse = observedResponse * artificialZeros
    }


    if(factorResponse) observedResponse = factor(observedResponse)

    # add spatialError?

    out[[i]] <- data.frame(ID = 1:sampleSize, 
                           observedResponse, 
                           predictors, 
                           group = as.factor(group), 
                           time, 
                           x, y, 
                           expectedMean = linkResponse)
    if(hasNA) out[[i]]$Environment1[1] = NA
  }
  
  if(length(out) == 1) out = out[[1]]


  return(out)
}
#createData()
