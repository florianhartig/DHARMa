#' Simulated likelihood ratio tests for (generalized) linear mixed models
#'
#' @description This function uses the DHARMa model wrappers to generate simulated likelihood ratio tests (LRTs) for (generalized) linear mixed models based on a parametric bootstrap. The motivation for using a simulated LRT rather than a standard ANOVA or AIC for model selection in mixed models is that df for mixed models are not clearly defined, thus standard ANOVA based on Chi2 statistics or AIC are unreliable, in particular for models with large contributions of REs to the likelihood.
#'
#' Interpretation of the results as in a normal LRT: the null hypothesis is that M0 is correct, the test checks if the increase in likelihood of M1 is higher than expected, using data simulated from M0.
#'
#' @param m0 null model.
#' @param m1 alternative model.
#' @param n number of simulations.
#' @param seed random seed.
#' @param plot whether null distribution should be plotted.
#' @param suppressWarnings whether to suppress warnings that occur during refitting the models to simulated data. See details for explanations.
#' @param saveModels whether to save refitted models.
#' @param ... additional parameters to pass on to [getSimulations], in particular simulateREs, and to the simulate function of the model object. See [getSimulations] for details.
#'
#' @details The function performs a simulated LRT, which works as follows:
#'
#' 1. H0: Model 0 is correct.
#' 2. Our test statistic is the log LR of M1/M0, i.e. logLik(M1) - logLik(M0). Empirical value will always be >= 0 because in a nested setting, the more complex model cannot have a worse likelihood.
#' 3. To generate an expected distribution of the test statistic under H0, we simulate new response data under M0, refit M0 and M1 on this data, and calculate the LRs.
#' 4. The p-value is (b + 1) / (n + 1), with b the number of simulated LRs that are at least as large as the observed one and n the number of successful refits. At least 20 are needed to reach p < 0.05.
#'
#' About warnings: warnings such as "boundary (singular) fit: see ?isSingular" will likely occur in this function and are not necessarily the sign of a problem. lme4 warns if RE variances are fit to zero. This is expected here: when testing a random effect, the data are simulated from M0 without it, so its variance is often estimated as zero when M1 is refitted. Therefore, warnings are turned off by default. For diagnostic reasons, you can turn warnings on, and possibly also inspect fitted models via the parameter saveModels to see if there are any other problems in the re-fitted models.
#'
#' Data simulations are performed by [getSimulations], which is a wrapper for the respective model functions. The simulations follow the same defaults and options as in [simulateResiduals]: since DHARMa 0.5.0, the default is simulateREs = "conditional", i.e. data are simulated conditional on the fitted random effects of M0. Use simulateREs = "unconditional" to re-simulate all random effects, or simulateREs = "user-specified" without further arguments to reproduce the behavior of DHARMa < 0.5.0 (the default of the simulate function of the respective package); arguments are supplied via ... (see [simulateResiduals] and [getSimulations] for details and for which packages support these options). This setting only matters if M0 contains random effects.
#'
#' @note The logic of an LRT assumes that M0 is nested in M1, which guarantees that L(M1) >= L(M0). The function does not explicitly check if models are nested and will work as long as data can be simulated from M0 that can be refit with M0 and M1; however, I would strongly advise against using this for non-nested models unless you have a good statistical reason for doing so.
#'
#' Also, note that LRTs may be unreliable when models are fitted with REML or some other kind of penalized / restricted ML. Therefore, you should fit the model with ML for use in this function. Bayesian models (brms) are not supported.
#'
#' @return an object of class htest with the observed log likelihood ratio (statistic, also in observedLRT), p.value, alternative, method and data.name, the models m0 and m1, nObs, nSim, the simulated responses (simulatedResponse), the log likelihood ratios of the refitted models (simulatedLR, NA for failed refits, which are removed from the p-value with a warning), and, with saveModels = TRUE, the refitted models (saveModels).
#'
#' @seealso [getSimulations], [getRefit]
#' @author Florian Hartig
#'
#' @example inst/examples/simulateLRTHelp.R
#' @export
simulateLRT<-function(m0, m1, n = 250, seed = 123, plot = TRUE, suppressWarnings = TRUE, saveModels = FALSE, ...){

  ######## general assertions and startup calculations ##########
  # identical to simulateResiduals

  if (n < 2) stop("error in DHARMa::simulateLRT: n > 1 is required to simulate LRT")
  if(inherits(m0, "brmsfit") || inherits(m1, "brmsfit")) stop("DHARMa::simulateLRT: brms models are not supported, because their logLik() is not a maximum likelihood, but a matrix with the values of all posterior draws.")
  checkModel(m0)
  checkModel(m1)
  randomState <-getRandomState(seed)
  on.exit({randomState$restoreCurrent()})
  ptm <- proc.time()

  ####### extract model info ############

  out = list()

  out$data.name = paste("m0:", deparse(substitute(m0)), "m1:", deparse(substitute(m1)))

  out$m0  = m0 = unpadModel(m0) # as in simulateResiduals (#88)
  out$m1  = m1 = unpadModel(m1)

  out$observedLRT = logLik(m1) - logLik(m0)

  if(nobs(m0) != nobs(m1)) stop("m0 and m1 seem to have an unequal number of observations. Check for and possibly remove NAs in the data.")

  out$nObs = nobs(m0)
  out$nSim = n

  out$simulatedResponse = getSimulations(m0, nsim = n, type = "refit", ...)

  out$simulatedLR = rep(NA, n)

  if(saveModels == TRUE) out$saveModels = list()
  lastError = noRefitError

  for (i in 1:n){

    simObserved = out$simulatedResponse[[i]]

    refitTry = try({

      # for testing
      # if (i==3) stop("x")
      # Note: also set silent = T for production

      if(suppressWarnings == TRUE){
        invisible(capture.output(suppressWarnings(suppressMessages({
          refittedM0 = getRefit(m0, simObserved)
          refittedM1 = getRefit(m1, simObserved)
        }))))
      }
      else {
        refittedM0 = getRefit(m0, simObserved)
        refittedM1 = getRefit(m1, simObserved)
      }

      if(saveModels == TRUE) out$saveModels[[i]] = list(refittedM0 = refittedM0, refittedM1 = refittedM1)

      out$simulatedLR[i] = logLik(refittedM1) - logLik(refittedM0)

    }, silent = TRUE)
    if(inherits(refitTry, "try-error")) lastError = attr(refitTry, "condition")$message
  }

  failed = is.na(out$simulatedLR)
  if(all(failed)) stop("DHARMa::simulateLRT: all refits failed. Last error: ", lastError)
  if(any(failed)) warning("DHARMa::simulateLRT: ", sum(failed), " of ", n, " refits failed and were removed from the p-value calculation. Results may not be reliable. Last error: ", lastError)

  out$statistic = out$observedLRT
  names(out$statistic) = "LogL(M1/M0)"
  out$method = "DHARMa simulated LRT"
  out$alternative = "M1 describes the data better than M0"
  out$p.value =   getP(out$simulatedLR[!failed], out$observedLRT, alternative = "greater", plot = plot, xlab="LogL(M1/M0)")

  class(out) = "htest"

  return(out)

}

