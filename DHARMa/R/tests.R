#' DHARMa general residual test
#'
#' Calls uniformity, dispersion and outlier tests.
#'
#' This function is a wrapper for [testUniformity], [testDispersion] and [testOutliers]. All other tests (see the table below) have to be called separately.
#'
#' @details
#' ## Overview of the tests
#'
#' | Test | What it checks | Plot (plot = TRUE) |
#' |:-----|:---------------|:-------------------|
#' | [testUniformity()] | overall distribution (KS test) | QQ plot, left panel of `plot()` |
#' | [testDispersion()] | over- or underdispersion | histogram of simulated statistic (1) |
#' | [testOutliers()] | number of outliers | histogram of residuals |
#' | [testZeroInflation()] | number of zeros | histogram of simulated statistic |
#' | [testGeneric()] | any summary statistic | histogram of simulated statistic |
#' | [testQuantiles()] | quantiles along a predictor | quantile lines, right panel of `plot()` |
#' | [testCategorical()] | uniformity and variance per group | box plots per group |
#' | [testTemporalAutocorrelation()] | temporal autocorrelation | residuals against time, ACF |
#' | [testSpatialAutocorrelation()] | spatial autocorrelation | map of residuals (if x, y given) |
#' | [testPhylogeneticAutocorrelation()] | phylogenetic autocorrelation | none |
#'
#' Histograms of a simulated statistic show the simulated values in gray and the observed value in red. (1) not for type = "PearsonChisq".
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param plot if TRUE, plot functions of the tests are called.
#' @return a list with the results of [testUniformity] (uniformity), [testDispersion] (dispersion) and [testOutliers] (outliers), each an object of class htest.
#' @author Florian Hartig
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testQuantiles], [testCategorical], [testPhylogeneticAutocorrelation]
#' @example inst/examples/testsHelp.R
#' @export
testResiduals <- function(simulationOutput, plot = TRUE){

  data.name = deparse(substitute(simulationOutput))
  if(inherits(simulationOutput, "DHARMa")) simulationOutput = omitNA(simulationOutput)
  opar = par(mfrow = c(1,3))
  on.exit(par(opar))
  out = list()
  onceManyREs({
    out$uniformity = testUniformity(simulationOutput, plot = plot)
    out$dispersion = testDispersion(simulationOutput, plot = plot)
    out$outliers = testOutliers(simulationOutput, plot = plot)
  })
  for(i in names(out)) out[[i]]$data.name = data.name

  #print(out) # do we need it?
  return(out)
}

#' Residual tests
#'
#' @details Deprecated, switch your code to using the [testResiduals] function
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @return the result of [testResiduals].
#' @seealso [testResiduals]
#' @author Florian Hartig
#' @export
testSimulatedResiduals <- function(simulationOutput){
  message("testSimulatedResiduals is deprecated, switch your code to using the testResiduals function")
  testResiduals(simulationOutput)
}


#' Test for overall uniformity
#'
#' This function tests the overall uniformity of the simulated residuals in a DHARMa object.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param alternative the alternative hypothesis of [stats::ks.test]: "two.sided" (default), "less" = the residuals tend to be larger than expected (observations larger than simulated), "greater" = smaller than expected.
#' @param plot if TRUE, also calls [plotQQunif].
#' @details The function applies a [stats::ks.test] for uniformity on the simulated residuals. For mixed models with many random effects and few observations per level, it can be significant for correct models, see section "Mixed models" in [testQuantiles].
#' @return an object of class htest, as returned by [stats::ks.test], with the KS statistic D (statistic), p.value, alternative, method and data.name.
#' @author Florian Hartig
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @example inst/examples/testsHelp.R
#' @export
testUniformity <- function(simulationOutput, alternative = c("two.sided", "less", "greater"), plot = TRUE){

  data.name = deparse(substitute(simulationOutput))
  simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)

  out <- suppressWarnings(ks.test(simulationOutput$scaledResiduals, 'punif', alternative = alternative))
  out$data.name = data.name
  if(plot == TRUE) plotQQunif(simulationOutput = simulationOutput, testOutliers = !is.null(simulationOutput$nSim), testDispersion = !is.null(simulationOutput$nSim)) # a residual vector has no simulations for these tests
  else manyREsMessage(simulationOutput, out$p.value, "uniformity test") # plotQQunif() calls this function with plot = FALSE
  return(out)
}



#' Test for quantiles
#'
#' This function tests whether the quantiles of the residuals deviate from their expected location, overall or along a predictor, and fits quantile regressions on the residuals for plotting.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param predictor an optional predictor variable to be used, instead of the predicted response (default). See details.
#' @param rank if TRUE, the values provided in predictor will be rank transformed. This will usually make patterns easier to spot visually, especially if the distribution of the predictor is skewed.
#' @param quantiles the quantiles to be tested (distinct values strictly between 0 and 1).
#' @param plot if TRUE, the function will create an additional plot.
#' @details Under H0, the residuals are uniformly distributed, so that each quantile curve should lie on the horizontal line at q (e.g. at 0.5 for the 0.5 quantile). The test checks this for each quantile in `quantiles`, overall and along the predictor.
#'
#' ## Test procedure
#'
#' 1. **Level part:** tests whether the share of residuals <= q equals q, i.e. whether the curve lies at the right height on average. Per quantile, this is an exact binomial test; for all quantiles jointly, a chi-squared statistic of the counts, with its distribution simulated from uniform residuals.
#' 2. **Shape part:** tests whether the indicators (residual <= q, coded 1/0) change along the predictor (after the rank transformation if rank = TRUE), i.e. whether the curve is not flat. Their deviations from the mean share are projected on orthogonal polynomials of the predictor (degrees 1 to 10), and the smallest chi-squared p-value over the degrees is the test statistic. Its distribution under H0 is simulated by permuting the residuals or, for more than 10000 residuals, taken from the asymptotic normal distribution of the scores.
#' 3. **Combination:** both parts are combined by Bonferroni (twice the smaller p-value). If the shape part cannot be calculated (e.g. for a constant predictor), the level part alone is used.
#'
#' \if{html}{The figure illustrates the three steps for the 0.25 quantile, with simulated residuals whose spread increases along the predictor.
#'
#' \figure{testQuantiles.png}{options: width="800" alt="Three panels illustrating the level part, the shape part and the combination of the quantile test"}}
#'
#' ## Results
#'
#' The p-value of each quantile (`pvals`) applies this procedure to this quantile alone; the overall p-value (`p.value`) tests all quantiles jointly. The simulations use 1000 replicates with a fixed random seed, so that the results are reproducible (the random state of the session is restored afterwards); the smallest possible overall p-value is therefore 2/1001 (1/1001 if only the level part is used).
#'
#' ## Mixed models
#'
#' With conditional simulations (the default), the test can be significant for correct mixed models with many random effects and few observations per level: the fitted random effects absorb part of the variation, so that the residuals concentrate around 0.5. This is a property of the fit, not an error of the model: around the predictions including the random effects, the data of a correct model vary less than the simulations (underdispersion). The same holds for [testUniformity] and [testCategorical]. [testOutliers] can then be significant because there are too few outliers (no message is displayed).
#'
#' In simulations of correct models with a random intercept (standard deviation 1), the test was significant in 1 to 5 % of the data sets with 20 levels and 10 observations per level, but in 55 to 94 % with 300 levels and 3 observations per level. As a rule of thumb, the problem can occur if the number of random effects is larger than 3 times the square root of the number of observations (e.g. more than 90 for 900 observations). A random intercept has one random effect per level, a random intercept and slope two; several terms are added up. If a test is significant in this case and the residuals are concentrated around 0.5, a message is displayed (not with refit = TRUE, for residuals from [recalculateResiduals] or [createDHARMa], INLA models, `mgcv` smooths other than `bs = "re"`, and models with covariance structures or, in `glmmTMB`, smooth terms). The p-values are not changed. [testDispersion] displays a similar message, see there.
#'
#' A real problem, e.g. residuals with heavy tails, can cause the same pattern. To distinguish the two, compare with `simulateResiduals(..., simulateREs = "unconditional")` (not available for mgcv, not suitable for gamm4):
#'
#' * With up to about 5 observations per level and a random effect standard deviation up to 3 (on the link scale; for linear models, relative to the residual standard deviation), the tests are then rarely significant for correct models (at most 11 % of the data sets in simulations), so that a significant result more likely points to a real problem.
#' * With a larger random effect variance or more observations per level, they can also be significant for correct models, because all residuals of a level share the same simulated random effect (`testQuantiles`: 24 to 62 % of the data sets for linear models with 10 to 30 observations per level and a random effect standard deviation of 3). A significant result is then not conclusive.
#' * The tests can have less power, so that a non-significant result does not show that the model is correct.
#'
#' ## Predictor and missing values
#'
#' Predictor can be a formula (e.g. predictor = ~predictor), in which case NAs are handled automatically (recommended). Predictor can also be a variable in your environment (e.g. predictor = data$predictor), with one value per residual or, for models whose data DHARMa can access, one value per row of the data, in the order of the data at the time of the fit (rows not used in the fit are then omitted, with a message). For mmrm and GLMMadaptive models, use a formula: these packages can sort the rows, so that a vector in the order of the data is matched to the wrong observations. A formula must contain exactly one variable or expression, e.g. ~x or ~log(x); transformations such as log() are applied, and objects that are not in the data used to fit the model (e.g. k in ~log(x + k)) are taken from the environment of the formula. To plot residuals against several predictors or by group, see the argument `form` in [plotResiduals]. Predictor must be numeric or an ordered factor (used in the order of its levels); for categorical predictors, use [testCategorical].
#'
#' NA or non-finite residuals and NA predictor values are omitted from the test; infinite predictor values are omitted if rank = FALSE and get the lowest or highest rank if rank = TRUE.
#'
#' ## Plot
#'
#' When plotting (plot = TRUE), the quantile regression lines (fitted with package qgam, which is not used for the p-values) are colored red if the test for this quantile and the overall test (shown in the plot title as "Combined quantile test") are significant. The shaded gray areas indicate pointwise 95% confidence intervals of the quantile estimates (1.96 * standard error) of qgam. Because they are pointwise and approximate, they often exclude the expected line somewhere also for a correctly specified model, and they need not agree with the test.
#'
#' @return A list of class htest with the overall p-value (`p.value`), one p-value per quantile (`pvals`, in the order of `quantiles`), a data frame `predictions` with the sorted predictor and, per quantile, the fitted quantile curve and 1.96 * its standard error (used for the plot), and the qgam fits (`qgamFits`; failed fits are NULL or missing, and their columns in `predictions` are NA). With plot = TRUE, the same list is returned after plotting.
#'
#' @note Before DHARMa 0.6.0, the p-values were taken from the qgam quantile regressions. These rejected correctly specified models too often, in particular for small data sets; the current test is calibrated also for small data sets. Results from version 0.6.0 and later therefore differ from earlier versions (see <https://github.com/florianhartig/DHARMa/issues/185>).
#'
#' @author Florian Hartig
#' @example inst/examples/testQuantilesHelp.R
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [plotResiduals], [testCategorical]
#' @export
testQuantiles <- function(simulationOutput, predictor = NULL, rank = TRUE,
                          quantiles = c(0.25,0.5,0.75), plot = TRUE){

  predictorName = gsub(".*[$]|^~", "", paste(deparse(substitute(predictor)), collapse = ""))
  data.name = deparse(substitute(simulationOutput))
  if(!is.numeric(quantiles) || anyNA(quantiles) || any(quantiles <= 0 | quantiles >= 1) || anyDuplicated(quantiles)) stop("DHARMa::testQuantiles: quantiles must be distinct values between 0 and 1.")

  if(inherits(predictor, "formula")){
    simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)
    predictor = getPredictor(simulationOutput, predictor)
  }

  if(is.ordered(predictor)) predictor = as.numeric(predictor)
  else if(is.factor(predictor) || is.character(predictor) || is.logical(predictor)) stop("DHARMa::testQuantiles: quantile regressions require a numeric predictor or an ordered factor. For categorical predictors, use testCategorical().")

  if(plot == FALSE){

    out = list()
    out$data.name = data.name

    simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)
    res = simulationOutput$scaledResiduals

    pred = ensurePredictor(simulationOutput, predictor)
    if (rank == TRUE) pred = rankTransform(pred)

    dat = data.frame(res = simulationOutput$scaledResiduals, pred = pred)

    # p-values from a calibrated test instead of the qgam summaries, fixes #185 (too many rejections under H0)
    pval = quantileScoreTest(dat$res, dat$pred, quantiles)

    # fixes #619 (qgam draws random numbers; user's random state restored)
    randomState = getRandomState(123)
    on.exit(randomState$restoreCurrent())
    quantileFits <- list()
    predictions = data.frame(pred = sort(dat$pred))
    predictions = cbind(predictions, matrix(ncol = 2 * length(quantiles),
                                            nrow = nrow(predictions))) # sort() drops NA predictor values
    for(i in 1:length(quantiles)){
      datTemp = dat
      datTemp$res = datTemp$res - quantiles[i]

      # settings for k = the dimension of the basis used to represent the smooth term.
      # see https://github.com/mfasiolo/qgam/issues/37
      dimSmooth =  min(length(unique(na.omit(datTemp$pred))), 10) # NA is not a distinct value
      quantResult = try(capture.output(quantileFits[[i]] <- suppressWarnings(suppressMessages(
                                         qgam::qgam(res ~ s(pred, k = dimSmooth),
                                                    data = datTemp,
                                                    qu = quantiles[i])))), silent = TRUE)
      if(inherits(quantResult, "try-error")){
        message("\n DHARMa: qgam was unable to calculate quantile regression for quantile ",
                quantiles[i], ". Possibly too few (unique) data points / predictions. The quantile will be omitted in plots. \n")
      } else {
        quantPre = predict(quantileFits[[i]], newdata = predictions, se = TRUE)
        predictions[, 2*i] = quantPre$fit + quantiles[i]
        predictions[, 2*i + 1] = 1.96*quantPre$se.fit
      }
    }

    out$method = "Test for the location of quantiles (level and shape)"
    out$alternative = "both"
    out$pvals = pval[-1]
    out$p.value = pval[1]
    manyREsMessage(simulationOutput, out$p.value, "quantile test")
    out$predictions = predictions
    out$qgamFits = quantileFits

    class(out) = "htest"

  } else if(plot == TRUE) {
    if(is.null(predictor)) {
      out <- plotResiduals(simulationOutput = simulationOutput, form = NULL,
                           rank = rank, quantiles = quantiles, quantreg = TRUE, asFactor = FALSE)
    } else {
      out <- plotResiduals(simulationOutput = simulationOutput, form = predictor,
                           rank = rank, quantiles = quantiles, quantreg = TRUE, asFactor = FALSE, xlab = predictorName)
      }
    if(inherits(out, "htest")) out$data.name = data.name
  }
  return(out)
}

#' Test for the location of quantiles of the residuals
#'
#' Combined level and shape test of the quantiles of the residuals, see the details in [testQuantiles]: combined by Bonferroni, or the level part alone if the shape part cannot be calculated.
#'
#' @param res scaled residuals
#' @param pred predictor
#' @param quantiles quantiles to test
#' @param maxDegree maximum degree of the polynomials
#' @param nRep number of simulations of the null distributions
#' @return p-values of the joint test for all quantiles, followed by one p-value per quantile
#' @keywords internal
quantileScoreTest <- function(res, pred, quantiles, maxDegree = 10, nRep = 1000){

  # omit NA / non-finite values (binom.test would stop, the shape part would be dropped); also evaluates res and pred before the seed is set
  ok = is.finite(res) & is.finite(pred)
  res = res[ok]
  pred = pred[ok]
  randomState <- getRandomState(123)
  on.exit({randomState$restoreCurrent()})

  n = length(res)
  m = length(quantiles)
  # simulated values equal to the observed one count as at least as extreme; the tolerance avoids that rounding decides about ties (few predictor values)
  pValue = function(observed, simulated) (rowSums(matrix(simulated, nrow = length(observed)) <= observed + 1e-8 * abs(observed)) + 1) / (nRep + 1)
  # inverse, rank and eigendecomposition of a covariance matrix that can be singular, e.g. if no residual lies between two quantiles
  pseudoInverse = function(covariance){
    e = eigen(covariance, symmetric = TRUE)
    keep = e$values > 1e-10 * max(e$values, 0)
    list(inverse = e$vectors[, keep, drop = FALSE] %*% (t(e$vectors[, keep, drop = FALSE]) / e$values[keep]), rank = sum(keep), e = e)
  }

  # level: share of residuals <= q equals q
  indicators = outer(res, quantiles, "<=")
  counts = colSums(indicators)
  levelInverse = solve(outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles))
  # negative, so that smaller values are more extreme, as for minP
  levelStat = function(cnt) -sum(((cnt - n * quantiles) %*% levelInverse) * (cnt - n * quantiles)) / n
  qOrder = order(quantiles) # counts of uniform residuals below the sorted quantiles are cumulated multinomial counts
  simulatedCounts = apply(stats::rmultinom(nRep, n, diff(c(0, quantiles[qOrder], 1))), 2, function(x) cumsum(x)[seq_len(m)][order(qOrder)])
  level = c(pValue(levelStat(counts), apply(matrix(simulatedCounts, nrow = m), 2, levelStat)),
            sapply(1:m, function(i) stats::binom.test(counts[i], n, quantiles[i])$p.value))

  # shape: indicators change along the predictor (degrees 1 to maxDegree), permutation null
  degree = min(maxDegree, length(unique(pred)) - 1, n - 2)
  while(degree > 0 && inherits(try(stats::poly(pred, degree), silent = TRUE), "try-error")) degree = degree - 1
  covariance = crossprod(indicators) / n - outer(counts / n, counts / n)
  if(degree < 1 || all(diag(covariance) <= 0)) return(level)
  basis = qr.Q(qr(cbind(rep(1, n), stats::poly(pred, degree))))[, -1, drop = FALSE]
  k = ncol(basis)
  covInverse = pseudoInverse(covariance)
  variances = pmax(diag(covariance), .Machine$double.eps) # constant indicators give zero scores
  minP = function(S){
    joint = cumsum(rowSums((S %*% covInverse$inverse) * S))
    single = matrix(apply(S^2, 2, cumsum), nrow = k) / rep(variances, each = k)
    c(min(stats::pchisq(joint, (1:k) * covInverse$rank, lower.tail = FALSE)),
      apply(matrix(stats::pchisq(single, 1:k, lower.tail = FALSE), nrow = k), 2, min))
  }
  observed = minP(crossprod(basis, indicators)) # the basis is orthogonal to the constant, so the indicators need no centring
  if(n <= 10000) simulated = replicate(nRep, minP(crossprod(basis, indicators[sample.int(n), , drop = FALSE])))
  else {
    # asymptotic normal distribution of the scores under permutation
    e = covInverse$e
    rootCovariance = t(e$vectors %*% (t(e$vectors) * sqrt(pmax(e$values, 0))))
    simulated = replicate(nRep, minP(matrix(stats::rnorm(k * m), nrow = k) %*% rootCovariance))
  }
  shape = pValue(observed, simulated)

  # combination of both parts by Bonferroni
  return(pmin(1, 2 * pmin(level, shape)))
}


#unif.2017YMi(X, type = c("Q1", "Q2", "Q3"), lower = rep(0, ncol(X)),upper = rep(1, ncol(X)))

#' Test for outliers
#'
#' This function tests if the number of observations outside the simulation envelope (for discrete responses, also a random share of those tied with the most extreme simulations, see details) is larger or smaller than expected.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param alternative a character string specifying whether the test should test if observations are "greater", "less" or "two.sided" (default) compared to the simulated null hypothesis.
#' @param margin whether to test for outliers only at the lower, only at the upper, or both sides (default) of the simulated data distribution.
#' @param type either default, bootstrap or binomial. See details.
#' @param nBoot number of bootstrap replicates. Only used with type = "bootstrap".
#' @param plot if TRUE, the function will create an additional plot.
#' @param plotBootstrap if TRUE, plot the outlier frequencies calculated under the bootstrap. Only used with type = "bootstrap".
#' @param plotBoostrap deprecated, use plotBootstrap instead.
#' @details DHARMa residuals are created by simulating from the fitted model, and comparing the simulated values to the observed data. It can occur that all simulated values are higher or smaller than the observed data, in which case they get a residual < 1/(nSim + 1) or > nSim/(nSim + 1) (exactly 0 or 1 for method = "traditional" or refit = TRUE, see [getQuantile]). I refer to these values as simulation outliers, or simply outliers. For discrete responses, observations that are equal to the smallest or largest simulated values can also fall into these outer cells (with probability 1/(t + 1), with t the number of tied simulations), so that the outlier frequency under H0 is the same as for continuous responses. Which of several tied observations is flagged is random; to identify individual observations, use those strictly outside the simulation range ([outliers] with strict = TRUE).
#'
#' Because no data was simulated in the range of the observed values, we don't know "how strongly" these values deviate from the model expectation, so the term "outlier" should be used with a grain of salt. It is not a judgment about the magnitude of the residual deviation, but simply a dichotomous sign that we are outside the simulated range. Moreover, the number of outliers will decrease as we increase the number of simulations.
#'
#' To test if the outliers are a concern, testOutliers implements 2 options (bootstrap, binomial), which can be chosen via the parameter "type". The third option (default) chooses bootstrap for residuals with method = "traditional" (incl. refit = TRUE) with duplicated non-integer simulated values and nObs <= 500, and else binomial. For residuals recalculated with [recalculateResiduals], nObs is the number of recalculated residuals.
#'
#' The binomial test considers that under the null hypothesis that the model is correct (i.e. observations and simulations come from the same distribution), the probability that a given observation is higher (lower) than all simulations is 1/(nSim + 1), so that the number of outliers is binomially distributed. This expectation is exact for continuous responses, for PIT residuals (also of discrete responses, because ties are broken at random, see [getQuantile]), and for integer-valued responses with method = "traditional" (because of the randomization of integer values). It does not hold for method = "traditional" with discrete non-integer responses (duplicate non-integer values in the simulations), because observations tied with the smallest or largest simulations are not counted as outliers, so that the binomial test finds too few outliers. For fitted models (and refit = TRUE), the expectation is approximate, and the test is usually slightly conservative. If only few outliers are expected (nObs * 2/(nSim + 1) below about 2, e.g. nObs = 200 with nSim = 250), the two-sided binomial test is conservative and has little power, also for a correct model with known parameters.
#'
#' For this reason, the testOutliers function implements an alternative procedure that uses the bootstrap to generate a simulation-based expectation for the outliers: each of nBoot simulations is treated as observed data and compared with the remaining nSim - 1 simulations and the observed data, so that observed and simulated data are treated alike. It should be used with reasonably high values of nSim and nBoot (I recommend at least 1000 for both). If only few outliers are expected (see above), it is conservative and can have much less power than the binomial test. Because of the high runtime, type = "default" does not use it when nObs > 500.
#'
#' The bootstrap uses a fixed random seed and restores the random state of the session, so repeated calls give the same result. To see the Monte Carlo error, repeat [simulateResiduals] with different seeds.
#'
#' Both binomial and bootstrap generate a null expectation, and then test for an excess or lack of outliers. By default, testOutliers() looks for both, so if you get a significant p-value, you have to check if you have too many or too few outliers. An excess of outliers is to be interpreted as too many values outside the simulation envelope. This could be caused by overdispersion, or by what we classically call outliers. A lack of outliers would be caused, for example, by underdispersion. For mixed models with many groups and conditional simulations (the default), correctly specified models can also have too few outliers, because the random effects were fitted to the observed data (in simulations with 300 groups of 3 observations, 34 % of the Gaussian and 15 % of the Poisson models were flagged, #707). With simulateREs = "unconditional" (see [simulateResiduals]), outliers can cluster within groups, which the binomial test does not account for, so that correct models can have too many or too few outliers.
#'
#' Note that for type = "bootstrap", the reported confidence interval is the 2.5% - 97.5% quantile range of the outlier frequencies simulated under H0, not a confidence interval for the observed outlier frequency.
#'
#' @return an object of class htest with the number of outliers (statistic), the number of observations (parameter), the observed outlier frequency (estimate; its name gives the expected frequency), p.value, conf.int (for type = "binomial", the confidence interval of [stats::binom.test] for the outlier frequency; for type = "bootstrap", see details), alternative, method, data.name and margin; for type = "binomial" also the expected outlier frequency (null.value).
#'
#' @author Florian Hartig
#' @example inst/examples/testOutliersHelp.R
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @export
testOutliers <- function(simulationOutput, alternative = c("two.sided", "greater", "less"), margin = c("both", "upper", "lower"), type = c("default","bootstrap", "binomial"), nBoot = 100, plot = TRUE, plotBootstrap = FALSE, plotBoostrap = NULL){

  # check inputs
  if(!is.null(plotBoostrap)){
    if(!missing(plotBootstrap)) stop("DHARMa::testOutliers: plotBoostrap is the deprecated name of plotBootstrap, please provide only plotBootstrap.", call. = FALSE)
    warning("DHARMa::testOutliers: argument plotBoostrap is deprecated, use plotBootstrap instead.", call. = FALSE)
    plotBootstrap = plotBoostrap
  }
  alternative = match.arg(alternative)
  margin = match.arg(margin)
  type = match.arg(type)
  data.name = deparse(substitute(simulationOutput)) # remember: needs to be called before ensureDHARMa
  simulationOutput = ensureDHARMa(simulationOutput, convert = "Model")

  simResp = if(isTRUE(simulationOutput$refit)) simulationOutput$refittedResiduals else simulationOutput$simulatedResponse
  obsResp = if(isTRUE(simulationOutput$refit)) simulationOutput$fittedResiduals else simulationOutput$observedResponse

  # the binomial expectation is exact except for traditional residuals with duplicated
  # non-integer simulated values, which getQuantile() does not randomize (#653)
  nonIntegerTies = !identical(simulationOutput$method, "PIT") && !isTRUE(simulationOutput$integerResponse) && {
    v = as.vector(simResp)
    any(v[duplicated(v)] %% 1 != 0, na.rm = TRUE)
  }
  if(type == "default"){
    type = if(nonIntegerTies && simulationOutput$nObs <= 500) "bootstrap" else "binomial"
  }

  if(type == "binomial"){

    # calculation of outliers
    outliers = sum(isOutlier(simulationOutput$scaledResiduals, simulationOutput$nSim, margin))

    # calculations of trials and H0
    outFreqH0 = 1/(simulationOutput$nSim +1) * ifelse(margin == "both", 2, 1)
    trials = simulationOutput$nObs

    out = binom.test(outliers, trials, p = outFreqH0, alternative = alternative)

    # overwrite information in binom.test
    out$method = paste0("DHARMa outlier test based on exact binomial test", if(nonIntegerTies) " with approximate expectations")
    out$data.name = data.name
    out$margin = margin
    names(out$statistic) = paste("outliers at", margin, "margin(s)")
    names(out$parameter) = "observations"
    names(out$estimate) = paste("frequency of outliers (expected:", out$null.value,")")

    if (plotBootstrap == TRUE) message("DHARMa::testOutliers: plotBootstrap = TRUE is ignored because the binomial test is used (type = 'binomial', or type = 'default', see ?testOutliers). Use type = 'bootstrap' to get the bootstrap plot.")

    if(plot == TRUE) {

      hist(simulationOutput, main = "")

      testResult = interpretTest(out$p.value, testTexts$outliers, moreOutliers(out))
      title(main = paste("Outlier test:", testResult$text), cex.main = 1, col.main = testResult$col)

    }

  } else {

    outliers = mean(isOutlier(simulationOutput$scaledResiduals, simulationOutput$nSim, margin))


    # Bootstrapping to compare to expected

    nSim = simulationOutput$nSim
    resMethod = simulationOutput$method
    resInteger = simulationOutput$integerResponse


    if (nBoot > nSim){
      message("DHARMa::testOutliers: nBoot > nSim does not make much sense, thus changed to nBoot = nSim. If you want to increase nBoot, increase nSim in DHARMa::simulateResiduals as well.")
      nBoot = nSim
    }

    frequBoot <- rep(NA, nBoot)

    # randomization of discrete responses with a fixed seed, user's random state restored (#619)
    # not 123, which would repeat the random numbers of simulations created after set.seed(123)
    randomState = getRandomState(619)
    on.exit(randomState$restoreCurrent())
    for (i in 1:nBoot){

      # simulation i against the other nSim - 1 simulations and the observed data, i.e. against
      # nSim values, as for the observed data; resampling the simulations with replacement
      # overestimated the outlier frequency under H0 (#653)
      # messages about duplicated values were already shown when the residuals were created
      residuals <- suppressMessages(getQuantile(simulations = cbind(simResp[, -i], obsResp),
                                                observed = simResp[,i],
                                                integerResponse = resInteger,
                                                method = resMethod))
      frequBoot[i] = mean(isOutlier(residuals, nSim, margin))
    }
    # simulations with NA values (e.g. failed refits) give no bootstrap value
    frequBoot = frequBoot[!is.na(frequBoot)]

    out = list()
    class(out) = "htest"
    out$alternative = alternative
    out$p.value = getP(frequBoot, outliers, alternative = alternative)

    out$conf.int = quantile(frequBoot, c(0.025, 0.975))
    attr(out$conf.int, "conf.level") = 0.95

    out$data.name = data.name
    out$margin = margin

    out$method = "DHARMa bootstrapped outlier test"

    out$statistic = outliers * simulationOutput$nObs
    names(out$statistic) = paste("outliers at", margin, "margin(s)")
    out$parameter = simulationOutput$nObs
    names(out$parameter) = "observations"
    out$estimate = outliers
    names(out$estimate) = paste("outlier frequency (expected:", mean(frequBoot),")")

    if(plotBootstrap == TRUE){
      hist(frequBoot, xlim = range(frequBoot, outliers), col = "lightgrey", main = "Bootstrapped outlier frequency \n grey = simulated, red = observed, black = simulation mean", cex.main = 0.8)
      abline(v = mean(frequBoot), col = 1, lwd = 2)
      abline(v = outliers, col = "red", lwd = 2)
    }

    if(plot == TRUE) {

      hist(simulationOutput, main = "")

      testResult = interpretTest(out$p.value, testTexts$outliers, moreOutliers(out))
      title(main = paste("Outlier test:", testResult$text), cex.main = 1, col.main = testResult$col)

    }
  }
  return(out)
}



#' Test for categorical dependencies
#'
#' This function tests if there are problems in a res ~ group structure. It performs two tests: test for within-group uniformity, and test for between-group homogeneity of variances.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param catPred a categorical predictor, one value per residual (after recalculateResiduals, values per observation are aggregated per group; values per group must be in the order of groupLevels). If specified as formula, e.g. catPred = ~group, NAs are handled automatically (recommended). A vector can also have one value per row of the data, see [testQuantiles].
#' @param quantiles the quantiles at which horizontal reference lines are drawn in the plot.
#' @param plot if TRUE, the function will create an additional plot.
#' @param smoothScatter if TRUE, individual residuals are not plotted, only the boxplot and the outliers. This makes sense when the number of residuals is very large. Default NULL chooses TRUE for nObs > 10000, and FALSE otherwise.
#' @param jitterPoints horizontal jitter of the plotted residuals. TRUE (default) = random shift of up to 0.3 times the distance between neighbouring boxes to either side. A positive number replaces the 0.3; FALSE = no jitter. The jitter uses a fixed random seed and does not change the user's random state.
#' @param ... additional arguments to boxplot. main, xlim, ylim and horizontal are ignored: the title shows the test results, and the y axis spans 0 to 1.
#' @details The function tests for two common problems: are residuals within each group distributed according to model assumptions, and is the variance between groups heterogeneous.
#'
#'  The test for within-group uniformity is performed via multiple KS-tests, with adjustment of p-values for multiple testing. If the plot is drawn, problematic groups are highlighted in red (color set by options(DHARMaSignalColor), see [plot.DHARMa]), and a corresponding message is displayed in the plot. Outliers are marked in star/asterisk form and highlighted in red if the outlier test is significant; as in [plotResiduals], only observations strictly outside the range of all simulations are marked. For information on definition and interpretation of outliers, see [testOutliers]. For mixed models with many random effects and few observations per level, the KS-tests can be significant for correct models, see section "Mixed models" in [testQuantiles].
#'
#'  The test for homogeneity of variances is done with a Levene test. A significant p-value means that group variances are not constant. In this case, you should consider modelling variances, e.g. via ~dispformula in glmmTMB.
#'
#' @return a list with the element uniformity, a list with the KS tests per group (details), their p-values (p.value) and the p-values adjusted for multiple testing with [stats::p.adjust] (p.value.cor), and, if catPred has more than one level, the element homogeneity with the result of the Levene test (a data.frame of class anova with Df, F value and Pr(>F)).
#'
#' @author Florian Hartig
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @example inst/examples/testsHelp.R
#' @export
testCategorical <- function(simulationOutput, catPred,
                            quantiles = c(0.25, 0.5, 0.75), plot = TRUE, smoothScatter = NULL, jitterPoints = TRUE, ...){

  data.name = deparse(substitute(simulationOutput)) # needs to be before ensureDHARMa
  simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)

  a = list(...)
  if(is.null(a$xlab)) a$xlab = if(inherits(catPred, "formula")) paste(deparse(catPred[[2]]), collapse = "") else paste(deparse(substitute(catPred)), "(catPred)") # #612
  a$ylab = checkDots("ylab", "DHARMa residual", ...)

  catPred = droplevels(as.factor(getPredictor(simulationOutput, catPred, "catPred"))) # unused levels have no residuals
  res = simulationOutput$scaledResiduals
  out = list()

  out$uniformity$details = suppressWarnings(by(res,
                                               catPred, ks.test, 'punif',
                                               simplify = TRUE))
  out$uniformity$p.value = rep(NA, nlevels(catPred))
  for(i in 1:nlevels(catPred)) {
    out$uniformity$details[[i]]$data.name = paste0(data.name, " (", levels(catPred)[i], ")")
    out$uniformity$p.value[i] = out$uniformity$details[[i]]$p.value
  }
  out$uniformity$p.value.cor = p.adjust(out$uniformity$p.value)
  manyREsMessage(simulationOutput, min(1, out$uniformity$p.value.cor, na.rm = TRUE), "uniformity test within groups")

  if(nlevels(catPred) > 1) out$homogeneity = leveneTest_formula(res ~ catPred)

  switchScatter = 10000
  if(is.null(smoothScatter)) smoothScatter = length(res) > switchScatter

  if(plot == TRUE){
    if(is.null(a$p.outliers)) {
      a$p.outliers = if(is.null(simulationOutput$nSim)) NA
      else testOutliers(simulationOutput, plot = FALSE)$p.value
    }

    # boxplot outliers are hidden, residuals are shown as points or outlier stars below
    bxArgs = append(list(formula = res ~ catPred, ylim = c(0,1), axes = FALSE, outline = FALSE),
                    a[!names(a) %in% c("main", "col", "pch", "xlim", "ylim", "horizontal", "p.outliers", "outlier")])
    do.call(boxplot, append(bxArgs, list(col = ifelse(out$uniformity$p.value.cor < 0.05, .Options$DHARMaSignalColor, "lightgrey"))))

    # add jitter points onto boxplots (issue #562)
    x = jitterPredictor(as.numeric(catPred), jitterPoints)
    blackcol = rgb(0, 0, 0, alpha = max(0.1, 1 - 3 * length(res) / switchScatter))
    if(is.na(a$p.outliers)) message("Outliers will not be displayed in the plot when simulationOutput is not a DHARMa object.")
    outlier = !is.na(a$p.outliers) & (if(is.null(a[["outlier"]])) plotOutlier(simulationOutput) else a[["outlier"]]) # from plotResiduals: before absoluteDeviation
    sigOutliers = !is.na(a$p.outliers) && a$p.outliers < 0.05

    if (smoothScatter == FALSE) {
      points(x, res, pch = checkDots("pch", ifelse(outlier, 8, 1), ...), cex = checkDots("cex", 1, ...),
             col = checkDots("col", ifelse(outlier & sigOutliers, .Options$DHARMaSignalColor, blackcol), ...))
      do.call(boxplot, append(bxArgs, list(add = TRUE, col = NA))) # median on top of points
    } else {
      points(x[outlier], res[outlier], pch = 8, col = ifelse(sigOutliers, .Options$DHARMaSignalColor, "black"))
    }

    axis(1, at = 1:nlevels(catPred), levels(catPred))
    axis(2, at=c(0, quantiles, 1))
    abline(h = quantiles, lty = 2)

    p = out$uniformity$p.value.cor
    testResult = interpretTest(if(all(is.na(p))) NA else min(p, na.rm = TRUE), testTexts$categorical)
    title(paste("KS tests per group:", testResult$text), col.main = testResult$col, line = 1, cex.main = 0.8)

    if(length(out) > 1) {
      testResult = interpretTest(out$homogeneity$`Pr(>F)`[1], testTexts$levene)
      title(paste("Levene test:", testResult$text), col.main = testResult$col, cex.main = 0.8)
    }
  }

  return(out)

}


#' DHARMa dispersion tests
#'
#' Tests for over / underdispersion: simulation-based tests without refits (default), with refits of the whole model or with partial refits (type = "partialRefit", for mixed models), and a chi2 test on Pearson residuals (type = "PearsonChisq"). The table in the details compares the four tests.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param alternative a character string specifying whether the test should test if observations are "greater", "less" or "two.sided" compared to the simulated null hypothesis. Greater corresponds to testing only for overdispersion. It is recommended to keep the default setting (testing for both over and underdispersion).
#' @param plot whether to provide a plot for the results.
#' @param type which test to run. "DHARMa" (default), "partialRefit" or "PearsonChisq", see the table in the details. For the test with refits of the whole model, use type = "DHARMa" and create simulationOutput with refit = TRUE.
#' @param ... arguments to pass on to [testGeneric]; only used for type = "DHARMa" with refit = FALSE.
#'
#' @details Over / underdispersion means that the observed data is more / less dispersed than expected under the fitted model. There is no unique way to test for dispersion problems, and there are a number of different dispersion tests implemented in various R packages. For detailed recommendations, see Leite et al. (2025).
#'
#' The testDispersion function implements four dispersion tests:
#'
#' | Test | Statistic | How to run | Run time | Known problems | Use |
#' |:-----|:----------|:-----------|:---------|:---------------|:----|
#' | default | scatter of the data around the predictions vs. simulations | testDispersion(simulationOutput) | fast | no information for 0/1 data; rare events with many small groups can be flagged as underdispersed, lognormal mixed models as overdispersed | all models |
#' | partial refits | Pearson residuals vs. partial refits | testDispersion(simulationOutput, type = "partialRefit") | slow | binary data with very few observations per group, very rare counts; only for lme4, glmmTMB and spaMM (fitme) | mixed models: to check a significant default test; negative binomial and Gamma models with about 10 or more observations per group, for more power |
#' | refits | Pearson residuals vs. full refits | simulateResiduals(..., refit = TRUE), then testDispersion() | usually slowest | needs Pearson residuals; refits not available for all models | if run time allows |
#' | PearsonChisq | Pearson residuals vs. chi2 distribution | testDispersion(simulationOutput, type = "PearsonChisq") | very fast | unreliable for small samples or low counts; biased towards underdispersion for mixed models | GLMs with enough data; mixed models only with alternative = "greater" |
#'
#' **Default test (type = "DHARMa", refit = FALSE)**
#'
#' This test uses [testGeneric] to compare how strongly the observed data (red line) and the simulated data (histogram) scatter around the predictions of the model. Both are shown relative to the mean of the simulations, which is 1. A significant ratio > 1 indicates overdispersion, a significant ratio < 1 underdispersion.
#'
#' For responses y and predictions m, including random effects (REs), the scatter is
#'
#' * simulated data: sum((y - m)^2)
#' * observed data: sum((y - m)^2) + sum((1 - k) * SE^2)
#'
#' SE is the standard error of m. It is added because the model was fitted to the observed data: the predictions are closer to these data than to the true means, so that sum((y - m)^2) alone is too small. In a linear regression with n observations and p parameters, this is the same as dividing the residual sum of squares by n - p instead of n. In mixed models, the SE also contains the uncertainty of the REs, which is large for groups with few observations. If the predictions were the true means, the SE would be 0, and observed and simulated data would be treated alike.
#'
#' Two details:
#'
#' * k is the quadratic term of the variance function V(mean) = a + b * mean + k * mean^2 (e.g. k = 0 for Poisson, k = -1 / trials for binomial models). It is needed because an error of m also changes the variance that we expect. It is estimated from the simulations, so that no information about the distribution is needed.
#' * To increase the power, the test subtracts a multiple of sum(V'(m) * (y - m)) from the scatter of observed and simulated data (V' = slope of V). For the simulations, this term is 0 on average, but it varies together with the sum of squares. The multiple (lambda) that removes most of this noise is estimated from the simulations. It is about 1 for e.g. Poisson and binomial models. The factor of SE^2 is then 1 - k + 2 * k * lambda.
#'
#' The SE is calculated for lm, glm, mgcv, lme4, glmmTMB, spaMM and GLMMadaptive models, with the variance parameters held at their fitted values. It is not available for mgcv models with several linear predictors or zero-inflated families, GLMMadaptive models with a zero part, the glmmTMB families `ordbeta`, `truncated_genpois` and `truncated_compois`, and grouped residuals of spaMM models with more than 5000 observations. For these and other models, unconditional simulations (simulateREs = "unconditional", except for mgcv models and models without REs or, in glmmTMB, with REs only in `dispformula`, where it has no effect, or glmmTMB models for which conditional simulations are not available), Bayesian models, objects created with [createDHARMa], and after [recalculateResiduals] with other functions than sum or mean, the test compares the variance of response - fitted value (fittedPredictedResponse, without REs, see [getFittedResponse]) between observed and simulated data. If the simulations are conditional on the REs, the average of the fitted value and m is used instead of the fitted value, which removes most of the bias by the shrinkage of the REs; correct models with REs can still be flagged (e.g. `gaulss` models in mgcv).
#'
#' The test has the following limitations (percentages: correct models with p < 0.05 in our simulations):
#'
#' * Binary (0/1) data contain no information about dispersion. The ratio is then 1 or close to 1, also for wrong models. To test such models, group the observations with [recalculateResiduals].
#' * In models with an estimated residual variance or dispersion parameter (e.g. linear, beta or beta-binomial models), this parameter adapts to the data, so that the ratio is usually close to 1, also for wrong models.
#' * Mixed models with few observations per group: the test is conservative, i.e. correct models are flagged in less than 5 % of the cases (e.g. Poisson models and binomial models with 10 trials: mostly 0-1 % with up to 3 observations per group, 2-5 % with 10 or more). This also reduces the power to detect weak over- or underdispersion.
#' * Rare events with many small groups: correct models can be flagged, mostly as underdispersed (e.g. Poisson models with a mean of about 0.07 and 2 observations per group: 4 % with 300 and 21 % with 1000 groups; binomial models with 2 trials and a success probability of about 0.07: 16 % and 39 %, and up to 78 % with fewer events). The main reason is that the Laplace approximation used by glmmTMB and lme4 overestimates the RE variance for such data. Check a significant result with a more accurate fit, e.g. `lme4::glmer(..., nAGQ = 25)` for models with a single RE term.
#' * Negative binomial (quadratic variance, e.g. `nbinom2`) and Gamma mixed models with very strong dispersion and small groups can be flagged as underdispersed, and less often as overdispersed (14 and 8 % for `nbinom2` with a size parameter of 0.3 and 300 groups of 3 observations, 22 and 5 % for Gamma with a shape of 0.5 and 500 groups of 3).
#' * Lognormal mixed models in glmmTMB with strong dispersion and small groups are often flagged as overdispersed (41 % with 200 groups of 3 observations), because the predictions can be far from the true means in such data.
#' * Gamma models in lme4 can be flagged as underdispersed, because lme4 overestimates their dispersion parameter: 13 % with log link (200 groups of 5 observations), and most models with inverse or identity link (100 groups of 4). In this case, compare with glmmTMB.
#' * Models with REs in `ziformula` and many small groups can be flagged as underdispersed (10 % with 200 groups of 5 observations, 19 % with 500 groups of 4).
#'
#' **Partial refits (type = "partialRefit"), for mixed models**
#'
#' This test is not biased by the shrinkage of the random effects, because observed and simulated data are treated alike:
#'
#' 1. It simulates nSim (as in simulationOutput) new data sets, with new random effects (unconditional simulations).
#' 2. It refits the model to each of them with [getPartialRefit], i.e. with the parameters held at their fitted values, so that only the random effects are estimated again (for exceptions, e.g. the fixed effects of lme4 linear mixed models, see [getPartialRefit]).
#' 3. It compares the sum of squared Pearson residuals of the fitted model with the same quantity from the refitted models.
#'
#' In simulations of linear, Poisson and binomial mixed models, p-values were close to uniform for correctly specified models, also with many RE groups, and the power was similar to that of the default test (#663). The exceptions are data with little information per group, for which the random-effect variance can be badly estimated: correctly specified models can be flagged as overdispersed for binary data with very few (e.g. 2) observations per group, and as underdispersed for very rare counts and lognormal models. For negative binomial, Gamma and beta models, it is conservative with few observations per group. For negative binomial and Gamma models, it had less power than the default test with 3 observations per group, but more with 10.
#'
#' The test is available for lme4, glmmTMB and spaMM models fitted with fitme. It needs the fitted model (i.e. it does not work with [createDHARMa]) and one refit per simulation, so it is much slower than the default test, but usually faster than refit = TRUE. Its results do not depend on the simulations stored in simulationOutput, because it makes new simulations with a fixed seed. Failed refits are removed from the comparison, with a warning. After [recalculateResiduals], Pearson residuals are aggregated as for refit = TRUE (see below).
#'
#' **Refits of the whole model (type = "DHARMa", refit = TRUE)**
#'
#' If the simulations were created with refit = TRUE, the function compares the approximate deviance (via squared Pearson residuals) with the same quantity from the models refitted with simulated data. This is much slower than the default test, but was the most reliable general test in Leite et al. (2025, partial refits were not included): it was well calibrated, also with small data, and had more power for mixed models than the default test, which has been changed since then. In our simulations, it flagged correct mixed models as underdispersed for binary data with more observations per group (about 50 % with 100 groups of 10) and for `nbinom2` with few (about 20 % with 100 groups of 3). Failed refits (NA Pearson residuals) are removed from the comparison.
#'
#' After [recalculateResiduals], observed and refitted Pearson residuals are aggregated in the same way before squaring; if the aggregated observed residuals are all (close to) zero (e.g. grouping variable as fixed effect in a linear model, or as the only predictor in a GLM), the function warns and returns NA as statistic and p-value.
#'
#' **Chi2 test on Pearson residuals (type = "PearsonChisq")**
#'
#' This is the test described in https://bbolker.github.io/mixedmodels-misc/glmmFAQ.html#overdispersion. It works only if the fitted model provides df.residual and Pearson residuals, which is not the case for all models / packages, and it is unreliable for small samples or low counts (Leite et al. 2025). Do not use it for models with an estimated dispersion parameter that is not included in the Pearson residuals (e.g. Gaussian and Gamma models in glmmTMB, `lm` and `glm`): the ratio then estimates this parameter.
#'
#' For mixed models, the test statistic is biased to lower values because of the naive calculation of the degrees of freedom of the random effects (Leite et al. 2025), and the test will therefore tend to be significant for underdispersion. For these models, use it only to test for overdispersion, i.e. with alternative = "greater".
#'
#' **Conditional or unconditional simulations**
#'
#' For type = "DHARMa", with refit = TRUE or FALSE, results depend on whether simulations are conditional on the fitted random effects (the default) or unconditional (random effects are re-simulated). Conditional simulations substantially increase the power of the test (for details see [simulateResiduals] and the DHARMa vignette). With many random effects compared to the number of observations (more than 3 times the square root of the number of observations, for underdispersion 1.5 times), a significant default test can also occur for correct models in some cases: overdispersion for lognormal models, and underdispersion for negative binomial (quadratic variance), Gamma and lognormal models and for rare events (less than 0.2 events per observation). A message points this out; see the limitations of the default test above.
#'
#' @return an object of class htest with the dispersion ratio (statistic: observed / mean simulated statistic, for the default test see details; for type = "PearsonChisq", the sum of squared Pearson residuals divided by the residual degrees of freedom, which are given in parameter), p.value, alternative, method and data.name.
#'
#' @note With DHARMa 0.5.0, simulations were switched to conditional on the fitted random effects by default (see [simulateResiduals]). This changes the results of the dispersion tests for mixed models.
#'
#' With DHARMa 0.6.0, the default test (refit = FALSE) measures the scatter around the predictions including random effects and accounts for their standard errors (#663, see details), and type = "partialRefit" was added. This changes the results of the default test, mainly for mixed models, but also for models without random effects if they have many parameters compared to the number of observations.
#'
#' @author Florian Hartig
#' @references Leite, MS, Rettelbach, D. & Hartig, F. 2025. Dispersion tests in generalized linear mixed-effects models: a methods comparison and practical guide for ecologists. EcoEvoRxiv Preprint: https://doi.org/10.32942/X23M14.
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @example inst/examples/testDispersionHelp.R
#' @export
testDispersion <- function(simulationOutput, alternative = c("two.sided", "greater", "less"), plot = TRUE, type = c("DHARMa", "PearsonChisq", "partialRefit"), ...){

  alternative <- match.arg(alternative)
  type <- match.arg(type)

  out = list()
  data.name = deparse(substitute(simulationOutput))
  out$data.name = data.name

  if(type %in% c("DHARMa", "partialRefit")){

    simulationOutput = ensureDHARMa(simulationOutput, convert = "Model")

    if(type == "DHARMa" && simulationOutput$refit == FALSE){

      spread = getSpread(simulationOutput) # one value for the observed data and for each simulation, tested like a summary statistic
      simulationOutput$observedResponse = spread[1]
      simulationOutput$simulatedResponse = matrix(spread[-1], nrow = 1)
      out = testGeneric(simulationOutput, summary = identity, alternative = alternative, methodName = "DHARMa nonparametric dispersion test via scatter around the predictions, observed vs. simulated", interpretation = testTexts$dispersion, plot = plot, ...)
      out$data.name = data.name
      names(out$statistic) = "dispersion"
      manyREsMessage(simulationOutput, out$p.value, "dispersion test", out$statistic)
    } else {

      if(type == "DHARMa"){
        rp <- getPearsonResiduals(simulationOutput$fittedModel)
        rpSim = simulationOutput$refittedPearsonResiduals # aggregated by recalculateResiduals()
        out$method = "DHARMa nonparametric dispersion test via Pearson residuals fitted vs. simulated-refitted"
      } else {
        partial = getPartialRefitPearson(simulationOutput)
        rp = partial$observed
        rpSim = partial$simulated
        if(!is.null(simulationOutput$aggregateByGroup)) rpSim = apply(rpSim, 2, simulationOutput$aggregateByGroup)
        out$method = "DHARMa nonparametric dispersion test via Pearson residuals, simulated without and refitted with fixed parameters"
      }
      # fixes #575 (aggregate like refitted residuals)
      if(!is.null(simulationOutput$aggregateByGroup)){
        rpGroup = simulationOutput$aggregateByGroup(rp)
        if(max(abs(rpGroup)) < 1e-3 * max(simulationOutput$aggregateByGroup(abs(rp)))){
          warning("DHARMa::testDispersion: aggregated Pearson residuals are all (close to) zero, e.g. if the grouping variable is a fixed effect in a linear model or the only predictor in a GLM; the test with refit = TRUE or type = \"partialRefit\" is not informative, statistic and p-value are NA.")
          rpGroup = NA_real_
        }
        rp = rpGroup
      }
      observed = sum(rp^2)
      expected = apply(rpSim^2 , 2, sum)
      out$statistic = c(dispersion = observed / mean(expected, na.rm = TRUE))

      p = getP(simulated = expected[!is.na(expected)], observed = observed, alternative = alternative)

      out$alternative = alternative
      out$p.value = p
      class(out) = "htest"

      if(plot == TRUE) {
        xLabel = paste("Simulated values, red line = fitted model. p-value (",out$alternative, ") = ", signif(out$p.value, 3), sep ="")

        hist(expected, xlim = range(expected, observed, na.rm=TRUE ), col = "lightgrey", main = "", xlab = xLabel, breaks = 20, cex.main = 1)
        abline(v = observed, lwd= 2, col = "red")

        testResult = interpretTest(out$p.value, testTexts$dispersion, out$statistic > 1)
        title(main = paste("Dispersion test:", testResult$text), cex.main = 1, col.main = testResult$col)
      }
    }

  } else if(type == "PearsonChisq"){

    if("DHARMa" %in% class(simulationOutput)){
      model = simulationOutput$fittedModel
    }
    else model = simulationOutput
    if(is.null(model)) stop("DHARMa::testDispersion: type = 'PearsonChisq' needs the fitted model, which objects created with createDHARMa() do not contain. Use type = 'DHARMa' instead.")

    if(!alternative == "greater" & class(model)[1] %in% c("lmerMod", "lmerModLmerTest", "glmerMod", "bam", "glmmTMB", "HLfit", "MixMod")) {
      message("Note that the Chi2 test on Pearson residuals is biased for MIXED models towards underdispersion. Tests with alternative = two.sided or less are therefore not reliable. If you have random effects in your model, we recommend to test only with alternative = 'greater', i.e. test for overdispersion, or else use the DHARMa default tests. See help for details.")}

    rp <- getPearsonResiduals(unpadModel(model))
    # df.residual() of these models counts rows with 0 trials; gamm()$gam is no glm
    if(inherits(model, c("merMod", "glmmTMB")) || all(c("gam", "glm") %in% class(model))) checkZeroTrials(model)

    rdf <- df.residual(model)
    if(is.null(rdf)) stop("DHARMa::testDispersion: type = 'PearsonChisq' needs the residual degrees of freedom, which models of class ", class(model)[1], " do not provide. Use type = 'DHARMa' instead.")
    Pearson.chisq <- sum(rp^2)
    prat <- Pearson.chisq/rdf
    if(alternative == "greater") pval <- pchisq(Pearson.chisq, df=rdf, lower.tail=FALSE)
    else if (alternative == "less") pval <- pchisq(Pearson.chisq, df=rdf, lower.tail=TRUE)
    else if (alternative == "two.sided") pval <- min(min(pchisq(Pearson.chisq, df=rdf, lower.tail=TRUE), pchisq(Pearson.chisq, df=rdf, lower.tail=FALSE)) * 2,1)

    out$statistic = prat
    names(out$statistic) = "dispersion"
    out$parameter = rdf
    names(out$parameter) = "df"
    out$method = "Parametric dispersion test via mean Pearson-chisq statistic"
    out$alternative = alternative
    out$p.value = pval
    class(out) = "htest"
    # c(chisq=Pearson.chisq,ratio=prat,rdf=rdf,p=pval)
    return(out)
  }

  return(out)
}

#' Simulated overdispersion tests (deprecated)
#'
#' @details Deprecated, switch your code to using the [testDispersion] function
#'
#' @param simulationOutput an object of class DHARMa with simulated quantile residuals, either created via [simulateResiduals] or by [createDHARMa] for simulations created outside DHARMa
#' @param ... additional arguments to [testDispersion]
#' @return the result of [testDispersion].
#' @seealso [testDispersion]
#' @export
testOverdispersion <- function(simulationOutput, ...){
  message("testOverdispersion is deprecated, switch your code to using the testDispersion function")
  testDispersion(simulationOutput, ...)
}

#' Parametric overdispersion tests (deprecated)
#'
#' @details Deprecated, switch your code to using the [testDispersion] function.
#'
#' @param ... arguments will be ignored, the parametric test is no longer recommended
#' @return 0; the function only shows a message that it is deprecated.
#' @seealso [testDispersion]
#' @export
testOverdispersionParametric <- function(...){
  message("testOverdispersionParametric is deprecated - switch your code to using the testDispersion function")
  return(0)
}




#' Test for zero-inflation
#'
#' This function compares the observed number of zeros with the zeros expected from simulations.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param ... further arguments to [testGeneric].
#' @details Zero-inflation means that the observed data contains more zeros than would be expected under the fitted model. Zero-inflation must always be assessed with respect to a particular model, so the mere fact that there are many zeros in the observed data is not an indication of zero-inflation, see Warton, D. I. (2005). Many zeros does not mean zero inflation: comparing the goodness-of-fit of parametric models to multivariate abundance data. Environmetrics 16(3), 275-289.
#'
#' The testZeroInflation function simulates new datasets from the fitted model and compares this null distribution (gray histogram in the plot) with the observed values (red line in the plot). Technically, it is a wrapper for [testGeneric], with the summary argument set to function(x) sum(x == 0). The test statistic is the ratio of observed to simulated zeros. A value < 1 means that the observed data have fewer zeros than expected, a value > 1 means that they have more zeros than expected (aka zero inflation). By default, the function tests both sides, so it would also test for fewer zeros than expected. For mixed models with rare events (e.g. Poisson means below 1), many groups and conditional simulations (the default), correctly specified models are often flagged for too few zeros, because the simulated means are too low with random effects that are shrunk towards zero. In this case, check the result with simulateREs = "unconditional" (see [simulateResiduals]).
#'
#' @note Zero-inflation can occur for a number of reasons other than an underlying data generating process corresponding to a ZIP model. Vice versa, it is very well possible that no zero-inflation will be observed when fitting models to data derived from a ZIP process. The latter is due to the fact that excess zeros can often be explained by other model parameters, such as the theta parameter in the negative binomial.
#'
#' For this reason, results of the zero-inflation test should be interpreted as a residual pattern that can have many reasons, not as a decision criterion for whether or not to fit a ZIP model. To decide whether to add a ZIP term, I would advise relying on appropriate model selection techniques such as AIC, BIC, WAIC, Bayes factor, or LRT. Note that these tests are often not reliable in GLMMs because it is difficult to determine the df spent by the different models. The [simulateLRT] function in DHARMa provides a nonparametric alternative to obtain p-values for LRTs in nested models with unknown df.
#'
#' @return an object of class htest, as returned by [testGeneric], with the ratio of the observed to the mean simulated number of zeros (statistic), p.value, alternative, method and data.name.
#'
#' @author Florian Hartig
#' @example inst/examples/testsHelp.R
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @export
testZeroInflation <- function(simulationOutput, ...){
  data.name = deparse(substitute(simulationOutput))
  countZeros <- function(x) sum( x == 0)
  simulationOutput = ensureDHARMa(simulationOutput, convert = "Model")
  if(!any(simulationOutput$observedResponse == 0, na.rm = TRUE) && !any(simulationOutput$simulatedResponse == 0, na.rm = TRUE)) message("DHARMa::testZeroInflation: neither the observed nor the simulated data contain zeros, so the test is not informative (p = 1).") # #612
  out = testGeneric(simulationOutput = simulationOutput, summary = countZeros, methodName = "DHARMa zero-inflation test via comparison to expected zeros with simulation under H0 = fitted model", interpretation = testTexts$zeroInflation, ... )
  out$data.name = data.name
  out
}


#' Test for a generic summary statistic based on simulated data
#'
#' This function tests if a user-defined summary differs when applied to simulated / observed data.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param summary a function that can be applied to simulated / observed data and returns one number. Observations with missing residuals are removed before summary is applied. See examples below.
#' @param alternative a character string specifying whether the test should test if observations are "greater", "less" or "two.sided" compared to the simulated null hypothesis.
#' @param plot whether to plot the simulated summary.
#' @param methodName name of the test (will be used in plot).
#' @param interpretation optional character vector shown in the plot title: interpretation of a significant result (p < 0.05) with the observed summary larger / smaller than the simulated mean, and of a non-significant result (length 3), or of a significant and a non-significant result (length 2). Default: "Observed larger than simulated", "Observed smaller than simulated", "No deviation from simulations".
#'
#' @details This function applies a user-defined summary to the simulated / observed data of a DHARMa object and compares the observed summary with the distribution of the simulated summaries; the reported statistic is the ratio of the observed summary to the mean simulated summary.
#'
#' The p-value is (b + 1) / (nSim + 1), with b the number of simulated summaries that are >= ("greater") or <= ("less") the observed summary; "two.sided" doubles the smaller of both (at most 1). The observed summary is thus counted as one of the nSim + 1 values, so that the p-value is never 0. If observed and simulated data are exchangeable (correct model with known parameters), the type I error rate is at most the nominal level; for fitted models, this holds only approximately. With few simulations, p < 0.05 cannot be reached: this needs at least 20 simulations for one-sided and 40 for two-sided tests.
#'
#' The summary is applied directly to the data and not to the residuals, but it can easily be remodeled to apply summaries to the residuals by simply defining something like f = function(x) summary(x - predictions).
#'
#' @note The summary function is applied to the response on the scale of [getObservedResponse], which may not always be what you want.
#'
#' As an example, consider the case where we want to test for n-inflation in k/n data. The summary is applied to the observed and simulated responses as stored in the DHARMa object (simulationOutput$observedResponse, simulationOutput$simulatedResponse), i.e. on the scale of [getObservedResponse]: for binomial models with more than one trial (cbind() or proportions with weights), the number of successes. To test for n-inflation, use e.g. summary = function(x) sum(x == data$n), with n the number of trials.
#'
#' @return an object of class htest with the ratio of the observed summary to the mean of the simulated summaries (statistic, named ratioObsSim), p.value, alternative, method (methodName) and data.name.
#'
#' @export
#' @author Florian Hartig
#' @example inst/examples/testsHelp.R
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
testGeneric <- function(simulationOutput, summary, alternative = c("two.sided", "greater", "less"), plot = TRUE, methodName = "DHARMa generic simulation test", interpretation = NULL){

  out = list()
  out$data.name = deparse(substitute(simulationOutput))

  simulationOutput = ensureDHARMa(simulationOutput, convert = "Model")

  alternative <- match.arg(alternative)

  # otherwise, e.g. summary = "mean" would call base::summary() for the observed data
  if(!is.function(summary)) stop("DHARMa::testGeneric: summary must be a function, e.g. summary = mean.")
  observed = summary(simulationOutput$observedResponse)

  simulated = apply(simulationOutput$simulatedResponse, 2, summary)

  values = c(observed, simulated)
  if(length(observed) != 1 || length(values) != ncol(simulationOutput$simulatedResponse) + 1 || !(is.numeric(values) || is.logical(values))) stop("DHARMa::testGeneric: summary must return one number, e.g. summary = function(x) sum(x == 0).")

  p = getP(simulated = simulated, observed = observed, alternative = alternative)

  out$statistic = c(ratioObsSim = observed / mean(simulated))
  out$method = methodName
  out$alternative = alternative
  out$p.value = p


  class(out) = "htest"

  if(plot == TRUE) {
    plotTitle = gsub('(.{1,50})(\\s|$)', '\\1\n', methodName)
    xLabel = paste("Simulated values, red line = fitted model. p-value (",out$alternative, ") = ", signif(out$p.value, 3), sep ="")
   if(!is.null(interpretation) && !length(interpretation) %in% 2:3) stop("DHARMa::testGeneric: interpretation must be a character vector of length 2 or 3.")
   testResult = interpretTest(p, if(is.null(interpretation)) testTexts$generic else interpretation, observed > mean(simulated))
   hist(simulated, xlim = range(simulated, observed, na.rm=TRUE ), col = "lightgrey", main = paste0(plotTitle, testResult$text), xlab = xLabel, breaks = max(round(simulationOutput$nSim / 5), 20), cex.main = 0.8, col.main = testResult$col)
   abline(v = observed, lwd= 2, col = "red")
  }
  return(out)
}


#' Test for temporal autocorrelation
#'
#' This function performs a standard test for temporal autocorrelation on the simulated residuals.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or by [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param time time variable, one value per residual, in the order of the residuals (after recalculateResiduals, values per observation are aggregated per group; values per group must be in the order of groupLevels). If specified as formula, e.g. time = ~time, NAs are handled automatically (recommended). A vector can also have one value per row of the data, see [testQuantiles]. A factor is used in the order of its levels; numbers that are sorted as text (1, 10, 2, ...) cause an error.
#' @param alternative a character string specifying the alternative hypothesis: "greater" tests for positive, "less" for negative autocorrelation (see [lmtest::dwtest]).
#' @param plot whether to plot output.
#' @details The function performs a Durbin-Watson test on the uniformly scaled residuals, and plots the residuals against time. The DW test was originally designed for normal residuals. In simulations, I didn't see a problem with this setting though. The alternative is to transform the uniform residuals to normal residuals and perform the DW test on those.
#'
#' Testing for temporal autocorrelation requires unique time values. If you have several observations per time value, there are two options. The first is to aggregate the residuals per time step with [recalculateResiduals]. In this case, time can be given as formula (e.g. time = ~time) or as vector with one value per observation; both are aggregated automatically. A vector with one value per time step must be in the order of the grouped residuals (see groupLevels in the output of [recalculateResiduals]). The second is to extract the residuals and test them separately for temporally repeated subgroups (e.g. locations or subjects). This must be done by hand, outside testTemporalAutocorrelation.
#'
#' @note For models with a temporal, spatial or phylogenetic covariance structure (e.g. an AR1, spatial or phylogenetic random effect), the standard DHARMa residuals are misleading, even if the model is correct:
#'
#' 1. Conditional residuals (simulateREs = "conditional", the default) are too narrow and negatively autocorrelated, because the fitted random effects absorb part of the observation noise. The test may therefore reject a correct model.
#'
#' 2. Unconditional residuals (simulateREs = "unconditional") still contain the autocorrelation described by the model, so the test rejects a correct model about as often as a model without the covariance structure. Because these residuals are not independent, other tests (e.g. uniformity) may also have inflated type I error. The same applies to the default residuals of Gaussian `mgcv::bam(rho = )` and `mmrm` models.
#'
#' To check whether the covariance structure accounts for the dependence in the data, use unconditional simulations and rotate the residuals with the covariance of the fitted model (parameter rotation in [simulateResiduals] and [recalculateResiduals], see [getQuantile]): with rotation = "fitted", the covariance of the response implied by the fitted model (glmmTMB, or Gaussian `mgcv::bam(rho = )` and `mmrm`, whose simulations always contain the correlated errors, so that simulateREs is not needed; see [getResponseCovariance]); otherwise with a covariance matrix of the response, or with rotation = "estimated" and at least 5 simulations per residual. For Gaussian models, tests on rotated residuals are strongly conservative, because the covariance parameters are fitted to the same data: they absorb the lag-1 correlation of the residuals and fix the scale of the rotated residuals. (For `bam(rho = )`, this test is conservative only if `rho` was estimated from the same data.) A non-significant result is therefore only weak evidence that the covariance structure is adequate. For non-Gaussian models, the rotation removes the correlation of the rotated responses, but the quantile residuals calculated from them can remain weakly negatively correlated, so that the test can reject correct models more often than nominal (e.g. in simulations of Poisson AR1 models with a mean count of 1, correct models were rejected in 13-26 % of the data sets with rotation = "fitted" and in 3-6 % with rotation = "estimated", instead of 5 %, see [getResponseCovariance]). Also check the autocorrelation at larger lags, e.g. in the autocorrelation plot (plot = TRUE). See vignette("DHARMaForCovarianceStructures", package = "DHARMa") for worked examples.
#'
#' @return an object of class htest, as returned by [lmtest::dwtest], with the Durbin-Watson statistic DW (statistic), p.value, alternative, method and data.name.
#'
#' @author Florian Hartig
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @example inst/examples/testTemporalAutocorrelationHelp.R
#' @export
testTemporalAutocorrelation <- function(simulationOutput, time, alternative = c("two.sided", "greater", "less"), plot = TRUE){

  data.name = deparse(substitute(simulationOutput)) # needs to be before ensureDHARMa
  simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)

  alternative <- match.arg(alternative)

  # #612: random times (the former fallback for time = NULL) give p-values without meaning
  if(missing(time) || is.null(time)) stop("DHARMa::testTemporalAutocorrelation: please provide time, e.g. time = ~time or time = data$time.")

  time = getPredictor(simulationOutput, time, "time")
  if(is.character(time)) stop("DHARMa::testTemporalAutocorrelation: time is a character vector, whose order is alphabetical. Please convert it, e.g. with as.numeric() or as.Date().")
  if(is.factor(time)){ # e.g. factor(as.character(1:100)) has the levels 1, 10, 100, 11, ...
    lev = levels(droplevels(time))
    num = suppressWarnings(as.numeric(lev))
    if(!anyNA(num) && is.unsorted(num) && !is.unsorted(lev)) stop("DHARMa::testTemporalAutocorrelation: time is a factor whose levels are numbers in alphabetical order (e.g. 1, 10, 2). Please convert it, e.g. with as.numeric(as.character(time)).")
  }
  if(anyNA(time)) stop("DHARMa::testTemporalAutocorrelation: time contains NA values.")

  # actually not sure if this is neccessary for dwtest, but seems better to aggregate
  if(any(duplicated(time))) stop("testing for temporal autocorrelation requires unique time values - if you have several observations per time value, either use the recalculateResiduals function to aggregate residuals per time step, or extract the residuals from the fitted object, and plot / test each of them independently for temporally repeated subgroups (typical choices would be location / subject etc.). Note that the latter must be done by hand, outside testTemporalAutocorrelation.")

  out = lmtest::dwtest(scaledResiduals ~ 1,
                       # data.frame, as AlgDesign's model.matrix.formula requires it (#504)
                       data = data.frame(scaledResiduals = simulationOutput$scaledResiduals),
                       order.by = time, alternative = alternative)
  out$data.name = data.name

  if(plot == TRUE) {
    oldpar <- par(mfrow = c(1,2))
    on.exit(par(oldpar))

    plot(simulationOutput$scaledResiduals[order(time)] ~ time[order(time)],
         type = "l", ylab = "Scaled residuals", xlab = "Time", main = "Residuals vs. time", ylim = c(0,1))

    abline(h=c(0.5))
    abline(h=c(0,0.25,0.75,1), lty = 2 )

    acf(simulationOutput$scaledResiduals[order(time)], main = "Autocorrelation", ylim = c(-1,1))
    testResult = interpretTest(out$p.value, testTexts$autocorrelation, out$statistic < 2) # Durbin-Watson < 2: positive autocorrelation
    legend("topright", c(paste(out$method, " p=", round(out$p.value, digits = 5)), testResult$text),
           text.col = testResult$col, bty="n", cex = 0.8)

  }

  return(out)
}


#' Test for distance-based spatial (or similar type) autocorrelation
#'
#' This function performs a Moran's I test for distance-based spatial (or similar type) autocorrelation on the calculated quantile residuals.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or via [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param x the x coordinate, one value per residual, in the order of the residuals (after recalculateResiduals, values per observation are aggregated per group; values per group must be in the order of groupLevels). Must be specified unless distMat is provided. If specified as formula, e.g. x = ~x, NAs are handled automatically (recommended). A vector can also have one value per row of the data, see [testQuantiles]. Factors cause an error, unless their levels increase in steps of 1 (e.g. 1, 2, 3).
#' @param y the y coordinate, one value per residual, in the order of the residuals (after recalculateResiduals, values per observation are aggregated per group; values per group must be in the order of groupLevels). Must be specified unless distMat is provided. If specified as formula, e.g. y = ~y, NAs are handled automatically (recommended). A vector can also have one value per row of the data, see [testQuantiles]. Factors cause an error, unless their levels increase in steps of 1 (e.g. 1, 2, 3).
#' @param distMat optional distance matrix, as class "matrix/array" or "dist" (converted with as.matrix()), with one row and column per residual or per row of the data, as for x and y. If distMat is not provided, euclidean distances based on x and y will be calculated. See details for explanation.
#' @param alternative a character string specifying the alternative hypothesis: "greater" tests for positive, "less" for negative spatial autocorrelation (see [ape::Moran.I]).
#' @param plot if TRUE, and if x and y are provided, plot the output (see details).
#'
#' @details The function performs a Moran's I test ([ape::Moran.I]) on the DHARMa residuals. If a distance matrix (distMat) is provided, calculations will be based on this distance matrix, and x,y coordinates will only be used for the plotting (if provided). If distMat is not provided, the function will calculate the euclidean distances between x,y coordinates, and test Moran's I based on these distances.
#'
#' If plot = TRUE, a plot will be produced showing each residual at its x,y position, colored according to the residual value. Residuals of 0.5 are colored white, everything below 0.5 is colored increasingly red, everything above 0.5 is colored increasingly blue.
#'
#' Testing for spatial autocorrelation requires unique x,y values - if you have several observations per location, either use the [recalculateResiduals] function to aggregate residuals per location (x and y given as formula, e.g. x = ~x, or as vectors with one value per observation; both are aggregated automatically), or extract the residuals from the fitted object, and plot / test each of them independently for spatially repeated subgroups (a typical scenario would be repeated spatial observation, in which case one could plot / test each time step separately for spatial autocorrelation). Note that the latter must be done by hand, outside [testSpatialAutocorrelation].
#'
#' @note For models with a temporal, spatial or phylogenetic covariance structure (e.g. an AR1, spatial or phylogenetic random effect), the standard DHARMa residuals are misleading, even if the model is correct:
#'
#' 1. Conditional residuals (simulateREs = "conditional", the default) are too narrow and negatively autocorrelated, because the fitted random effects absorb part of the observation noise. The test may therefore reject a correct model. Note that for some covariance structures (e.g. the spatial structures in glmmTMB), conditional simulations are not available, and DHARMa falls back to unconditional simulations.
#'
#' 2. Unconditional residuals (simulateREs = "unconditional") still contain the autocorrelation described by the model, so the test rejects a correct model about as often as a model without the covariance structure. Because these residuals are not independent, other tests (e.g. uniformity) may also have inflated type I error.
#'
#' To check whether the covariance structure accounts for the dependence in the data, use unconditional simulations and rotate the residuals with the covariance of the fitted model (parameter rotation in [simulateResiduals] and [recalculateResiduals], see [getQuantile]): with rotation = "fitted", the covariance of the response implied by the fitted model (glmmTMB or `mmrm`, see [getResponseCovariance]); otherwise with a covariance matrix of the response, or with rotation = "estimated" and at least 5 simulations per residual. The rows and columns of the covariance matrix must be in the order of the residuals. For Gaussian models, tests on rotated residuals are strongly conservative, because the covariance parameters are fitted to the same data: they absorb the short-distance correlation of the residuals and fix the scale of the rotated residuals (shown in simulations for the temporal and spatial tests and Gaussian models). A non-significant result is therefore only weak evidence that the covariance structure is adequate. For non-Gaussian models, results are approximate (Moran's I with phylogenetic distances rejected 9-13 % of correct phylogenetic Poisson models in simulations, see [Code/DHARMaIssues/664_rotationPoisson.R](https://github.com/florianhartig/DHARMa/blob/master/Code/DHARMaIssues/664_rotationPoisson.R)). See vignette("DHARMaForCovarianceStructures", package = "DHARMa") for worked examples.
#'
#' @return an object of class htest with the observed and expected Moran's I and its standard deviation (statistic, a vector with elements observed, expected and sd, see [ape::Moran.I]), p.value, alternative, method and data.name.
#'
#' @author Florian Hartig
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @import grDevices
#' @example inst/examples/testSpatialAutocorrelationHelp.R
#' @export
testSpatialAutocorrelation <- function(simulationOutput, x = NULL, y  = NULL, distMat = NULL, alternative = c("two.sided", "greater", "less"), plot = TRUE){

  alternative <- match.arg(alternative)
  data.name = deparse(substitute(simulationOutput)) # needs to be before ensureDHARMa
  simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)

  # Assertions

  if( (!is.null(x) | !is.null(y)) & !is.null(distMat) ){
    if(isTRUE(plot)) {message("Both coordinates and distMat provided, calculations will be done based on the distance matrix, coordinates will only be used for plotting.")}

    else { # set x,y to NULL so they don't cause errors if wrong dimensions
      x = NULL
      y = NULL
      message("Both coordinates and distMat provided, calculations will be done based on the distance matrix, coordinates will be ignored.")
      }
  }

  if( (is.null(x) | is.null(y)) & is.null(distMat) ) stop("You need to provide either x,y coordinates or a distMatrix.")

  x = getPredictor(simulationOutput, x, "x")
  y = getPredictor(simulationOutput, y, "y")
  if(anyNA(x) || anyNA(y)) stop("DHARMa::testSpatialAutocorrelation: x or y contain NA values.") # #612
  if(inherits(distMat, "dist")) distMat = as.matrix(distMat) # #612
  if(!is.null(distMat)) distMat = getPredictorMatrix(simulationOutput, distMat, "distMat")

  # if not provided, create distance matrix based on x and y
  if(is.null(distMat)){
    # distances between factors are calculated from the level numbers, which is only correct if the levels increase in steps of 1
    wrongLevels = function(z) is.factor(z) && !all(round(diff(suppressWarnings(as.numeric(levels(z)))), 8) %in% 1)
    if(wrongLevels(x) || wrongLevels(y)) stop("DHARMa::testSpatialAutocorrelation: x or y is a factor whose levels are not numbers that increase in steps of 1. Please convert it, e.g. with as.numeric(as.character(x)).")
    distMat <- as.matrix(dist(cbind(x, y)))
  }

  # check for duplicates in x,y and distMat (off-diagonal zero values) (#73)
  testDistMat = distMat
  diag(testDistMat) = NA # set diagonal to NA
  if(any(duplicated(cbind(x,y))) | any(testDistMat == 0, na.rm = TRUE)) stop("Testing for spatial autocorrelation requires unique x,y values - if you have several observations per location, either use the recalculateResiduals function to aggregate residuals per location, or extract the residuals from the fitted object, and plot / test each of them independently for spatially repeated subgroups (a typical scenario would be repeated spatial observation, in which case one could plot / test each time step separately for spatial autocorrelation). Note that the latter must be done by hand, outside testSpatialAutocorrelation.")

  invDistMat <- 1/distMat
  diag(invDistMat) <- 0

  MI = ape::Moran.I(simulationOutput$scaledResiduals, weight = invDistMat, alternative = alternative)

  out = list()
  out$statistic = c(observed = MI$observed, expected = MI$expected, sd = MI$sd)
  out$method = "DHARMa Moran's I test for distance-based autocorrelation"
  out$alternative = alternative
  out$p.value = MI$p.value
  out$data.name = data.name

  class(out) = "htest"

  if(plot == TRUE & !is.null(x) & !is.null(y)) {
    opar = par(no.readonly = TRUE)
    on.exit(par(opar))

    col = colorRamp(c("red", "white", "blue"))(simulationOutput$scaledResiduals)
    layout(matrix(c(1, 2), ncol = 2), widths = c(6, 1))

    # scatterplot
    par(mar = c(5, 4, 4, 1))
    plot(x, y,
         col = rgb(col, maxColorValue = 255),
         main = "Standardized residuals in space",
         cex.main = 0.8)

    testResult = interpretTest(out$p.value, testTexts$autocorrelation, MI$observed > MI$expected)
    mtext(paste0(out$method, "\n", " p = ", round(out$p.value, digits = 5), ", ", testResult$text),
          col = testResult$col,
          cex = 0.8,
          side = 3, line = 0)

    # legend
    par(mar = c(1, 0.5, 2, 2))
    plot.new()
    plot.window(xlim = c(0, 1), ylim = c(-1, 1))

    legend_image = as.raster(matrix(colorRampPalette(c("blue", "white", "red"))(200), ncol = 1))
    rasterImage(legend_image,
                xleft = -0.5, xright = 1,
                ybottom = -0.1, ytop = 0.5)

    axis(4, at = c(-0.1, 0.5), labels = c("0", "1"), las = 1)
    mtext("Standardized \n residuals", side = 3, line = -5, cex = 0.8)

    # TODO implement correlogram
  }

  return(out)
}


#' Test for phylogenetic autocorrelation
#'
#' This function performs a Moran's I test for phylogenetic autocorrelation on the calculated quantile residuals.
#'
#' @param simulationOutput an object of class DHARMa, either created via [simulateResiduals] for supported models or via [createDHARMa] for simulations created outside DHARMa, or a supported model. Providing a supported model directly is discouraged, because simulation settings cannot be changed in this case.
#' @param tree a phylogenetic tree of class phylo (see package ape).
#' @param alternative a character string specifying the alternative hypothesis: "greater" tests for positive, "less" for negative phylogenetic autocorrelation (see [ape::Moran.I]).
#'
#' @details The function performs a Moran's I test ([ape::Moran.I]) on the DHARMa residuals, based on the phylogenetic distance matrix internally created from the provided tree. The residuals are matched to the tree by position, so the observations (rows of the data used to fit the model) must be in the same order as tree$tip.label. If rows were removed in the fit because of missing values, remove their tips from the tree, e.g. with [ape::drop.tip]. For custom distance matrices, you can use [testSpatialAutocorrelation].
#'
#' @note For models with a temporal, spatial or phylogenetic covariance structure (e.g. a phylogenetic random effect, or models from phylolm), the standard DHARMa residuals are misleading, even if the model is correct:
#'
#' 1. Conditional residuals (simulateREs = "conditional", the default) are too narrow and negatively autocorrelated, because the fitted random effects absorb part of the observation noise. The test may therefore reject a correct model. For glmmTMB models with propto() terms, conditional simulations are not available, and DHARMa falls back to unconditional simulations; for phylolm models, the simulations always contain the phylogenetic covariance.
#'
#' 2. Unconditional residuals (simulateREs = "unconditional") still contain the autocorrelation described by the model, so the test rejects a correct model about as often as a model without the covariance structure. Because these residuals are not independent, other tests (e.g. uniformity) may also have inflated type I error. For phylolm models, simulateREs has no effect; their simulations contain the phylogenetic covariance, as unconditional simulations do.
#'
#' To check whether the covariance structure accounts for the dependence in the data, use unconditional simulations and rotate the residuals with the covariance of the fitted model (parameter rotation in [simulateResiduals] and [recalculateResiduals], see [getQuantile]): with rotation = "fitted", the covariance of the response implied by the fitted model (glmmTMB, see [getResponseCovariance]); otherwise with a covariance matrix of the response, or with rotation = "estimated" and at least 5 simulations per residual. The rows and columns of the covariance matrix must be in the order of the residuals (here the order of tree$tip.label). For Gaussian models, tests on rotated residuals are strongly conservative, because the covariance parameters are fitted to the same data: they absorb the short-distance correlation of the residuals and fix the scale of the rotated residuals (shown in simulations for the temporal and spatial tests and Gaussian models). A non-significant result is therefore only weak evidence that the covariance structure is adequate. For non-Gaussian models, results are approximate, and the test can reject correct models more often than nominal (see [getResponseCovariance]). See vignette("DHARMaForCovarianceStructures", package = "DHARMa") for worked examples.
#'
#' @return an object of class htest with the observed and expected Moran's I and its standard deviation (statistic, a vector with elements observed, expected and sd, see [ape::Moran.I]), p.value, alternative, method and data.name.
#'
#' @author Florian Hartig
#' @seealso [testResiduals], [testUniformity], [testOutliers], [testDispersion], [testZeroInflation], [testGeneric], [testTemporalAutocorrelation], [testSpatialAutocorrelation], [testPhylogeneticAutocorrelation], [testQuantiles], [testCategorical]
#' @example inst/examples/testPhylogeneticAutocorrelationHelp.R
#' @export
testPhylogeneticAutocorrelation <- function(simulationOutput,
                                            tree,
                                            alternative = c("two.sided", "greater", "less")){

  alternative <- match.arg(alternative)
  data.name = deparse(substitute(simulationOutput)) # needs to be before ensureDHARMa
  simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)

  # calculate distance matrix
  distMat <- cophenetic(tree)
  ok = !is.na(simulationOutput$full$scaledResiduals) # without the tips of omitted NA residuals
  if(length(ok) == nrow(distMat)) distMat = distMat[ok, ok]
  invDistMat <- 1/distMat
  diag(invDistMat) <- 0

  MI = ape::Moran.I(simulationOutput$scaledResiduals, weight = invDistMat, alternative = alternative)

  out = list()
  out$statistic = c(observed = MI$observed, expected = MI$expected, sd = MI$sd)
  out$method = "DHARMa Moran's I test for phylogenetic autocorrelation"
  out$alternative = alternative
  out$p.value = MI$p.value
  out$data.name = data.name

  class(out) = "htest"
  return(out)
}



getP <- function(simulated, observed, alternative, plot = FALSE, ...){

  # exact Monte Carlo p-value: the observed statistic is one of the nSim + 1 values,
  # so that P(p <= alpha) <= alpha under H0 and p is never 0
  nSim = length(simulated)
  if(nSim == 0) return(NA_real_)
  pGreater = (sum(simulated >= observed) + 1) / (nSim + 1)
  pLess = (sum(simulated <= observed) + 1) / (nSim + 1)
  if(alternative == "greater") p = pGreater
  if(alternative == "less") p = pLess
  if(alternative == "two.sided") p = min(min(pLess, pGreater) * 2, 1)

  if(plot == TRUE){
    hist(simulated, xlim = range(simulated, observed), col = "lightgrey", main = "Distribution of test statistic \n grey = simulated, red = observed, black = simulation mean", cex.main = 0.8, ...)
    abline(v = mean(simulated), col = 1, lwd = 2)
    abline(v = observed, col = "red", lwd = 2)
  }

  return(p)
}

# Scatter of the observed data and of each simulation for the default test in testDispersion(), relative to the mean of the simulations (#663).
# m: mean of the simulations (conditional on the REs), v: its variance given the data, V(mean) = a + b * mean + k * mean^2: variance function. The scatter is
# sum((y - m)^2) - lambda * sum(V'(m) * (y - m)), and for the observed data + sum((1 - k + 2 * k * lambda) * v). This is the excess (y - mu)^2 - V(mu) - lambda * V'(mu) * (y - mu),
# up to the constant V(m), averaged over the plausible true means mu (mean m, variance v): the three terms have the means (y - m)^2 + v, V(m) + k * v and lambda * (V'(m) * (y - m) - 2 * k * v).
getSpread <- function(simulationOutput){
  model = simulationOutput$fittedModel
  # difference to the mean of the simulations, relative to their variance; constant for 0/1 data, up to rounding errors
  getRatio = function(spread, variance) signif(1 + (spread - mean(spread[-1])) / max(variance, .Machine$double.xmin), 10)

  grouped = !is.null(simulationOutput$original)
  original = if(grouped) simulationOutput$original else simulationOutput
  aggregated = if(grouped) tryCatch(simulationOutput$aggregateBy(c(1, 2, 6)), error = function(e) NA) else 9 # recognizes sum and mean also if a package masks them (Matrix: mean) or as function(x) sum(x)
  aggregation = if(isTRUE(all.equal(aggregated, 9))) "sum" else if(isTRUE(all.equal(aggregated, 3))) "mean" else "other"
  # simulateREs has no effect for models without REs and for gam, whose simulations are always conditional
  noEffect = inherits(model, "lm") || (inherits(model, "HLfit") && length(spaMM::ranef(model)) == 0) ||
    (inherits(model, "glmmTMB") && !any(c("b", "bzi") %in% names(model$obj$env$last.par.best))) # REs in dispformula are always re-simulated
  simulateREs = if(noEffect) "conditional" else original$simulateREs
  predictor = if(!is.null(model) && !identical(simulateREs, "unconditional") && aggregation != "other") getLinearPredictor(model, original, grouped)

  # variance around the fitted values: unconditional simulations, Bayesian models and objects created with createDHARMa()
  # conditional simulations, but uncertainty of the predictions not available: around the average of fitted values (without REs, too large variance) and predictions (too small)
  if(is.null(predictor)){
    # badly estimated models can have fitted values such as 1e160, whose squares are not finite
    residuals = cbind(simulationOutput$observedResponse, simulationOutput$simulatedResponse) - pmax(pmin(as.vector(simulationOutput$fittedPredictedResponse), 1e50), -1e50)
    if(identical(simulateREs, "conditional") && inherits(model, c("gam", "merMod", "glmmTMB", "HLfit", "MixMod"))) residuals = residuals - rowMeans(residuals) / 2
    residuals = residuals - mean(residuals) # avoids rounding errors
    spread = colSums(residuals^2) - colSums(residuals)^2 / nrow(residuals) # a constant difference is no dispersion
    return(getRatio(spread, mean(spread[-1])))
  }

  # the variance function and v are needed for single observations, also if residuals are aggregated
  rows = seq_len(original$nObs)
  group = rows
  if(grouped){
    rows = rows[simulationOutput$sel]
    rows = rows[!is.na(original$observedResponse[rows]) & !is.na(simulationOutput$group[rows])]
    group = as.integer(droplevels(as.factor(simulationOutput$group[rows])))
  }
  weight = if(aggregation == "mean") 1 / tabulate(group)[group] else 1
  single = cbind(original$observedResponse, original$simulatedResponse)[rows, , drop = FALSE]
  trials = rep_len(getTrials(model), original$nObs)[rows]
  m = rowMeans(single) # with the observed data, so that they are treated like the simulations and ties are kept

  # variance function from the simulations only: outliers in the observed data would change it and hide themselves
  simMean = rowMeans(single[, -1, drop = FALSE])
  variance = rowMeans((single[, -1, drop = FALSE] - simMean)^2)
  coefs = numeric(4)
  # only if the means differ between observations by more than the simulation error (plus 5 standard errors), otherwise (e.g. for models with only an intercept) the estimate is noise
  if(isTRUE(var(simMean) > (1 + 5 * sqrt(2 / length(simMean))) * mean(variance) / original$nSim)){
    coefs = coef(lm(variance ~ simMean + I(simMean^2) + I(trials * simMean) + I(simMean^2 / trials)))[-1] # the last two are NA if all trials are equal
    coefs[is.na(coefs)] = 0
  }
  k = coefs[2] + coefs[4] / trials
  slope = coefs[1] + coefs[3] * trials + 2 * k * m

  v = predictor$relativeVariance[rows] * m^2
  if(predictor$link == "identity") v = predictor$variance[rows] * trials^2
  v = pmin(v, variance, na.rm = TRUE) # largest value, if only the observation itself informs about its mean; the normal approximation can give extremely large or infinite values
  vGroup = v
  if(grouped){ # the means of a group are correlated
    derivative = ifelse(predictor$variance[rows] > 0, sqrt(v / predictor$variance[rows]), 0)
    vGroup = predictor$getVariance(Matrix::sparseMatrix(i = rows, j = group, x = derivative * weight, dims = c(original$nObs, max(group))))
    vGroup = pmin(vGroup, rowsum(weight * sqrt(v), group)^2) # largest value, for perfect correlation
  }

  residuals = rowsum(weight * (single - m), group)
  squares = colSums(residuals^2)
  linear = colSums(weight^2 * slope * (single - m))
  # lambda removes as much simulation noise as possible: 1 for Poisson, binomial, nbinom2 and Gamma models, but e.g. 0 for zero-inflated models
  lambda = if(isTRUE(var(linear[-1]) > 0)) min(max(cov(squares[-1], linear[-1]) / var(linear[-1]), 0), 2) else 0
  spread = squares - lambda * linear
  spread[1] = spread[1] + sum(vGroup) + sum(weight^2 * (2 * lambda - 1) * k * v)
  getRatio(spread, mean(squares[-1]))
}

# Pearson residuals of the observed data and of data simulated unconditionally and refitted with fixed parameters (#663)
getPartialRefitPearson <- function(simulationOutput){
  model = simulationOutput$fittedModel
  if(is.null(model)) stop("DHARMa::testDispersion: type = \"partialRefit\" needs the fitted model and is not available for objects created with createDHARMa().", call. = FALSE)
  observed = getPearsonResiduals(model)
  randomState = getRandomState(123) # fixed seed, so that the test gives the same result for the same model
  on.exit(randomState$restoreCurrent())
  if(!inherits(model, sub("^getPartialRefit\\.", "", setdiff(as.character(utils::methods("getPartialRefit")), "getPartialRefit.default")))) getPartialRefit.default(model) # unsupported class: stop with the reason before simulating (no misleading warning)
  newresp = getSimulations(model, nsim = simulationOutput$nSim, simulateREs = "unconditional", type = "refit")
  lastError = noRefitError
  simulated = vapply(seq_len(simulationOutput$nSim), function(i) tryCatch({
      r = as.vector(getPearsonResiduals(getPartialRefit(model, newresp[[i]])))
      if(length(r) != length(observed)) stop("refitted model has ", length(r), " instead of ", length(observed), " Pearson residuals")
      r
    }, error = function(e) {
      if(startsWith(conditionMessage(e), "DHARMa: refits with fixed parameters")) stop(e) # model not supported: stop at the first refit with the reason
      lastError <<- conditionMessage(e); rep(NA_real_, length(observed))}), numeric(length(observed)))
  failed = mean(is.na(colSums(simulated)))
  if(failed == 1) stop("DHARMa::testDispersion: all refits with fixed parameters failed. Last error: ", lastError, call. = FALSE)
  if(failed > 0) warning("DHARMa::testDispersion: ", round(100 * failed), " % of the refits with fixed parameters failed and were removed. Last error: ", lastError, call. = FALSE)
  list(observed = observed, simulated = simulated)
}
