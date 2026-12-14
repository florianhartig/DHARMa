testData = createData(sampleSize = 40, family = gaussian(),
                      randomEffectVariance = 0)
fittedModel <- lm(observedResponse ~ Environment1, data = testData)
res = simulateResiduals(fittedModel)

# Standard use
# specify time as formula (recommended)
testTemporalAutocorrelation(res, time =  ~time)

# or as variable in your environment
testTemporalAutocorrelation(res, time =  testData$time)

# If you have several observations per time step, e.g.
# because you have several locations, you will have to
# aggregate

timeSeries1 = createData(sampleSize = 40, family = gaussian(),
                         randomEffectVariance = 0)
timeSeries1$location = 1
timeSeries2 = createData(sampleSize = 40, family = gaussian(),
                         randomEffectVariance = 0)
timeSeries2$location = 2
testData = rbind(timeSeries1, timeSeries2)

fittedModel <- lm(observedResponse ~ Environment1, data = testData)
res = simulateResiduals(fittedModel)

# Will not work because several residuals per time
# testTemporalAutocorrelation(res, time = testData$time)

# aggregating residuals by time
res = recalculateResiduals(res, group = ~time)
# time given as formula is aggregated in the same way
testTemporalAutocorrelation(res, time = ~time)

# testing only subgroup location 1, could do same with loc 2
res = recalculateResiduals(res, sel = testData$location == 1)
testTemporalAutocorrelation(res, time = testData$time[testData$location == 1])

# Checking a model with a temporal covariance structure (here AR1): the
# conditional (default) and unconditional residuals both reject the correct
# model; rotated unconditional residuals do not. See
# vignette("DHARMaForCovarianceStructures", package = "DHARMa")

\donttest{
if (requireNamespace("glmmTMB", quietly = TRUE) &&
    requireNamespace("MASS", quietly = TRUE)) {

  library(glmmTMB)
  set.seed(123)

  # AR1 data with 5 observations per time point
  n = 100
  x = MASS::mvrnorm(mu = rep(0, n), Sigma = 0.9^as.matrix(dist(1:n)))
  y = rep(x, each = 5) + 0.2 * rnorm(5 * n)
  times = factor(rep(1:n, each = 5), levels = 1:n)
  group = factor(rep(1, n * 5))
  dat0 = data.frame(y, times, group)

  # correct model with AR1 structure
  model = glmmTMB(y ~ ar1(times + 0 | group), data = dat0)

  # conditional residuals (default) are negatively autocorrelated and too
  # narrow, even though the model is correct
  res = simulateResiduals(model, simulateREs = "conditional")
  res2 = recalculateResiduals(res, group = dat0$times)
  print(testTemporalAutocorrelation(res2, time = 1:n))

  # unconditional residuals still contain the fitted autocorrelation
  res = simulateResiduals(model, simulateREs = "unconditional")
  res2 = recalculateResiduals(res, group = dat0$times)
  print(testTemporalAutocorrelation(res2, time = 1:n))

  # recommended: rotate unconditional residuals with the covariance of the
  # response implied by the fitted model (here: of the sums per time point)
  res3 = recalculateResiduals(res, group = dat0$times, rotation = "fitted")
  print(testTemporalAutocorrelation(res3, time = 1:n))

  # alternatively, estimate the covariance from the observed and simulated
  # data; this needs at least 5 simulations per residual
  res = simulateResiduals(model, n = 1000, simulateREs = "unconditional")
  res4 = recalculateResiduals(res, group = dat0$times, rotation = "estimated")
  print(testTemporalAutocorrelation(res4, time = 1:n))

  # Poisson: VarCorr() gives the covariance on the scale of the linear
  # predictor, not of the data, so rotating with it over-corrects.
  # rotation = "fitted" uses the covariance of the response instead
  # (the rotated residuals are uncorrelated, but not independent)
  datP = data.frame(y = rpois(n * 5, lambda = exp(rep(x, each = 5))), times, group)
  modelP = glmmTMB(y ~ ar1(times + 0 | group), data = datP, family = poisson)
  resP = simulateResiduals(modelP, simulateREs = "unconditional")
  resP2 = recalculateResiduals(resP, group = datP$times, rotation = "fitted")
  print(testTemporalAutocorrelation(resP2, time = 1:n))
}
}
