test_that("Conditional simulations have a smaller spread than unconditional simulations", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("spaMM")
  skip_if_not_installed("GLMMadaptive")

  # create data
  # poisson, because required for GLMMadaptive; increased RE variance
  set.seed(123)
  testData = createData(100, randomEffectVariance = 2)

  # fit models (mgcv not included here, because simulations are always conditional for gam)
  mglmer = lme4::glmer(observedResponse ~ Environment1 + (1|group), data = testData, family = poisson())
  mglmmTMB = glmmTMB::glmmTMB(observedResponse ~ Environment1 + (1|group), data = testData, family = poisson())
  mspaMM = spaMM::HLfit(observedResponse ~ Environment1 + (1|group), data = testData, family = poisson())
  mGLMMadaptive = GLMMadaptive::mixed_model(fixed = observedResponse ~ Environment1, random = ~ 1 |group, data = testData, family = poisson())

  # get simulations and their SD
  glmer_cond = apply(getSimulations(mglmer, simulateREs = "conditional", nsim = 100), 2, sd)
  glmer_uncond = apply(getSimulations(mglmer, simulateREs = "unconditional", nsim = 100), 2, sd)

  glmmTMB_cond = apply(getSimulations(mglmmTMB, simulateREs = "conditional", nsim = 100), 2, sd)
  glmmTMB_uncond = apply(getSimulations(mglmmTMB, simulateREs = "unconditional", nsim = 100), 2, sd)

  spaMM_cond = apply(getSimulations(mspaMM, simulateREs = "conditional", nsim = 100), 2, sd)
  spaMM_uncond = apply(getSimulations(mspaMM, simulateREs = "unconditional", nsim = 100), 2, sd)

  GLMMadaptive_cond = apply(getSimulations(mGLMMadaptive, simulateREs = "conditional", nsim = 100), 2, sd)
  GLMMadaptive_uncond = apply(getSimulations(mGLMMadaptive, simulateREs = "unconditional", nsim = 100), 2, sd)

  # expect lower spread for conditional simulations
  expect_true(sd(glmer_cond) < sd(glmer_uncond))
  expect_true(sd(glmmTMB_cond) < sd(glmmTMB_uncond))
  expect_true(sd(spaMM_cond) < sd(spaMM_uncond))
  expect_true(sd(GLMMadaptive_cond) < sd(GLMMadaptive_uncond))

})





test_that("Unconditional predictions are the default in DHARMa", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("spaMM")
  skip_if_not_installed("GLMMadaptive")

  # create data
  # poisson, because required for GLMMadaptive; increased RE variance
  testData = createData(100, randomEffectVariance = 2)

  # fit models
  mglmer = lme4::glmer(observedResponse ~ Environment1 + (1|group), data = testData, family = poisson())
  mglmmTMB = glmmTMB::glmmTMB(observedResponse ~ Environment1 + (1|group), data = testData, family = poisson())
  mspaMM = spaMM::HLfit(observedResponse ~ Environment1 + (1|group), data = testData, family = poisson())
  mGLMMadaptive = GLMMadaptive::mixed_model(fixed = observedResponse ~ Environment1, random = ~ 1 |group, data = testData, family = poisson())
  mmgcv = mgcv::gam(observedResponse ~ s(Environment1) + s(group, bs="re"), data = testData, family = poisson())

  # compare default getFitted() and unconditional predictions
  # following the package-specific syntax and using predict()
  glmer_fitted = getFitted(mglmer)
  glmer_predict = predict(mglmer, re.form = ~0, type = "response")
  expect_equal(glmer_fitted, unname(glmer_predict))

  glmmTMB_fitted = getFitted(mglmmTMB)
  glmmTMB_predict = predict(mglmmTMB, re.form = ~0, type = "response")
  expect_equal(glmmTMB_fitted, unname(glmmTMB_predict))

  spaMM_fitted = getFitted(mspaMM)
  spaMM_predict = predict(mspaMM, re.form = NA)
  expect_equal(spaMM_fitted, spaMM_predict[,1])

  GLMMadaptive_fitted = getFitted(mGLMMadaptive)
  GLMMadaptive_predict = predict(mGLMMadaptive, type = "mean_subject")
  expect_equal(GLMMadaptive_fitted, GLMMadaptive_predict)

  mmgcv_fitted = getFitted(mmgcv)
  # c() drops the 1-d array dimension of predict.gam
  mmgcv_predict = c(predict(mmgcv, type = "response", exclude = "s(group)"))
  expect_equal(mmgcv_fitted, mmgcv_predict)

})


test_that("gam/bam with offsets supplied via the offset argument (#572)", {
  set.seed(1)
  n = 200
  testData = data.frame(x = runif(n), a = runif(n, 1, 3), g = factor(sample(1:10, n, TRUE)))
  testData$y = rpois(n, testData$a * exp(1 + testData$x + rnorm(10, sd = 0.5)[testData$g]))
  m2 = mgcv::gam(y ~ s(x) + s(g, bs = "re"), offset = log(a), family = poisson, data = testData)
  m3 = mgcv::gam(y ~ s(x) + s(g, bs = "re") + offset(log(a)), family = poisson, data = testData)
  expect_equal(getFitted(m2), getFitted(m3))
  expect_error(simulateResiduals(mgcv::bam(y ~ s(x), offset = log(a), family = poisson, data = testData)), "offset")
})


test_that("bam with AR1 errors (rho) (#664, #671)", {
  set.seed(1)
  testData = data.frame(x = runif(100), start = rep(1:50, 2) == 1, w = runif(100, 0.5, 2))
  testData$y = testData$x + as.numeric(replicate(2, arima.sim(list(ar = 0.7), 50))) / sqrt(testData$w)
  r = 0.7
  fit = mgcv::bam(y ~ s(x), rho = r, AR.start = start, weights = w, data = testData)

  # covariance: rotating with it gives the standardized AR1 residuals of mgcv; simulations have this covariance
  V = getResponseCovariance(fit)
  expect_equal(forwardsolve(t(chol(V)), testData$y - fitted(fit)) * sqrt(fit$sig2), fit$std.rsd, ignore_attr = TRUE)
  expect_equal(V[50, 51], 0)
  sims = getSimulations(fit, nsim = 20000)
  expect_lt(max(abs(cov(t(sims)) - V)) / max(V), 0.05)
  expect_equal(rowMeans(sims), as.vector(fitted(fit)), tolerance = 0.05)

  # the refit uses the rho and AR.start of the fit, also if the variable was changed
  r = 0.1
  refit = getRefit(fit, testData$y)
  expect_equal(refit$AR1.rho, 0.7)
  expect_equal(refit$std.rsd, fit$std.rsd)

  # message without rotation; with rotation, no message or warning and no autocorrelation
  expect_message(res <- simulateResiduals(fit), "rotation = \"fitted\"")
  expect_lt(testTemporalAutocorrelation(res, time = 1:100, plot = FALSE)$p.value, 0.001)
  expect_silent(res <- simulateResiduals(fit, rotation = "fitted"))
  expect_gt(testTemporalAutocorrelation(res, time = 1:100, plot = FALSE)$p.value, 0.01)
  expect_silent(recalculateResiduals(res, group = rep(1:50, each = 2), rotation = "fitted"))

  # other models
  noAR = mgcv::bam(y ~ s(x), data = testData)
  expect_no_message(getSimulations(noAR, nsim = 2, mgcViz = FALSE))
  expect_error(getResponseCovariance(noAR), "AR1 errors")
  testData$count = rpois(100, 2)
  r = 0.5
  fitPoisson = mgcv::bam(count ~ s(x), family = poisson, rho = r, discrete = TRUE, data = testData)
  expect_message(getSimulations(fitPoisson, nsim = 2, mgcViz = FALSE), "only simulated for Gaussian")
  r = 0.1
  expect_equal(getRefit(fitPoisson, testData$count)$AR1.rho, 0.5)
})


test_that("mmrm models (#358)", {
  skip_if_not_installed("mmrm")
  set.seed(1)
  testData = expand.grid(visit = factor(1:4), id = factor(1:40))
  testData$time = as.numeric(testData$visit)
  testData$group = factor(ifelse(as.integer(testData$id) > 20, "A", "B"))
  testData$x = rnorm(160)
  testData$w = runif(160, 0.5, 2)
  testData$y = testData$x + rep(rnorm(40), each = 4) + rnorm(160)
  testData$y[testData$time > 1 & runif(160) < 0.15] = NA # missing visits
  testData = testData[sample(160), ] # mmrm sorts the rows

  fits = list(us = mmrm::mmrm(y ~ x + visit + us(visit | id), data = testData),
              groups = mmrm::mmrm(y ~ x + visit + ar1h(visit | group / id), data = testData, weights = testData$w),
              sp_exp = mmrm::mmrm(y ~ x + sp_exp(time | id), data = testData, weights = testData$w),
              sp_gau = mmrm::mmrm(y ~ x + sp_gau(time, w | id), data = testData),
              inFunction = (function(d, ct) mmrm::mmrm(y ~ x + visit + us(visit | id), data = d, control = ct))(testData, mmrm::mmrm_control(method = "Kenward-Roger")))
  for(fit in fits){
    # covariance: rotating with it gives the normalized residuals of mmrm; simulations have this covariance
    V = getResponseCovariance(fit)
    expect_equal(forwardsolve(t(chol(V)), residuals(fit)), residuals(fit, type = "normalized"), ignore_attr = TRUE)
    sims = getSimulations(fit, nsim = 20000)
    expect_lt(max(abs(cov(t(sims)) - V)) / max(V), 0.06)
    expect_equal(rowMeans(sims), as.vector(fitted(fit)), tolerance = 0.05)
    # refit to the observed response, with the same weights
    refit = getRefit(fit, getObservedResponse(fit))
    expect_equal(coef(refit), coef(fit), tolerance = 1e-4)
    expect_equal(as.numeric(logLik(refit)), as.numeric(logLik(fit)))
  }

  # message without rotation; with rotation, no message or warning
  expect_message(res <- simulateResiduals(fits$us), "rotation = \"fitted\"")
  expect_equal(res$nObs, sum(!is.na(testData$y)))
  expect_lt(testTemporalAutocorrelation(res, time = seq_len(res$nObs), plot = FALSE)$p.value, 0.001)
  expect_silent(res <- simulateResiduals(fits$us, rotation = "fitted"))
  expect_gt(testTemporalAutocorrelation(res, time = seq_len(res$nObs), plot = FALSE)$p.value, 0.01)
  expect_silent(recalculateResiduals(res, group = ~id, rotation = "fitted"))

  # formula predictors are in the order of the residuals
  sorted = testData[order(testData$id, testData$visit), ]
  expect_equal(getPredictor(res, ~x), sorted$x[!is.na(sorted$y)], ignore_attr = TRUE)
  expect_equal(do.call(nlme::getData, list(fits$us), envir = baseenv()), getData(fits$us)) # #676
  # vectors with one value per row of the data: only if the data are in the order of the residuals (#134)
  expect_error(getPredictor(res, testData$x), "do not have the same length")
  resSorted = simulateResiduals(mmrm::mmrm(y ~ x + visit + us(visit | id), data = sorted), n = 5, rotation = "fitted")
  expect_message(expect_equal(getPredictor(resSorted, sorted$x), sorted$x[!is.na(sorted$y)]), "one value per row")
  noData = with(testData, mmrm::mmrm(y ~ x + visit + us(visit | id)))
  res = simulateResiduals(noData, n = 5, rotation = "fitted")
  expect_equal(getPredictor(res, ~x), sorted$x[!is.na(sorted$y)], ignore_attr = TRUE)
  expect_error(getPredictor(res, ~testData$w), "mmrm sorts the rows")
  subjects = data.frame(id = factor(1:40), age = 1:40, a = 0, b = 0, c = 0) # not one value per observation
  expect_equal(getPredictor(res, ~subjects$age[match(id, subjects$id)]), as.integer(sorted$id)[!is.na(sorted$y)])
  complete = testData[!is.na(testData$y), ]
  res = simulateResiduals(mmrm::mmrm(y ~ x + visit + cs(visit | id), data = complete), n = 5, rotation = "fitted")
  expect_error(getPredictor(res, ~complete$x), "mmrm sorts the rows")
  expect_error(testDispersion(res, type = "PearsonChisq", plot = FALSE), "degrees of freedom")
  expect_s3_class(simulateResiduals(fits$us, n = 5, refit = TRUE), "DHARMa")
  # refits do not repeat the message on dropped visit levels
  threeVisits = suppressMessages(mmrm::mmrm(y ~ x + us(visit | id), data = testData[testData$time < 4, ]))
  expect_silent(getRefit(threeVisits, getObservedResponse(threeVisits)))
})


test_that("gam simulations without mgcViz work (#567)", {
  set.seed(1)
  testData = createData(sampleSize = 200, family = binomial(), binomialTrials = 20, randomEffectVariance = 0)
  m = mgcv::gam(cbind(observedResponse1, observedResponse0) ~ Environment1, family = binomial, data = testData)
  expect_equal(dim(getSimulations(m, nsim = 3, mgcViz = FALSE)), c(200, 3))
})


test_that("k/n binomial models: same residuals for proportions with weights and for cbind() if (k/n)*n is not exactly k", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d = data.frame(x = runif(200), n = 49)
  d$k = rbinom(200, 49, plogis(d$x - 3))
  d$prop = d$k / d$n
  expect_false(all(d$prop * d$n == d$k))
  weighted = list(glm = glm(prop ~ x, weights = n, family = binomial, data = d),
                  gam = mgcv::gam(prop ~ x, weights = n, family = binomial, data = d),
                  glmmTMB = glmmTMB::glmmTMB(prop ~ x, weights = n, family = binomial, data = d))
  for(i in names(weighted)){
    res = simulateResiduals(weighted[[i]], n = 50)
    expect_equal(res$observedResponse %% 1, rep(0, 200), tolerance = 0, ignore_attr = TRUE, info = i)
    resCbind = simulateResiduals(update(weighted[[i]], cbind(k, n - k) ~ x, weights = NULL), n = 50)
    expect_equal(residuals(res), residuals(resCbind), info = i)
  }
})


test_that("gam simulations: same format with and without mgcViz (#580)", {
  set.seed(1)
  n = 200
  d = data.frame(x = runif(n), N = sample(20:98, n, TRUE))
  d$k = rbinom(n, d$N, plogis(d$x))

  # k/n binomial (cbind and weights), factor response: integers, refit format
  models = list(cbind = mgcv::gam(cbind(k, N - k) ~ s(x), family = binomial, data = d),
                weights = mgcv::gam(k / N ~ s(x), weights = N, family = binomial, data = d),
                factor = mgcv::gam(factor(k > 30) ~ s(x), family = binomial, data = d))
  paths = if(requireNamespace("mgcViz", quietly = TRUE)) c(TRUE, FALSE) else FALSE
  for(i in names(models)) for(v in paths){
    sim = getSimulations(models[[i]], nsim = 10, mgcViz = v)
    expect_equal(dim(sim), c(n, 10), info = i)
    expect_true(all(sim %% 1 == 0), info = i)
    refitSim = getSimulations(models[[i]], nsim = 2, type = "refit", mgcViz = v)
    expect_equal(NROW(refitSim[[1]]), n, info = i)
    expect_equal(is.matrix(refitSim[[1]]), i == "cbind", info = i)
  }
  # one-column matrix response is not a cbind() response
  m = mgcv::gam(scale(k) ~ s(x), data = d)
  for(v in paths) expect_no_error(simulateResiduals(m, n = 3, refit = TRUE, mgcViz = v))

  # families not simulated by stats
  expect_error(getSimulations(mgcv::gam(k ~ s(x), family = mgcv::nb(), data = d), mgcViz = FALSE), "require the package mgcViz")
})


test_that("gam with several linear predictors, unsupported families (#600)", {
  skip_if_not_installed("mgcViz")
  set.seed(1)
  n = 200
  d = data.frame(x = runif(n), x2 = runif(n), a = runif(n, 1, 3))
  d$y = rnorm(n, 1 + 2 * d$x, exp(-1 + d$x2))
  # several linear predictors: fitted values are the first column (mean for gaulss)
  m = mgcv::gam(list(y ~ s(x), ~ s(x2)), family = mgcv::gaulss(), data = d)
  expect_equal(getFitted(m), predict(m, type = "response")[, 1], ignore_attr = TRUE)
  res = simulateResiduals(m, n = 50)
  expect_no_error(testDispersion(res, plot = FALSE))
  expect_error(simulateResiduals(m, refit = TRUE, n = 2), "several linear predictors")
  expect_error(simulateResiduals(mgcv::gam(list(y ~ s(x), ~ 1), offset = log(a), family = mgcv::gaulss(), data = d)), "offset")
  expect_no_error(simulateResiduals(mgcv::gam(list(y ~ s(x) + offset(log(a)), ~ 1), family = mgcv::gaulss(), data = d), n = 10))
  d$y2 = rnorm(n, d$x, 0.5)
  expect_error(simulateResiduals(mgcv::gam(list(y ~ s(x), y2 ~ s(x)), family = mgcv::mvn(d = 2), data = d)), "not supported")
})


test_that("binomial models with cbind() response: prior weights stop (#568), integer simulations (#590)", {
  set.seed(2)
  # N of 20 to 30: (k/N)*N is not always an exact integer
  testData = data.frame(x = rnorm(100), N = sample(20:30, 100, TRUE), w = 2, w1 = 1)
  testData$k = rbinom(100, testData$N, plogis(testData$x))
  expect_error(simulateResiduals(glm(cbind(k, N - k) ~ x, family = binomial, weights = w, data = testData)), "additional prior weights")
  expect_equal(dim(simulateResiduals(glm(cbind(k, N - k) ~ x, family = binomial, weights = w1, data = testData), n = 10)$simulatedResponse), c(100, 10))
  skip_if_not_installed("mgcViz")
  s = simulateResiduals(mgcv::gam(cbind(k, N - k) ~ s(x), family = binomial, data = testData), n = 10)
  expect_true(all(s$simulatedResponse %% 1 == 0))
})


test_that("getFittedResponse returns fitted values on the scale of the observed response", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("spaMM")
  skip_if_not_installed("GLMMadaptive")

  set.seed(123)
  nTrials = 20
  testData = createData(200, randomEffectVariance = 0.5, family = binomial(), binomialTrials = nTrials)
  testData$prop = testData$observedResponse1 / nTrials
  w = rep(nTrials, 200)

  # k/n binomial models, number of trials via cbind(successes, failures) or via weights
  models = list(
    glm_cbind = glm(cbind(observedResponse1, observedResponse0) ~ Environment1, data = testData, family = binomial()),
    glm_weights = glm(prop ~ Environment1, weights = w, data = testData, family = binomial()),
    gam_cbind = mgcv::gam(cbind(observedResponse1, observedResponse0) ~ s(Environment1), data = testData, family = binomial()),
    gam_weights = mgcv::gam(prop ~ s(Environment1), weights = w, data = testData, family = binomial()),
    glmer_cbind = lme4::glmer(cbind(observedResponse1, observedResponse0) ~ Environment1 + (1|group), data = testData, family = binomial()),
    glmer_weights = lme4::glmer(prop ~ Environment1 + (1|group), weights = w, data = testData, family = binomial()),
    glmmTMB_cbind = glmmTMB::glmmTMB(cbind(observedResponse1, observedResponse0) ~ Environment1 + (1|group), data = testData, family = binomial()),
    glmmTMB_weights = glmmTMB::glmmTMB(prop ~ Environment1 + (1|group), weights = w, data = testData, family = binomial()),
    glmmTMB_betabinomial = glmmTMB::glmmTMB(cbind(observedResponse1, observedResponse0) ~ Environment1, data = testData, family = glmmTMB::betabinomial()),
    spaMM_cbind = spaMM::HLfit(cbind(observedResponse1, observedResponse0) ~ Environment1 + (1|group), data = testData, family = binomial()),
    spaMM_betabin = spaMM::fitme(cbind(observedResponse1, observedResponse0) ~ Environment1 + (1|group), data = testData, family = spaMM::betabin()),
    GLMMadaptive_cbind = GLMMadaptive::mixed_model(cbind(observedResponse1, observedResponse0) ~ Environment1, random = ~ 1 |group, data = testData, family = binomial())
  )

  # Overdispersion keeps the beta-binomial fit away from the binomial boundary.
  betaData = createData(200, randomEffectVariance = 0.5, family = binomial(), binomialTrials = nTrials, overdispersion = 0.5)
  models$GLMMadaptive_betabinomial = GLMMadaptive::mixed_model(cbind(observedResponse1, observedResponse0) ~ Environment1, random = ~ 1 |group, data = betaData, family = GLMMadaptive::beta.binomial())

  # #675 (combinomial was missing from the binomial-type families); combinomial() exists since glmmTMB 1.1.15
  if(exists("combinomial", asNamespace("glmmTMB"))){
    models$glmmTMB_combinomial_cbind = glmmTMB::glmmTMB(cbind(observedResponse1, observedResponse0) ~ Environment1, data = testData, family = glmmTMB::combinomial())
    models$glmmTMB_combinomial_weights = glmmTMB::glmmTMB(prop ~ Environment1, weights = w, data = testData, family = glmmTMB::combinomial())
    expect_no_warning(simulateResiduals(models$glmmTMB_combinomial_cbind, n = 50))
    expect_equal(simulateResiduals(models$glmmTMB_combinomial_cbind, n = 50, seed = 1)$scaledResiduals,
                 simulateResiduals(models$glmmTMB_combinomial_weights, n = 50, seed = 1)$scaledResiduals)
  }

  for(i in names(models)){
    fittedResponse = getFittedResponse(models[[i]])
    # fitted proportions times number of trials
    expect_equal(fittedResponse, getFitted(models[[i]]) * nTrials, ignore_attr = TRUE, info = i)
    # same scale as the observed response (number of successes, not proportions). Loose tolerance, because predictions are unconditional on the random effects
    expect_equal(mean(fittedResponse), mean(getObservedResponse(models[[i]])), tolerance = 0.5, info = i)
  }

  # all other models: identical to getFitted
  models = list(
    bernoulli = glm(observedResponse1 > 10 ~ Environment1, data = testData, family = binomial()),
    poisson = glm(observedResponse1 ~ Environment1, data = testData, family = poisson()),
    gaussian = lm(observedResponse1 ~ Environment1, data = testData)
  )

  for(i in names(models)){
    expect_equal(getFittedResponse(models[[i]]), getFitted(models[[i]]), info = i)
  }
})


test_that("refitting to the observed response reproduces the fit (#571, #599, #621)", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("spaMM")
  set.seed(1)
  n = 60
  testData = data.frame(x = runif(n), N = sample(5:15, n, TRUE))
  testData$k = rbinom(n, testData$N, plogis(testData$x))
  testData$y = exp(1 + testData$x + rnorm(n, sd = 0.3))
  yy = rpois(n, exp(1 + testData$x))
  x = testData$x
  refitCoef = function(m, fix = coef) unlist(fix(getRefit(m, model.response(model.frame(m)))))
  m = lm(log(y) ~ x, data = testData)
  expect_equal(refitCoef(m), coef(m))
  # model fitted without data argument
  m = glm(yy ~ x, family = poisson)
  expect_equal(refitCoef(m), coef(m))
  fixTMB = function(m) glmmTMB::fixef(m)$cond
  m = glmmTMB::glmmTMB(cbind(k, N - k) ~ x, family = binomial, data = testData)
  expect_equal(refitCoef(m, fixTMB), fixTMB(m))
  # models fitted with subset, as a logical vector outside the data or as row numbers (#599)
  sel = testData$x > 0.3
  m = glm(k ~ x, family = poisson, data = testData, subset = sel)
  expect_equal(refitCoef(m), coef(m))
  m = glm(k ~ x, family = poisson, data = testData, subset = 31:60)
  expect_equal(refitCoef(m), coef(m))
  # spaMM with a transformed response
  m = spaMM::fitme(log(y) ~ x, data = testData)
  expect_equal(refitCoef(m, spaMM::fixef), spaMM::fixef(m), tolerance = 1e-6)
  # spaMM model fitted inside a function: getData() returns the stored data (#621)
  fitInFunction = function(dd) spaMM::fitme(log(y) ~ x, data = dd)
  m = fitInFunction(testData[-1, ])
  expect_equal(refitCoef(m, spaMM::fixef), spaMM::fixef(m), tolerance = 1e-6)
})

test_that("refits keep all rows of the data, for models with NA rows or subset (#601, #636)", {
  skip_if_not_installed("glmmTMB")
  set.seed(2)
  refitCoef = function(m, fix = coef) unlist(fix(getRefit(m, model.response(model.frame(m)))))
  fixTMB = function(m) glmmTMB::fixef(m)$cond
  x = runif(100); z = runif(100, 1, 3); area = runif(100, 1, 2); y = rpois(100, exp(1 + x))
  z[c(3, 7)] = NA
  # models without data: z is not in the model frame, and has more values than the model frame (#601)
  m = glm(y ~ x + log(z), family = poisson)
  expect_equal(refitCoef(m), coef(m))
  m = glm(setNames(y, rep(c("a", "b"), 50)) ~ x + log(z), family = poisson, subset = x > 0.2)
  expect_equal(refitCoef(m), coef(m))
  # without removed rows, the model frame is used, also if x was changed after fitting
  m = glm(y ~ x, family = poisson)
  x0 = x; x = x + 5
  expect_equal(refitCoef(m), coef(m))
  x = x0
  # models with data and NA rows: offset, weights and predictors outside the data (#601)
  d = data.frame(x, z, y, g = factor(rep(1:10, 10)))
  m = glm(y ~ log(z), offset = log(area), weights = area, family = poisson, data = d)
  expect_equal(refitCoef(m), coef(m))
  expect_error(getRefit(m, d$y), "one value per observation used in the fit \\(98\\)")
  m = glmmTMB::glmmTMB(y ~ log(z) + (1|g), offset = log(area), family = poisson, data = d)
  expect_equal(refitCoef(m, fixTMB), fixTMB(m))
  # terms computed on all rows, before subset and NA rows are removed (#636)
  for(f in list(y ~ poly(x, 2), y ~ scale(x) + z, y ~ splines::ns(x, 3))){
    m = glm(f, family = poisson, data = d, subset = 1:80)
    expect_equal(refitCoef(m), coef(m), info = deparse(f))
  }
  m = glmmTMB::glmmTMB(y ~ poly(x, 2) + (1|g), family = poisson, data = d, subset = 1:80)
  expect_equal(refitCoef(m, fixTMB), fixTMB(m))
  # rows are matched by name, and refits keep the order of the fit: random or reversed subset, subset by position after
  # rows of the data were removed, data sorted after fitting
  m = glm(y ~ x, family = poisson, data = d, subset = sample(100, 60))
  expect_equal(refitCoef(m), coef(m))
  m = glmmTMB::glmmTMB(y ~ x + (1|g), family = poisson, data = d, subset = 100:1)
  expect_equal(unname(residuals(getRefit(m, model.response(model.frame(m))))), unname(residuals(m)), tolerance = 1e-6)
  m = lm(y ~ x, data = d, subset = 50:100)
  d = d[-(1:5), ]
  expect_equal(refitCoef(m), coef(m))
  m = lm(y ~ x, data = d)
  d = d[order(d$x), ]
  expect_equal(residuals(getRefit(m, model.response(model.frame(m)))), residuals(m))
  # models without data and with removed rows: random subsets and variables changed after fitting are detected
  m = glm(y ~ x, family = poisson, subset = sample(100, 60))
  expect_error(refitCoef(m), "a subset that selects other rows")
  m = glm(y ~ x, family = poisson, subset = 1:60)
  x = runif(100)
  expect_error(refitCoef(m), "Values differ for: x")
})

test_that("getFixedEffects works for subclasses of merMod (e.g. lmerModLmerTest)", {
  testData = createData(sampleSize = 100, family = gaussian())
  # a subclass defined here instead of lmerTest, which is not in Suggests
  setClass("lmerModSubclass", contains = "lmerMod", where = environment())
  m = as(lme4::lmer(observedResponse ~ Environment1 + (1|group), data = testData), "lmerModSubclass")
  expect_equal(getFixedEffects(m), lme4::fixef(m))
})

test_that("refits use the data stored in the model, or stop if the data were changed after fitting (#611, #625)", {
  set.seed(1)
  testData = data.frame(x = runif(60), area = runif(60, 1, 2), f = factor(sample(letters[1:3], 60, TRUE)))
  testData$y = rpois(60, exp(1 + testData$x))
  testData$x[3] = NA
  m = glm(y ~ x + log(area) + f, offset = log(area), family = poisson, data = testData)
  newresp = model.response(model.frame(m))
  orig = testData
  # glm stores the data, which are used also if the data were changed after fitting
  testData = orig[1:50, ]
  testData$x = testData$x * 10
  expect_equal(coef(getRefit(m, newresp)), coef(m))
  # variables from the environment are checked also if the data are stored
  testData = orig
  ww = runif(60)
  m = glm(y ~ x, family = poisson, data = testData, weights = ww)
  ww = rev(ww)
  expect_error(getRefit(m, model.response(model.frame(m))), "Values differ for: \\(weights\\)")
  # lm stores no data: the data from the environment are checked
  testData = orig
  m = lm(y ~ x + log(area) + f, offset = log(area), data = testData)
  newresp = model.response(model.frame(m))
  # unchanged data, also after converting the factor to character or changing the response
  expect_equal(coef(getRefit(m, newresp)), coef(m))
  testData$f = as.character(testData$f)
  testData$y = testData$y + 1
  expect_equal(coef(getRefit(m, newresp)), coef(m))
  orig = testData
  testData = orig[1:50, ]
  expect_error(getRefit(m, newresp), "Rows used in the fit are missing")
  testData = orig; testData$x = testData$x * 10
  expect_error(getRefit(m, newresp), "Values differ for: x")
  testData = orig; testData$area = testData$area + 1
  expect_error(getRefit(m, newresp), "Values differ for: log\\(area\\)")
  # `a-b` is a name, log(area) a call, also if columns a, b and `log(area)` exist
  testData = orig; testData$`a-b` = testData$area; testData$a = 1; testData$b = 2; testData$`log(area)` = 0
  m = lm(y ~ `a-b` + log(area), data = testData)
  expect_equal(coef(getRefit(m, model.response(model.frame(m)))), coef(m))
})

test_that("formula predictors and refits use the data of the fit (#621, #622, #625)", {
  set.seed(1)
  testData = createData(sampleSize = 100, family = poisson())
  testData$f = factor(rep(c("a", "b"), 50))
  # f is not in the model, glm stores the data
  res = simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = testData))
  f = testData$f
  testData$f = sample(testData$f)
  expect_equal(getPredictor(res, ~f), f)
  # models fitted inside a function with an argument named like a function (#621)
  fitGlm = function(formula, data) glm(formula, family = poisson, data = data)
  m = fitGlm(observedResponse ~ Environment1, testData)
  expect_error(getData(m), "cannot locate the original data")
  res = simulateResiduals(m)
  expect_equal(getPredictor(res, ~Environment1), testData$Environment1)
  expect_s3_class(recalculateResiduals(res, sel = 1:50), "DHARMa")
  expect_equal(coef(getRefit(m, testData$observedResponse)), coef(m))
  fitGlmer = function(formula, df) lme4::glmer(formula, family = poisson, data = df)
  m = fitGlmer(observedResponse ~ Environment1 + (1|group), testData)
  expect_error(getData(m), "cannot locate the original data")
  expect_equal(getPredictor(simulateResiduals(m), ~Environment1), testData$Environment1)
  # models fitted without data (#622)
  y = testData$observedResponse
  x = testData$Environment1
  g = testData$group
  threshold = 0
  res = simulateResiduals(glm(y ~ x, family = poisson))
  expect_s3_class(recalculateResiduals(res, sel = 1:50), "DHARMa")
  expect_equal(recalculateResiduals(res, sel = ~x > threshold)$sel, x > 0)
  res = simulateResiduals(lme4::glmer(y ~ x + (1|g), family = poisson))
  expect_s3_class(recalculateResiduals(res, sel = 1:50), "DHARMa")
  xNA = x
  xNA[1] = NA
  res = simulateResiduals(glm(y ~ xNA, family = poisson))
  expect_warning(recalculateResiduals(res, sel = 1:50), "don't have the same length")
})

test_that("getData works for brms models with a data expression (#621)", {
  skip_on_cran()
  skip_if_not_installed("brms")
  testData = createData(sampleSize = 100, family = poisson())
  m = brms::brm(observedResponse ~ Environment1, data = testData[testData$Environment1 > 0, ], family = poisson, empty = TRUE)
  expect_equal(getData(m), testData[testData$Environment1 > 0, ])
  expect_equal(do.call(nlme::getData, list(m), envir = baseenv()), getData(m)) # #676
  fitBrms = function(formula, data) brms::brm(formula, data = data, family = poisson, empty = TRUE)
  m = fitBrms(observedResponse ~ Environment1, testData)
  expect_error(getData(m), "cannot locate the original data")
  expect_equal(getModelData(m, "Environment1")$Environment1, testData$Environment1)
  expect_error(getModelData(m, "Environment2"), "cannot locate the original data")
})


test_that("brms: unsupported models, weights and draws give clear messages (#612, #638)", {
  skip_on_cran()
  skip_if_not_installed("brms")
  set.seed(1)
  d = data.frame(x = runif(50, -1, 1), y1 = rnorm(50), y2 = rnorm(50), w = runif(50))
  d$yOrd = cut(d$x + rlogis(50), c(-Inf, -0.5, 0.5, Inf), labels = FALSE)
  d$y = rpois(50, 2)
  expect_error(checkModel(brms::brm(yOrd ~ x, family = brms::cumulative(), data = d, empty = TRUE)), "ordinal brms models are not supported")
  expect_error(checkModel(brms::brm(brms::bf(brms::mvbind(y1, y2) ~ x) + brms::set_rescor(TRUE), data = d, empty = TRUE)), "multivariate")
  # empty models: the checks run before posterior_predict(), which then fails
  m = brms::brm(y | weights(w) ~ x, family = poisson, data = d, empty = TRUE)
  expect_warning(expect_error(getSimulations(m, nsim = 2)), "prior weights")
  m = brms::brm(y ~ x, family = poisson, data = d, empty = TRUE)
  expect_error(getSimulations(m, nsim = 2, draw_ids = 1:2), "draw_ids and ndraws cannot be passed")
  expect_error(getSimulations(m, nsim = 2, ndraws = 2), "draw_ids and ndraws cannot be passed")
})

test_that("brms: censored observations are imputed from the model (#687)", {
  skip_on_cran()
  skip_if_not_installed("brms")
  set.seed(1)
  n = 400
  # all censoring types in one data set, with random limits
  createCensored = function(y, limit, width) {
    d = data.frame(y = y, y2 = y, c = "none")
    type = rep(c("right", "left", "interval", "none"), length.out = n)
    right = type == "right" & y > limit
    left = type == "left" & y <= limit
    d$c[right] = "right"; d$c[left] = "left"
    d$y[right | left] = limit[right | left]
    interval = type == "interval" & y > 0
    d$c[interval] = "interval"
    d$y2[interval] = ceiling(y[interval] / width) * width
    d$y[interval] = d$y2[interval] - width
    d
  }
  # empty models with the true model instead of posterior draws
  check = function(d, family, rTrue) {
    m = brms::brm(y | cens(c, y2) ~ 1, data = d, family = family, empty = TRUE)
    local_mocked_bindings(ndraws = function(...) 1000, .package = "brms",
                          posterior_predict = function(object, draw_ids, ...) matrix(rTrue(n * length(draw_ids)), ncol = n))
    sim = getSimulations(m, nsim = 250)
    expect_error(getSimulations(m, nsim = 250, type = "refit"), "censored responses")
    expect_message(obs <- imputeCensored(m, d$y), paste(sum(d$c != "none"), "of", n, "observations are censored"))
    expect_equal(obs[d$c == "none"], d$y[d$c == "none"])
    expect_true(all(obs[d$c == "right"] > d$y[d$c == "right"]))
    expect_true(all(obs[d$c == "left"] <= d$y[d$c == "left"]))
    interval = d$c == "interval"
    expect_true(all(obs[interval] > d$y[interval] & obs[interval] <= d$y2[interval]))
    pValues = function(obs) {
      res = createDHARMa(sim, obs, rep(mean(sim), n))
      c(testUniformity(res, plot = FALSE)$p.value, testDispersion(res, plot = FALSE)$p.value)
    }
    expect_lt(min(pValues(d$y)), 0.01)
    expect_gt(min(pValues(obs)), 0.05)
  }
  check(createCensored(rnorm(n), rnorm(n), 2), gaussian(), rnorm)
  check(createCensored(rpois(n, 3), rpois(n, 3), 4), poisson(), function(k) rpois(k, 3))

  # no simulation in the censoring region: bound of the region
  sim = matrix(c(1:9, NA), 10, 3)
  expect_equal(imputeFromRegion(c(20, 0, 5), sim, c(20, -Inf, 5), c(Inf, 0, 5.5), 1:2), c(21, 0, 5))

  d = data.frame(y = rnorm(20), c = rep(c("none", "right"), 10), t = 1:20)
  expect_error(checkModel(brms::brm(y | cens(c) ~ 1 + ar(t), data = d, empty = TRUE)), "autocorrelation terms")
  m = brms::brm(y ~ 1, data = d, empty = TRUE)
  expect_error(simulateLRT(m, m), "brms models are not supported")
})

test_that("gam: prior weights warning only if the simulations ignore them (#672)", {
  skip_if_not_installed("mgcv")
  set.seed(1)
  d = data.frame(x = runif(100), w = rep(c(1, 25), 50))
  d$y = rnorm(100, sd = 1 / sqrt(d$w))
  d$k = rpois(100, 2)
  m = mgcv::gam(y ~ s(x), data = d, weights = w)
  expect_no_warning(sims <- getSimulations(m, nsim = 200))
  # Gaussian weights are used: simulations of weight 25 vary much less
  expect_lt(mean(apply(sims[d$w == 25, ], 1, var)) / mean(apply(sims[d$w == 1, ], 1, var)), 0.2)
  m = mgcv::gam(k ~ s(x), family = poisson, data = d, weights = w)
  expect_warning(getSimulations(m, nsim = 2), "prior weights")
})

test_that("gamm()$gam and mgcv families without simulations stop with a clear message (#612)", {
  skip_if_not_installed("mgcViz")
  set.seed(1)
  d = createData(sampleSize = 100, family = poisson())
  m = mgcv::gamm(observedResponse ~ s(Environment1), random = list(group = ~1), family = poisson, data = d, verbosePQL = FALSE)
  expect_error(simulateResiduals(m$gam), "gamm4")
  expect_error(simulateResiduals(mgcv::gam(observedResponse ~ s(Environment1), family = mgcv::cpois(), data = d)), "not supported")
  yc = cbind(pmin(d$observedResponse, 5), ifelse(d$observedResponse > 5, Inf, pmin(d$observedResponse, 5)))
  expect_error(simulateResiduals(mgcv::gam(yc ~ s(Environment1), family = mgcv::cnorm(), data = d)), "not supported")
})

test_that("GEE models give a warning (#339)", {
  testData = createData(sampleSize = 50)
  m = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  class(m) = c("geeglm", "gee", class(m)) # class of geepack::geeglm, avoids a dependency on geepack
  expect_warning(expect_warning(checkModel(m), "GEE models are not supported"), "not in class of supported models")
})
