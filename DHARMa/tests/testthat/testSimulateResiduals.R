
test_that("Rotation of residuals works", {

  testData = createData(family = gaussian())
  fittedModel <- lm(observedResponse ~ Environment1 , data = testData)

  expect_no_error(res1 <- simulateResiduals(fittedModel))
  expect_no_error(res2 <- simulateResiduals(fittedModel,
                                    rotation = diag(x = rep(1,100))))
  expect_equal(res1$scaledResiduals, res2$scaledResiduals)

  expect_no_error(res3 <- recalculateResiduals(res1, group = testData$group))
  expect_no_error(res4 <- recalculateResiduals(res2, group = testData$group,
                              rotation = diag(x = rep(1,10))))
  expect_equal(res3$scaledResiduals, res4$scaledResiduals)

})


test_that("Conditional, unconditional and user-specified simulations work for lme4", {

  testData = createData(family = gaussian())
  fittedModel <- lme4::lmer(observedResponse ~ Environment1 + (1|group), data = testData)

  expect_no_error(res1 <- simulateResiduals(fittedModel, simulateREs = "conditional"))
  expect_no_error(res2 <- simulateResiduals(fittedModel, simulateREs = "unconditional"))
  expect_no_error(res3 <- simulateResiduals(fittedModel, simulateREs = "user-specified"))
  expect_no_error(res4 <- simulateResiduals(fittedModel, simulateREs = "user-specified", re.form = ~(1|group)))

  expect_equal(residuals(res1), residuals(res4))
  expect_equal(residuals(res2), residuals(res3))

})


test_that("Conditional, unconditional and user-specified simulations work for spaMM", {
  skip_if_not_installed("spaMM")

  testData = createData(family = gaussian())
  fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 + (1|group), data = testData)

  expect_no_error(res1 <- simulateResiduals(fittedModel, simulateREs = "conditional"))
  expect_no_error(res2 <- simulateResiduals(fittedModel, simulateREs = "unconditional"))
  expect_no_error(res3 <- simulateResiduals(fittedModel, simulateREs = "user-specified"))
  expect_no_error(res4 <- simulateResiduals(fittedModel, simulateREs = "user-specified", re.form = ~(1|group)))

  expect_equal(residuals(res1), residuals(res4))
  expect_equal(residuals(res2), residuals(res3))

})


test_that("Conditional, unconditional and user-specified simulations work for glmmTMB", {
  skip_if_not_installed("glmmTMB")

  testData = createData(family = gaussian())
  fittedModel <- glmmTMB::glmmTMB(observedResponse ~ Environment1 + (1|group), data = testData)

  expect_no_error(res1 <- simulateResiduals(fittedModel, simulateREs = "conditional"))
  expect_no_error(res2 <- simulateResiduals(fittedModel, simulateREs = "unconditional"))
  expect_no_error(res3 <- simulateResiduals(fittedModel, simulateREs = "user-specified"))
  expect_error(res4 <- simulateResiduals(fittedModel, simulateREs = "user-specified", re.form = ~(1|group)))

  expect_equal(residuals(res2), residuals(res3))

})


test_that("Conditional, unconditional and user-specified simulations work for GLMMadaptive", {
  skip_if_not_installed("GLMMadaptive")

  testData = createData(family = binomial())
  fittedModel <- GLMMadaptive::mixed_model(fixed = observedResponse ~ Environment1, random = ~1|group, data = testData, family = binomial)

  expect_no_error(res1 <- simulateResiduals(fittedModel, simulateREs = "conditional"))
  expect_no_error(res2 <- simulateResiduals(fittedModel, simulateREs = "unconditional"))
  expect_no_error(res3 <- simulateResiduals(fittedModel, simulateREs = "user-specified"))

  expect_equal(residuals(res1), residuals(res3))
  expect_error(expect_equal(residuals(res2), residuals(res3)))
  expect_error(expect_equal(residuals(res1), residuals(res2)))

})


test_that("Simulations work for mgcv::gam", {

  testData = createData(family = gaussian())
  fittedModel <- mgcv::gam(observedResponse ~ s(Environment1) + s(group, bs = "re"), data = testData)

  expect_no_error(res1 <- simulateResiduals(fittedModel, simulateREs = "conditional"))
  expect_warning(res2 <- simulateResiduals(fittedModel, simulateREs = "unconditional"))
  expect_no_error(res3 <- simulateResiduals(fittedModel, simulateREs = "user-specified"))

})


test_that("refit = TRUE: k/n binomial residuals are on the scale of the number of successes (#598)", {

  set.seed(1)
  testData = data.frame(x = runif(50), N = sample(5:15, 50, replace = TRUE))
  testData$k = rbinom(50, testData$N, 0.5)
  fittedModel <- glm(cbind(k, N - k) ~ x, family = binomial, data = testData)
  res = simulateResiduals(fittedModel, n = 10, refit = TRUE)
  expect_equal(res$fittedResiduals, residuals(fittedModel, type = "response") * testData$N, ignore_attr = TRUE)

  testData$p = testData$k / testData$N
  fittedModel2 <- glm(p ~ x, family = binomial, weights = N, data = testData)
  res2 = simulateResiduals(fittedModel2, n = 10, refit = TRUE)
  expect_equal(res2$fittedResiduals, res$fittedResiduals)
  expect_true(res2$integerResponse)
})


test_that("integerResponse is detected from the simulations; beta-binomial names count as binomial (#620)", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("GLMMadaptive")

  testData = createData(sampleSize = 100, family = poisson())
  fittedModel = glmmTMB::glmmTMB(observedResponse ~ Environment1, family = glmmTMB::nbinom12, data = testData)
  expect_true(simulateResiduals(fittedModel, n = 10)$integerResponse)
  expect_false(simulateResiduals(fittedModel, n = 10, integerResponse = FALSE)$integerResponse)
  fittedModel = glm(observedResponse ~ Environment1, family = Gamma(link = "log"), data = testData[testData$observedResponse > 0, ])
  expect_false(simulateResiduals(fittedModel, n = 10)$integerResponse)

  testData = createData(sampleSize = 100, family = binomial(), binomialTrials = 10, overdispersion = 0.5)
  fittedModel = GLMMadaptive::mixed_model(cbind(observedResponse1, observedResponse0) ~ Environment1, random = ~ 1 | group, data = testData, family = GLMMadaptive::beta.binomial())
  expect_no_warning(simulateResiduals(fittedModel, n = 10))
})


test_that("GLMMadaptive beta-binomial simulations respect trial totals (#565)", {
  skip_if_not_installed("GLMMadaptive")
  set.seed(123)
  testData = data.frame(x = rnorm(200), group = factor(rep(1:20, each = 10)))
  mu = plogis(0.3 + 0.5 * testData$x + rnorm(20, sd = 0.5)[testData$group])
  prob = rbeta(200, mu * 10, (1 - mu) * 10)

  for(trials in list(rep(20, 200), rep(1:20, 10))){
    testData$k = rbinom(200, trials, prob)
    testData$N = trials
    fittedModel = GLMMadaptive::mixed_model(cbind(k, N - k) ~ x, random = ~ 1 | group,
                                          data = testData, family = GLMMadaptive::beta.binomial())
    expect_true(fittedModel$converged)
    expect_no_warning(res <- simulateResiduals(fittedModel, n = 20))
    expect_equal(dim(res$simulatedResponse), c(200, 20))
    expect_equal(res$observedResponse, testData$k, ignore_attr = TRUE)
    expect_true(all(res$simulatedResponse >= 0 & res$simulatedResponse <= trials))
    expect_true(all(res$simulatedResponse %% 1 == 0))
    expect_true(any(res$simulatedResponse > 1))
  }

  binomialModel = GLMMadaptive::mixed_model(cbind(k, N - k) ~ x, random = ~ 1 | group,
                                           data = testData, family = binomial())
  expect_no_warning(simulateResiduals(binomialModel, n = 10))
})


test_that("refit = TRUE works for GLMMadaptive models with a cbind() response (#655)", {
  skip_if_not_installed("GLMMadaptive")
  set.seed(123)
  testData = createData(sampleSize = 100, family = binomial(), binomialTrials = 10, overdispersion = 0.5)
  models = list(
    binomial = GLMMadaptive::mixed_model(cbind(observedResponse1, observedResponse0) ~ Environment1, random = ~ 1 | group,
                                         data = testData, family = binomial()),
    betabinomial = GLMMadaptive::mixed_model(cbind(observedResponse1, observedResponse0) ~ Environment1, random = ~ 1 | group,
                                             data = testData, family = GLMMadaptive::beta.binomial())
  )
  for(i in names(models)){
    expect_equal(getResiduals(models[[i]]), testData$observedResponse1 / 10 - fitted(models[[i]], type = "subject_specific"), info = i)
    expect_no_warning(res <- simulateResiduals(models[[i]], n = 5, refit = TRUE))
    expect_false(anyNA(res$refittedResiduals), info = i)
    expect_true(all(res$simulatedResponse >= 0 & res$simulatedResponse <= 10 & res$simulatedResponse %% 1 == 0), info = i)
    expect_true(any(res$simulatedResponse > 1), info = i)
  }
})


test_that("simulateResiduals and recalculateResiduals: matched method, refit = TRUE with method and rotation (#589)", {
  testData = createData(sampleSize = 50, family = poisson(), randomEffectVariance = 0)
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  simulationOutput = simulateResiduals(fittedModel, n = 10)
  expect_equal(simulationOutput$method, "PIT")
  expect_equal(recalculateResiduals(simulationOutput, group = testData$group)$method, "PIT")
  expect_message(simulationOutput <- simulateResiduals(fittedModel, n = 5, refit = TRUE, method = "PIT"), "traditional")
  expect_error(simulateResiduals(fittedModel, refit = TRUE, rotation = "estimated"), "refit = TRUE")
  grouped = recalculateResiduals(simulationOutput, group = testData$group, method = "PIT")
  expect_equal(grouped$method, "traditional")
  expect_equal(grouped$scaledResiduals, recalculateResiduals(simulationOutput, group = testData$group, method = "traditional")$scaledResiduals)
  expect_error(recalculateResiduals(simulationOutput, group = testData$group, rotation = "estimated"), "rotation")
})


test_that("refit = TRUE: simulatedResponse on the scale of observedResponse, also after grouping (#632, #610)", {

  set.seed(1)
  testData = data.frame(x = runif(200), group = factor(rep(1:20, 10)))
  testData$k = rbinom(200, 10, plogis(2 + testData$x))
  testData$p = testData$k / 10
  fittedModels = list(glm(cbind(k, 10 - k) ~ x, family = binomial, data = testData),
                      glm(p ~ x, family = binomial, weights = rep(10, 200), data = testData))
  for(fittedModel in fittedModels){
    res = simulateResiduals(fittedModel, n = 50, refit = TRUE)
    expect_equal(res$simulatedResponse, simulateResiduals(fittedModel, n = 50)$simulatedResponse, ignore_attr = TRUE)
    expect_lt(abs(testGeneric(res, summary = mean, plot = FALSE)$statistic - 1), 0.01)
    grouped = recalculateResiduals(res, group = testData$group)
    expect_equal(dim(grouped$simulatedResponse), c(20, 50))
    expect_gt(testGeneric(grouped, summary = mean, plot = FALSE)$p.value, 0.05)
  }
})


test_that("k/n binomial: fittedPredictedResponse is the expected number of successes (#502)", {

  set.seed(1)
  testData = data.frame(x = runif(200), N = sample(c(2, 5, 50), 200, replace = TRUE), group = factor(rep(1:20, 10)))
  testData$k = rbinom(200, testData$N, plogis(testData$x + rnorm(200))) # overdispersed
  fittedModels = list(glm(cbind(k, N - k) ~ x, family = binomial, data = testData),
                      glm(k / N ~ x, family = binomial, weights = N, data = testData))
  for(fittedModel in fittedModels){
    expected = fitted(fittedModel) * testData$N
    res = simulateResiduals(fittedModel, n = 10)
    expect_equal(res$fittedPredictedResponse, expected, ignore_attr = TRUE)
    expect_gt(testDispersion(res, plot = FALSE)$statistic, 2)
    grouped = recalculateResiduals(res, group = testData$group)
    expect_equal(grouped$fittedPredictedResponse, as.vector(tapply(expected, testData$group, sum)))
    expect_gt(testDispersion(grouped, plot = FALSE)$statistic, 2)
    res = simulateResiduals(fittedModel, n = 3, refit = TRUE)
    expect_equal(rowMeans(res$refittedPredictedResponse), expected, tolerance = 0.2, ignore_attr = TRUE)
  }
})

test_that("seed: same residuals in fresh sessions and with extra random draws (#630, #496)", {
  fittedModel = glm(carb ~ wt, family = poisson, data = mtcars)

  # no random state, as in a fresh R session (#630)
  if(exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
  res = residuals(simulateResiduals(fittedModel, n = 50))
  expect_false(exists(".Random.seed", envir = globalenv()))
  runif(1)
  expect_equal(residuals(simulateResiduals(fittedModel, n = 50)), res)

  # extra random draws after the simulations and refits do not change the residuals (#496)
  resRefit = residuals(simulateResiduals(fittedModel, n = 10, refit = TRUE))
  getSimulationsOrig = getSimulations
  getRefitOrig = getRefit
  local_mocked_bindings(getSimulations = function(...) {x = getSimulationsOrig(...); runif(100); x},
                        getRefit = function(...) {x = getRefitOrig(...); runif(3); x})
  expect_equal(residuals(simulateResiduals(fittedModel, n = 50)), res)
  expect_equal(residuals(simulateResiduals(fittedModel, n = 10, refit = TRUE)), resRefit)
})


test_that("rotation = \"estimated\": residuals uniform also with few simulations (#664)", {
  # observation and simulations from the same multivariate normal distribution
  set.seed(1)
  n = 30
  L = t(chol(0.7^abs(outer(1:n, 1:n, "-")) + 0.5 * diag(n)))
  res = replicate(100, {
    sims = L %*% matrix(rnorm(n * 40), n)
    suppressMessages(getQuantile(sims, as.vector(L %*% rnorm(n)), integerResponse = FALSE, rotation = "estimated"))
  })
  # residuals are uniform on (0, 1) (variance 1 / 12); covariance estimated from the simulations only gave 0.13 here
  expect_equal(var(as.vector(res)), 1 / 12, tolerance = 0.05)
  expect_equal(mean(res), 0.5, tolerance = 0.02)
  expect_message(getQuantile(L %*% matrix(rnorm(n * 40), n), rnorm(n), integerResponse = FALSE, rotation = "estimated"), "fewer than 5 simulations per residual")
  expect_no_message(getQuantile(L %*% matrix(rnorm(n * 150), n), rnorm(n), integerResponse = FALSE, rotation = "estimated"))
  expect_error(getQuantile(L %*% matrix(rnorm(n * 10), n), rnorm(n), integerResponse = FALSE, rotation = diag(n - 1)), "one row and one column per residual")
  expect_error(getQuantile(L %*% matrix(rnorm(n * 10), n), rnorm(n), integerResponse = FALSE, rotation = "fitted"), "only available in simulateResiduals")
  # degenerate covariance (#664)
  infCov = diag(n); infCov[1, 2] = infCov[2, 1] = Inf
  expect_error(getQuantile(L %*% matrix(rnorm(n * 10), n), rnorm(n), integerResponse = FALSE, rotation = infCov), "degenerate.*Inf, NaN or NA.*rotation = \"estimated\"")
  nanCov = diag(n); nanCov[3, 3] = NaN
  expect_error(getQuantile(L %*% matrix(rnorm(n * 10), n), rnorm(n), integerResponse = FALSE, rotation = nanCov), "Inf, NaN or NA")
  singularCov = matrix(1, n, n) # correlation 1
  expect_error(getQuantile(L %*% matrix(rnorm(n * 10), n), rnorm(n), integerResponse = FALSE, rotation = singularCov), "degenerate.*not positive definite")
})


test_that("getResponseCovariance for glmmTMB and rotation = \"fitted\" (#664)", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  testData = data.frame(g = factor(rep(1:3, each = 10)), times = factor(rep(1:10, 3)), x = runif(30),
                        site = factor(sample(1:4, 30, replace = TRUE)))
  latent = rnorm(30, sd = 0.7)
  testData$y = testData$x + latent + rnorm(30, sd = 0.5)
  testData$count = rpois(30, exp(1 + testData$x + latent))

  # Gaussian: Z G Z' + sigma^2 I, with Z G Z' built from VarCorr()
  fit = glmmTMB::glmmTMB(y ~ x + ar1(times + 0 | g) + (1 | site), data = testData)
  vc = glmmTMB::VarCorr(fit)$cond
  Zsite = model.matrix(~ site - 1, testData)
  expected = kronecker(diag(3), unname(as.matrix(vc$g))) + Zsite %*% (vc$site[1, 1] * diag(4)) %*% t(Zsite) +
    glmmTMB::sigma(fit)^2 * diag(30)
  expect_equal(getResponseCovariance(fit), unname(expected), tolerance = 1e-8)

  # Poisson: log-normal moments, and agreement with the covariance of unconditional simulations
  fit = glmmTMB::glmmTMB(count ~ x + ar1(times + 0 | g), family = poisson, data = testData)
  V = getResponseCovariance(fit)
  S = kronecker(diag(3), unname(as.matrix(glmmTMB::VarCorr(fit)$cond$g)))
  m = exp(predict(fit, re.form = NA) + diag(S) / 2)
  expect_equal(V, outer(m, m) * (exp(S) - 1) + diag(m), tolerance = 1e-8, ignore_attr = TRUE)
  sims = getSimulations(fit, nsim = 20000, simulateREs = "unconditional")
  expect_lt(max(abs(cov(t(sims)) - V)) / max(V), 0.1)

  # rotation = "fitted" is the same as the matrix
  res1 = simulateResiduals(fit, simulateREs = "unconditional", rotation = "fitted")
  res2 = simulateResiduals(fit, simulateREs = "unconditional", rotation = V)
  expect_equal(residuals(res1), residuals(res2))
  expect_warning(simulateResiduals(fit, rotation = "fitted"), "simulateREs = \"unconditional\"")

  # recalculateResiduals: covariance of the group sums
  grouped1 = recalculateResiduals(res1, group = testData$times, rotation = "fitted")
  A = t(model.matrix(~ times - 1, testData))
  grouped2 = recalculateResiduals(res1, group = testData$times, rotation = A %*% V %*% t(A))
  expect_equal(residuals(grouped1), residuals(grouped2))
  expect_error(recalculateResiduals(res1, group = testData$times, aggregateBy = mean, rotation = "fitted"), "aggregateBy = sum")
  # the rotation is not taken over: message if it is not given again
  expect_true(res1$rotated)
  expect_true(grouped1$rotated)
  expect_message(grouped3 <- recalculateResiduals(res1, group = testData$times), "rotation is not given")
  expect_false(grouped3$rotated)
  expect_no_message(recalculateResiduals(grouped1, group = testData$times, rotation = "fitted"))
  # also for an unrotated object that was rotated by recalculateResiduals()
  resU0 = simulateResiduals(fit, simulateREs = "unconditional")
  expect_message(recalculateResiduals(recalculateResiduals(resU0, rotation = "fitted"), group = testData$times), "rotation is not given")
  # without group and sel, the rotation is applied as well (previously ignored)
  resU = simulateResiduals(fit, simulateREs = "unconditional")
  expect_false(resU$rotated)
  expect_no_message(recalculateResiduals(resU, group = testData$times))
  expect_false(isTRUE(all.equal(residuals(recalculateResiduals(resU, rotation = V)), residuals(resU))))
  expect_false(isTRUE(all.equal(residuals(recalculateResiduals(resU, rotation = V)), residuals(recalculateResiduals(resU, group = 1:30)))))
  resCreate = createDHARMa(sims[, 1:50], testData$count, integerResponse = TRUE)
  expect_error(recalculateResiduals(resCreate, group = testData$times, rotation = "fitted"), "requires a fitted model")

  # na.action = na.exclude: observations with NA response are excluded
  testData$countNA = testData$count
  testData$countNA[5] = NA
  fitNA = glmmTMB::glmmTMB(countNA ~ x + ar1(times + 0 | g), family = poisson, data = testData, na.action = na.exclude)
  expect_equal(dim(getResponseCovariance(fitNA)), c(29, 29))
  expect_no_error(simulateResiduals(fitNA, n = 10, simulateREs = "unconditional", rotation = "fitted"))

  # propto: conditional simulations fall back to unconditional with a message
  skip_if_not_installed("ape")
  tree = ape::rcoal(30)
  C = ape::vcv(tree)
  testData$sp = factor(rownames(C), levels = rownames(C))
  testData$dummy = factor(1)
  testData$yPhylo = testData$x + as.numeric(t(chol(C)) %*% rnorm(30)) + rnorm(30, sd = 0.3)
  fit = glmmTMB::glmmTMB(yPhylo ~ x + propto(0 + sp | dummy, C), data = testData)
  expect_message(simulateResiduals(fit, n = 10), "propto")
  # refit finds the matrix C in the environment of the model, not stats::C
  expect_equal(glmmTMB::fixef(getRefit(fit, testData$yPhylo))$cond, glmmTMB::fixef(fit)$cond, tolerance = 1e-4)
  expect_no_error(getPartialRefit(fit, testData$yPhylo)) # also for refits with fixed parameters
  expect_no_message(res <- simulateResiduals(fit, n = 10, simulateREs = "unconditional", rotation = "fitted"))

  # unsupported models
  testData$bin = rbinom(30, 1, 0.5)
  fit = glmmTMB::glmmTMB(bin ~ x + ar1(times + 0 | g), family = binomial, data = testData)
  expect_error(getResponseCovariance(fit), "not supported")
  fit = glmmTMB::glmmTMB(count ~ x, ziformula = ~1, family = poisson, data = testData)
  expect_error(getResponseCovariance(fit), "zero-inflation")
  expect_error(getResponseCovariance(lm(y ~ x, data = testData)), "not implemented")
})


test_that("refit = TRUE: failed refits are not counted as duplicate parameter estimates (#592)", {
  set.seed(1)
  testData = createData(sampleSize = 50, family = poisson())
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  originalRefit = getRefit
  i = 0
  local_mocked_bindings(getRefit = function(object, newresp, ...) {
    i <<- i + 1
    if(i %% 3 == 0) stop("refit failed")
    originalRefit(object, newresp, ...)
  })
  warnings = character()
  withCallingHandlers(res <- simulateResiduals(fittedModel, n = 12, refit = TRUE),
                      warning = function(w) {warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")})
  expect_equal(sum(is.na(colSums(res$refittedFixedEffects))), 4)
  expect_true(any(grepl("produced an error", warnings)))
  expect_false(any(grepl("duplicate", warnings)))
})


test_that("models with covariance structures: detection and one-time message (#664)", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  testData = data.frame(g = factor(rep(1:2, each = 10)), times = factor(rep(1:10, 2)), x = runif(20),
                        site = factor(rep(1:5, 4)), time = rep(1:10, 2))
  testData$y = testData$x + rnorm(20)
  fitAR = glmmTMB::glmmTMB(y ~ x + ar1(times + 0 | g), data = testData)
  fitRE = glmmTMB::glmmTMB(y ~ x + (1 | site), data = testData)
  expect_equal(getCovarianceStructures(fitAR), "ar1")
  expect_equal(getCovarianceStructures(fitRE), character(0))
  expect_equal(getCovarianceStructures(lm(y ~ x, data = testData)), character(0))
  if(requireNamespace("lme4") && packageVersion("lme4") >= "2.0")
    expect_equal(getCovarianceStructures(suppressWarnings(lme4::lmer(y ~ x + ar1(0 + times | g) + (1 | site), data = testData))), "ar1")
  if(requireNamespace("spaMM"))
    expect_equal(getCovarianceStructures(spaMM::fitme(y ~ x + AR1(1 | time %in% g) + (1 | site), data = testData)), "AR1")

  oldState = covarianceMessageState$shown
  on.exit(covarianceMessageState$shown <- oldState)
  covarianceMessageState$shown = FALSE
  expect_no_message(simulateResiduals(fitRE, n = 10))
  expect_no_message(simulateResiduals(fitAR, n = 10, simulateREs = "unconditional", rotation = "fitted"))
  expect_message(simulateResiduals(fitAR, n = 10), "covariance structure \\(ar1\\)")
  expect_no_message(simulateResiduals(fitAR, n = 10)) # once per session
})


test_that("testRotatedBootstrap (experimental, #664)", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  testData = data.frame(g = factor(rep(1:2, each = 20)), times = factor(rep(1:20, 2)), time = 1:40, x = runif(40))
  testData$y = testData$x + rnorm(40)
  fit = glmmTMB::glmmTMB(y ~ x + ar1(times + 0 | g), data = testData)
  out = testRotatedBootstrap(fit, function(res) testTemporalAutocorrelation(res, time = testData$time, plot = FALSE), nBoot = 4, n = 50)
  expect_s3_class(out, "htest")
  expect_equal(out$failedRefits + length(out$bootStatistics), 4)
  expect_true(out$p.value > 0 && out$p.value <= 1)
  # the p-value counts the observed statistic as one bootstrap draw
  pGreater = (1 + sum(out$bootStatistics >= out$statistic)) / (1 + length(out$bootStatistics))
  pLess = (1 + sum(out$bootStatistics <= out$statistic)) / (1 + length(out$bootStatistics))
  expect_equal(out$p.value, min(1, 2 * min(pGreater, pLess)))
})


test_that("getResponseCovariance for lme4, spaMM and phylolm (#664)", {
  set.seed(2)
  testData = data.frame(g = factor(rep(1:3, each = 8)), timeF = factor(rep(1:8, 3)), time = rep(1:8, 3), x = runif(24),
                        site = factor(sample(1:4, 24, replace = TRUE)))
  latent = as.vector(unlist(lapply(1:3, function(i) arima.sim(list(ar = 0.7), 8, sd = sqrt(1 - 0.49)))))
  testData$y = testData$x + latent + rnorm(24, sd = 0.5)
  testData$count = rpois(24, exp(1 + testData$x + 0.7 * latent))

  if(requireNamespace("lme4") && packageVersion("lme4") >= "2.0"){
    # Gaussian: VarCorr blocks + sigma^2 I
    fit = suppressWarnings(lme4::lmer(y ~ x + ar1(0 + timeF | g) + (1 | site), data = testData))
    vc = lme4::VarCorr(fit)
    Zsite = model.matrix(~ site - 1, testData)
    expected = kronecker(diag(3), unname(as.matrix(vc$g))) + vc$site[1, 1] * Zsite %*% t(Zsite) + sigma(fit)^2 * diag(24)
    expect_equal(getResponseCovariance(fit), unname(expected), tolerance = 1e-6)
    res = simulateResiduals(fit, n = 50, simulateREs = "unconditional", rotation = "fitted")
    expect_equal(residuals(res), residuals(simulateResiduals(fit, n = 50, simulateREs = "unconditional", rotation = getResponseCovariance(fit))))
    # Poisson: agreement with unconditional simulations
    fit = lme4::glmer(count ~ x + ar1(0 + timeF | g), family = poisson, data = testData)
    V = getResponseCovariance(fit)
    expect_lt(max(abs(cov(t(getSimulations(fit, nsim = 20000, simulateREs = "unconditional"))) - V)) / max(V), 0.15)
  }

  skip_if_not_installed("spaMM")
  fit = spaMM::fitme(y ~ x + AR1(1 | time %in% g), data = testData)
  V = getResponseCovariance(fit)
  expect_lt(max(abs(cov(t(getSimulations(fit, nsim = 20000, simulateREs = "unconditional"))) - V)) / max(V), 0.1)
  fit = spaMM::fitme(count ~ x + AR1(1 | time %in% g), family = poisson, data = testData)
  V = getResponseCovariance(fit)
  expect_lt(max(abs(cov(t(getSimulations(fit, nsim = 20000, simulateREs = "unconditional"))) - V)) / max(V), 0.15)

  skip_if_not_installed("phylolm")
  # phylolm: covariance gives the log-likelihood of the fit; the tree is found if the model was fitted inside a function
  fitInside = function(model){
    phyTree = ape::rcoal(24)
    phyData = data.frame(x = rnorm(24), row.names = phyTree$tip.label)
    phyData$y = phyData$x + phylolm::rTrait(1, phyTree)[rownames(phyData)]
    phylolm::phylolm(y ~ x, data = phyData[sample(24), ], phy = phyTree, model = model)
  }
  for(model in c("BM", "OUfixedRoot", "OUrandomRoot", "lambda", "EB")){
    fit = fitInside(model)
    V = getResponseCovariance(fit)
    r = fit$y - fit$fitted.values
    ll = -0.5 * (24 * log(2 * pi) + as.numeric(determinant(V)$modulus) + sum(r * solve(V, r)))
    expect_equal(ll, as.numeric(logLik(fit)), tolerance = 1e-6)
  }
  expect_no_warning(simulateResiduals(fitInside("lambda"), n = 50, rotation = "fitted"))
})
