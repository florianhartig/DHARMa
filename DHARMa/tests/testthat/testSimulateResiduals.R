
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
  expect_no_warning(res3 <- simulateResiduals(fittedModel, simulateREs = "user-specified"))
  expect_warning(res4 <- simulateResiduals(fittedModel, simulateREs = "user-specified", re.form = ~(1|group)), "formula in re.form gives misleading residuals")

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


test_that("k/n binomial residuals are on the scale of the number of successes, with and without refit (#598, #680)", {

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

  res0 = simulateResiduals(fittedModel, n = 10)
  expect_equal(res0$fittedResiduals, res$fittedResiduals)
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
  # small continuous values are not integers
  expect_false(isIntegerValued(c(1e-8, 3e-7)))
  expect_true(isIntegerValued(c(0, 0)))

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
  expect_equal(anyDuplicated(names(grouped)), 0)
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
  # REML fits, with offset and a predictor that is dropped: predict(re.form = NA) does not give the fixed effects (glmmTMB issue 983)
  set.seed(1)
  dataREML = data.frame(g = factor(rep(1:10, each = 6)), x = runif(60))
  dataREML$count = rpois(60, exp(1 + 2 * dataREML$x + rnorm(10)[dataREML$g]))
  fitREML = suppressMessages(glmmTMB::glmmTMB(count ~ x + I(2 * x) + offset(x) + (1 | g), family = poisson, data = dataREML, REML = TRUE))
  simsREML = getSimulations(fitREML, nsim = 20000, simulateREs = "unconditional")
  expect_equal(diag(getResponseCovariance(fitREML)), apply(simsREML, 1, var), tolerance = 0.15, ignore_attr = TRUE)
  # dropped predictor with the same column name as another one (trt1): fixef() returns 0
  dataREML$trt = factor(rep(0:1, 30)); dataREML$trt1 = rep(0:1, 30)
  fit1 = glmmTMB::glmmTMB(count ~ x + trt + (1 | g), family = poisson, data = dataREML)
  fit2 = suppressMessages(glmmTMB::glmmTMB(count ~ x + trt + trt1 + (1 | g), family = poisson, data = dataREML))
  expect_equal(getResponseCovariance(fit2), getResponseCovariance(fit1), tolerance = 1e-6)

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


test_that("glmmTMB: which random effects are kept in conditional simulations (#700)", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d = data.frame(g = factor(rep(1:10, each = 30)))
  re = seq(-2, 2, length.out = 10)[d$g]
  d$count = rpois(300, 3) * rbinom(300, 1, plogis(re))
  d$y = rnorm(300)
  zerosPerGroup = function(...) tapply(rowMeans(getSimulations(fitZi, nsim = 100, ...) == 0), d$g, mean)
  controls = list(glmmTMB::glmmTMBControl())
  if("use_rtmb" %in% names(formals(glmmTMB::glmmTMBControl)) && nzchar(system.file(package = "RTMB"))) controls[[2]] = glmmTMB::glmmTMBControl(use_rtmb = TRUE)

  for(control in controls){
    fitZi = glmmTMB::glmmTMB(count ~ 1, ziformula = ~ 1 + (1 | g), family = poisson, data = d, control = control)
    before = fitZi$obj$env$data
    expect_gt(cor(zerosPerGroup(), tapply(d$count == 0, d$g, mean)), 0.9)
    # the model object is restored, also the copy of the data used by RTMB
    expect_identical(fitZi$obj$env$data, before)
    if(!is.null(fitZi$obj$env$rtmb_data_env)) expect_identical(fitZi$obj$env$rtmb_data_env$d, before)
    # unconditional: no differences between groups
    expect_lt(diff(range(zerosPerGroup(simulateREs = "unconditional"))), 0.3)
  }

  # structures without conditional simulations: unconditional simulations with a message, in all parts of the model
  d$dummy = 1
  d$t = factor(rep(1:3, 100))
  C = diag(0.5, 10) + 0.5
  dimnames(C) = list(1:10, 1:10)
  fit = suppressWarnings(glmmTMB::glmmTMB(count ~ 1, ziformula = ~ 1 + propto(0 + g | dummy, C), family = poisson, data = d))
  expect_message(getSimulations(fit), "propto")
  fit = suppressWarnings(glmmTMB::glmmTMB(count ~ 1, ziformula = ~ 1 + cs(0 + t | g), family = poisson, data = d))
  expect_message(getSimulations(fit), "certain")
  if(packageVersion("glmmTMB") >= "1.1.14"){
    # meta-analysis: the study effects are kept, the known sampling error in equalto() is re-simulated
    meta = data.frame(study = factor(rep(1:10, each = 4)), obs = factor(1:40), dummy = 1)
    meta$y = seq(-3, 3, length.out = 10)[meta$study] + rnorm(40, sd = 0.5)
    V = diag(0.25, 40)
    dimnames(V) = list(1:40, 1:40)
    fit = suppressWarnings(glmmTMB::glmmTMB(y ~ 1 + (1 | study) + equalto(0 + obs | dummy, V), dispformula = ~0, data = meta))
    expect_no_message({sims = getSimulations(fit, nsim = 200)})
    expect_gt(cor(rowMeans(sims), ave(meta$y, meta$study)), 0.95)
    expect_equal(mean(apply(sims, 1, sd)), 0.5, tolerance = 0.1)
  }
  # random effects in dispformula are always re-simulated
  fit = suppressWarnings(glmmTMB::glmmTMB(y ~ 1, dispformula = ~ 1 + (1 | g), data = transform(d, y = y * exp(re))))
  sims = lapply(c("conditional", "unconditional"), function(x){ set.seed(1); getSimulations(fit, nsim = 5, simulateREs = x) })
  expect_identical(sims[[1]], sims[[2]])
  # rr() terms were simulated without their loadings
  fit = suppressWarnings(glmmTMB::glmmTMB(y ~ rr(0 + t | g, 1), data = d))
  expect_message(getSimulations(fit), "rr()", fixed = TRUE)
  # smooth terms are always re-simulated, in all parts of the model
  d$x = rnorm(300)
  assign("d", d, envir = globalenv()) # predict() of glmmTMB does not find local data for models with smooth terms
  on.exit(rm("d", envir = globalenv()))
  fit = suppressWarnings(glmmTMB::glmmTMB(y ~ s(x), data = d))
  expect_warning(simulateResiduals(fit, n = 10), "smooth terms")
  expect_warning(simulateResiduals(fit, n = 2, refit = TRUE), "smooth terms")
  fit = suppressWarnings(glmmTMB::glmmTMB(count ~ 1, ziformula = ~ s(x), family = poisson, data = d))
  expect_warning(simulateResiduals(fit, n = 10), "smooth terms")
  fit = suppressWarnings(glmmTMB::glmmTMB(y ~ 1 + (1 | g), dispformula = ~ s(x), data = d))
  expect_warning(simulateResiduals(fit, n = 10), "smooth terms")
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
  fitToep = suppressWarnings(glmmTMB::glmmTMB(y ~ x + homtoep(site + 0 | g), data = testData))
  expect_equal(getCovarianceStructures(fitToep), "homtoep")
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
  # moments of the log-normal distribution (log link)
  logMoments = function(fit, Sigma, condVar = function(m) m){
    m = exp(as.vector(predict(fit, re.form = NA, type = "link")) + diag(Sigma) / 2)
    unname(outer(m, m) * (exp(Sigma) - 1) + diag(condVar(m)))
  }

  if(requireNamespace("lme4") && packageVersion("lme4") >= "2.0"){
    # Gaussian: VarCorr blocks + sigma^2 I
    fit = suppressWarnings(lme4::lmer(y ~ x + ar1(0 + timeF | g) + (1 | site), data = testData))
    vc = lme4::VarCorr(fit)
    Zsite = model.matrix(~ site - 1, testData)
    expected = kronecker(diag(3), unname(as.matrix(vc$g))) + vc$site[1, 1] * Zsite %*% t(Zsite) + sigma(fit)^2 * diag(24)
    expect_equal(getResponseCovariance(fit), unname(expected), tolerance = 1e-6)
    res = simulateResiduals(fit, n = 50, simulateREs = "unconditional", rotation = "fitted")
    expect_equal(residuals(res), residuals(simulateResiduals(fit, n = 50, simulateREs = "unconditional", rotation = getResponseCovariance(fit))))
    fit = lme4::glmer(count ~ x + ar1(0 + timeF | g), family = poisson, data = testData)
    expect_equal(getResponseCovariance(fit), logMoments(fit, kronecker(diag(3), unname(as.matrix(lme4::VarCorr(fit)$g)))), tolerance = 1e-6)
    # Gaussian with log link: the random effects are not relative to the residual variance
    testData$positive = exp(1 + testData$x + c(-0.8, 0, 0.8)[testData$g]) + rnorm(24, sd = 0.1)
    fit = suppressWarnings(lme4::glmer(positive ~ x + (1 | g), family = gaussian("log"), data = testData))
    Sigma = lme4::VarCorr(fit)$g[1, 1] * outer(testData$g, testData$g, "==")
    expect_equal(getResponseCovariance(fit), logMoments(fit, Sigma, function(m) rep(sigma(fit)^2, 24)), tolerance = 1e-6)
    # na.exclude: one row per observation used in the fit
    dataNA = testData
    dataNA$y[3] = NA
    fits = lapply(list(na.omit, na.exclude), function(f) lme4::lmer(y ~ x + (1 | g), data = dataNA, na.action = f))
    expect_equal(getResponseCovariance(fits[[2]]), getResponseCovariance(fits[[1]]))
  }

  skip_if_not_installed("spaMM")
  latentAR1 = function(fit) fit$lambda[[1]] * kronecker(diag(3), spaMM::get_ranPars(fit, which = "corrPars")[["1"]]$ARphi^abs(outer(1:8, 1:8, "-")))
  fit = spaMM::fitme(y ~ x + AR1(1 | time %in% g), data = testData)
  expect_equal(getResponseCovariance(fit), latentAR1(fit) + fit$phi[[1]] * diag(24), tolerance = 1e-6)
  fit = spaMM::fitme(count ~ x + AR1(1 | time %in% g), family = poisson, data = testData)
  expect_equal(getResponseCovariance(fit), logMoments(fit, latentAR1(fit)), tolerance = 1e-6)
  # not covered by the formula
  fit = spaMM::fitme(count ~ x + (1 | g), family = poisson, rand.family = Gamma("log"), data = testData)
  expect_error(getResponseCovariance(fit), "non-Gaussian random effects")
  fit = spaMM::fitme(count ~ x + (1 | g), family = spaMM::Tpoisson(), data = subset(testData, count > 0))
  expect_error(getResponseCovariance(fit), "zero-truncated")

  skip_if_not_installed("phylolm")
  # phylolm: covariance gives the log-likelihood of the fit; the tree is found if the model was fitted inside a function
  fitInside = function(model){
    phyTree = ape::rtree(24) # not ultrametric: the tips have different weights in the OU models
    phyData = data.frame(x = rnorm(24), row.names = phyTree$tip.label)
    phyData$y = phyData$x + phylolm::rTrait(1, phyTree)[rownames(phyData)]
    phylolm::phylolm(y ~ x, data = phyData[sample(24), ], phy = phyTree, model = model)
  }
  for(model in c("BM", "OUfixedRoot", "OUrandomRoot", "lambda", "kappa", "delta", "EB")){
    fit = fitInside(model)
    V = getResponseCovariance(fit)
    r = fit$y - fit$fitted.values
    ll = -0.5 * (24 * log(2 * pi) + as.numeric(determinant(V)$modulus) + sum(r * solve(V, r)))
    expect_equal(ll, as.numeric(logLik(fit)), tolerance = 1e-6)
  }
  expect_no_warning(simulateResiduals(fitInside("lambda"), n = 50, rotation = "fitted"))
})

test_that("lme4 models: random effects are assigned to the right rows with NAs in different rows, subset and changed data (#134, #679)", {
  set.seed(1)
  d = data.frame(x = rnorm(100), g = factor(rep(1:10, 10)))
  d$y = d$x + rnorm(10, sd = 5)[d$g] + rnorm(100)
  dNA = d
  dNA$y[3] = NA
  dNA$x[50] = NA
  dResponse = d
  dResponse$y[d$x > 0.5] = NA
  dSorted = d
  mSorted = lme4::lmer(y ~ x + (1 | g), data = dSorted)
  dSorted = d[order(d$x), ] # changed after the fit
  fits = list(
    mSorted,
    lme4::lmer(y ~ x + (1 | g), data = dNA),
    lme4::lmer(y ~ x + (1 | g), data = d, subset = x > 0),
    lme4::lmer(y ~ x + (I(x - mean(x)) | g), data = dResponse, control = lme4::lmerControl(check.conv.singular = "ignore"))) # mean() of all rows
  res = simulateResiduals(fits[[2]], n = 100, simulateREs = "user-specified", use.u = TRUE)
  expect_gt(cor(rowMeans(res$simulatedResponse), fitted(fits[[2]])), 0.99)
  for(m in fits){
    expect_no_warning(res <- simulateResiduals(m, n = 100))
    expect_gt(cor(rowMeans(res$simulatedResponse), fitted(m)), 0.99)
  }
})

test_that("na.action = na.exclude gives the same results as na.omit (#88)", {
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d = createData(sampleSize = 100, family = poisson(), randomEffectVariance = 1)
  d$z = runif(100)
  d$observedResponse[3] = NA
  d$Environment1[50] = NA
  calls = list(
    glm = quote(glm(observedResponse ~ Environment1, family = poisson, data = d)),
    lmer = quote(lme4::lmer(log(observedResponse + 1) ~ Environment1 + (1 | group), data = d)),
    glmmTMB = quote(glmmTMB::glmmTMB(observedResponse ~ Environment1 + (1 | group), family = poisson, data = d)),
    gam = quote(mgcv::gam(observedResponse ~ s(Environment1), family = poisson, data = d)))
  if(!requireNamespace("mgcv", quietly = TRUE)) calls$gam = NULL
  fit = function(model, action){
    call = calls[[model]]
    call$na.action = as.name(action)
    eval(call)
  }

  for(model in names(calls)){
    mExclude = fit(model, "na.exclude")
    res = lapply(list(fit(model, "na.omit"), mExclude), simulateResiduals, n = 50)
    expect_length(residuals(res[[2]]), 98)
    for(i in c("scaledResiduals", "fittedPredictedResponse", "fittedResiduals")) expect_equal(unname(res[[2]][[i]]), unname(res[[1]][[i]]))
    p = sapply(res, function(r) c(testDispersion(r, plot = FALSE)$p.value, testQuantiles(r, ~z, plot = FALSE)$p.value,
                                  testDispersion(r, type = "PearsonChisq", alternative = "greater")$p.value))
    expect_false(anyNA(p))
    expect_equal(p[, 2], p[, 1])
    expect_equal(testDispersion(mExclude, type = "PearsonChisq", alternative = "greater")$p.value, p[3, 1])
    expect_no_error(plot(res[[2]]))
    # residuals for all rows of the data, as described in the help
    expect_equal(which(is.na(naresid(na.action(model.frame(mExclude)), residuals(res[[2]])))), c(3, 50), ignore_attr = TRUE)
  }

  # refits and simulateLRT
  res = lapply(c("na.omit", "na.exclude"), function(a) simulateResiduals(fit("glm", a), n = 10, refit = TRUE))
  expect_equal(residuals(res[[2]]), residuals(res[[1]]))
  p = sapply(c("na.omit", "na.exclude"), function(a) simulateLRT(fit("glm", a), fit("glmmTMB", a), n = 5, plot = FALSE, suppressWarnings = TRUE)$p.value)
  expect_equal(p[[2]], p[[1]])
})

test_that("recalculateResiduals omits observations with NA residuals from their group (#134)", {
  set.seed(1)
  mu = rep(5, 60)
  sims = replicate(50, rpois(60, mu))
  y = rpois(60, mu)
  group = rep(1:12, each = 5)
  yNA = y
  yNA[c(1:5, 6, 7)] = NA # group 1: all, group 2: two of five
  res = createDHARMa(sims, y, mu)
  resNA = createDHARMa(sims, yNA, mu)
  expect_message(recalculateResiduals(resNA, group = group), "2 of 60 observations have no residual")
  grouped = recalculateResiduals(resNA, group = group)
  expect_identical(which(is.na(residuals(grouped))), 1L)
  expect_equal(residuals(grouped)[-(1:2)], residuals(recalculateResiduals(res, group = group))[-(1:2)]) # other groups are not changed
  expect_equal(grouped$observedResponse[2], sum(y[8:10]))
  expect_equal(grouped$simulatedResponse[2, ], colSums(sims[8:10, ]))
  # also if aggregateBy removes NAs
  expect_identical(which(is.na(residuals(recalculateResiduals(resNA, group = group, aggregateBy = function(x) sum(x, na.rm = TRUE))))), 1L)
  # without group, NA residuals stay in their place
  expect_identical(which(is.na(residuals(recalculateResiduals(resNA, sel = 1:20)))), 1:7)

  # rotation: the other observations are rotated with their part of the covariance
  V = 0.5^abs(outer(1:60, 1:60, "-"))
  rotated = residuals(createDHARMa(sims, yNA, mu, rotation = V))
  expect_identical(which(is.na(rotated)), 1:7)
  expect_equal(rotated[-(1:7)], residuals(createDHARMa(sims[-(1:7), ], yNA[-(1:7)], mu[-(1:7)], rotation = V[-(1:7), -(1:7)])))
})

test_that("recalculateResiduals: message if conditional residuals are grouped by a random effect (#383)", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("spaMM")
  skip_if_not_installed("GLMMadaptive")
  set.seed(1)
  testData = data.frame(plot = factor(rep(1:30, each = 5)), region = factor(rep(1:6, each = 25)),
                        year = factor(rep(1:5, 30)), x = runif(150))
  testData$y = rpois(150, exp(1 + testData$x + rnorm(30, 0, 0.7)[testData$plot]))
  testData$x[3] = NA
  testData = testData[sample(150), ]
  models = list(
    lme4 = lme4::glmer(y ~ x + (1 | plot), testData, family = poisson),
    nested = suppressMessages(lme4::glmer(y ~ x + (1 | region/plot), testData, family = poisson)),
    glmmTMB = glmmTMB::glmmTMB(y ~ x + (1 | plot), testData, family = poisson),
    spaMM = spaMM::fitme(y ~ x + (1 | plot), testData, family = poisson()),
    GLMMadaptive = GLMMadaptive::mixed_model(y ~ x, random = ~ 1 | plot, data = testData, family = poisson()))
  for(m in models){
    res = simulateResiduals(m, n = 20)
    expect_message(recalculateResiduals(res, group = ~plot), "grouped by a random effect")
    expect_message(suppressWarnings(recalculateResiduals(res, group = ~region)), "grouped by a random effect") # groups of levels
    expect_no_message(suppressWarnings(recalculateResiduals(res, group = ~year))) # crossed
    expect_no_message(recalculateResiduals(res, sel = ~x > 0.5))
  }
  res = simulateResiduals(models$lme4, n = 20)
  expect_message(recalculateResiduals(res, group = as.integer(na.omit(testData)$plot)), "grouped by a random effect")
  expect_no_message(recalculateResiduals(simulateResiduals(models$lme4, n = 20, simulateREs = "unconditional"), group = ~plot))
  expect_no_message(recalculateResiduals(simulateResiduals(glm(y ~ x + plot, data = testData, family = poisson), n = 20), group = ~plot))
  group = na.omit(testData)$plot
  expect_true(groupsREs(models$lme4, replace(group, 1:3, NA)))
  # random slope without intercept; other terms that make DHARMa simulate unconditionally
  expect_false(groupsREs(suppressMessages(lme4::glmer(y ~ x + (0 + x | plot), testData, family = poisson)), group))
  testData$one = factor(1)
  expect_false(groupsREs(suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | plot) + cs(0 + region | one), testData, family = poisson)), group))
  m = suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | plot), ziformula = ~ cs(0 + region | one), testData, family = poisson))
  expect_false(groupsREs(m, group))
  expect_false(groupsREs(suppressWarnings(glmmTMB::glmmTMB(y ~ s(x) + (1 | plot), testData, family = poisson)), group))
  m = suppressWarnings(glmmTMB::glmmTMB(y ~ x, ziformula = ~ (1 | plot), testData, family = poisson)) # random effect only in ziformula
  expect_true(groupsREs(m, group))
  skip_if_not_installed("brms")
  m = brms::brm(y ~ x + (1 | region/plot), data = na.omit(testData), family = poisson, empty = TRUE)
  expect_true(groupsREs(m, group))
  expect_false(groupsREs(m, na.omit(testData)$year))
  m = brms::brm(y ~ x + (0 + x | p | plot), data = na.omit(testData), family = poisson, empty = TRUE)
  expect_false(groupsREs(m, group))
})


test_that("binomial observations with 0 trials or prior weight 0 stop (#325)", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("spaMM")
  skip_if_not_installed("GLMMadaptive")
  set.seed(1)
  testData = data.frame(x = rnorm(200), group = factor(rep(1:20, 10)), N = rpois(200, 3))
  testData$k = rbinom(200, testData$N, plogis(testData$x))
  testData$p = ifelse(testData$N == 0, 0, testData$k / testData$N)
  testData$y = as.numeric(testData$k > 0)
  f = cbind(k, N - k) ~ x + (1 | group)
  models = suppressWarnings(suppressMessages(list(
    lme4::glmer(f, data = testData, family = binomial),
    lme4::glmer(p ~ x + (1 | group), data = testData, family = binomial, weights = N),
    lme4::glmer(y ~ x + (1 | group), data = testData, family = binomial, weights = as.numeric(N > 0)),
    glmmTMB::glmmTMB(f, data = testData, family = binomial),
    glmmTMB::glmmTMB(p ~ x + (1 | group), data = testData, family = binomial, weights = N),
    glmmTMB::glmmTMB(f, data = testData, family = glmmTMB::betabinomial),
    GLMMadaptive::mixed_model(cbind(k, N - k) ~ x, random = ~ 1 | group, data = testData, family = binomial()),
    glm(cbind(k, N - k) ~ x, data = testData, family = binomial),
    glm(k ~ x, data = testData, family = poisson, weights = as.numeric(N > 0)),
    mgcv::gam(cbind(k, N - k) ~ s(x), data = testData, family = binomial),
    spaMM::fitme(y ~ x + (1 | group), data = transform(testData, w = as.numeric(N > 0)), family = binomial(), prior.weights = w))))
  for(m in models) expect_error(simulateResiduals(m, n = 20), "0 trials")
  expect_error(testDispersion(models[[4]], type = "PearsonChisq", alternative = "greater"), "0 trials") # was NaN
  expect_error(testDispersion(models[[10]], type = "PearsonChisq", alternative = "greater"), "0 trials") # was wrong df
  # glm does not count these rows in the df, so the test is correct with them
  p = function(data) testDispersion(glm(cbind(k, N - k) ~ x, data = data, family = binomial), type = "PearsonChisq", plot = FALSE)$p.value
  expect_equal(p(testData), p(testData[testData$N > 0, ]))
  # spaMM removes these rows itself; without them, the models run
  expect_equal(simulateResiduals(spaMM::fitme(f, data = testData, family = binomial()), n = 20)$nObs, sum(testData$N > 0))
  expect_no_error(simulateResiduals(glmmTMB::glmmTMB(f, data = testData[testData$N > 0, ], family = binomial), n = 20))
  skip_if_not_installed("brms")
  brm = function(data) brms::brm(k | trials(N) ~ x, data = data, family = binomial, empty = TRUE)
  expect_error(suppressWarnings(simulateResiduals(brm(testData))), "0 trials")
  expect_no_error(checkZeroTrials(brm(testData[testData$N > 0, ])))
})
