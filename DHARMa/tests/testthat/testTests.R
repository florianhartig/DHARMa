
# snapshot of statistic and p-value only, robust to changes of the printed output;
# full output via expect_snapshot() once per test with its own DHARMa method text (#595)
expectTest = function(x) {
  expect_snapshot_value(list(statistic = unname(x$statistic), p.value = x$p.value),
                        style = "deparse", tolerance = 1e-3)
}

test_that("overdispersion recognized", {

  set.seed(123)

  testData = createData(sampleSize = 200, overdispersion = 3, pZeroInflation = 0.4, randomEffectVariance = 0)
  fittedModel <- glm(observedResponse ~ Environment1 , family = "poisson",
                     data = testData)
  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  x = testUniformity(simulationOutput, plot = F)
  expect_true(  x$p.value < 0.05)
  x = testOutliers(simulationOutput, plot = F)
  expect_true(  x$p.value < 0.05)
  x = testDispersion(simulationOutput, alternative = "greater", plot = F)
  expect_true(  x$p.value < 0.05)
  x = testZeroInflation(simulationOutput, alternative = "greater", plot = F)
  expect_true(  x$p.value < 0.05)

})


test_that("tests work", {

  set.seed(123)
  # creating test data

  testData = createData(sampleSize = 200, overdispersion = 0.5,
                        pZeroInflation = 0, randomEffectVariance = 0)
  fittedModel <- glm(observedResponse ~ Environment1 , family = "poisson",
                     data = testData)
  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  ###### Distribution tests #####

  expectTest(testUniformity(simulationOutput, plot = FALSE))
  expectTest(testUniformity(simulationOutput, plot = FALSE,
                                 alternative = "less"))
  expectTest(testUniformity(simulationOutput, plot = FALSE,
                                 alternative = "greater"))
  # a residual vector has no simulations for the outlier and dispersion legends of the plot
  expect_s3_class(testUniformity(simulationOutput$scaledResiduals), "htest") # no snapshot: snapshots in this block are positional
  # data.name gives the name of the object passed in, also for tests that call testGeneric()
  res2 = simulationOutput
  expect_equal(testDispersion(res2, plot = FALSE)$data.name, "res2")
  expect_equal(testZeroInflation(res2, plot = FALSE)$data.name, "res2")
  expect_equal(testUniformity(res2, plot = FALSE)$data.name, "res2")
  expect_equal(testResiduals(res2, plot = FALSE)$dispersion$data.name, "res2")
  expect_equal(testQuantiles(res2)$data.name, "res2") # with plot = TRUE, was the name used inside plotResiduals()
  expect_error(testDispersion(createDHARMa(simulationOutput$simulatedResponse, simulationOutput$observedResponse), type = "PearsonChisq"),
               "needs the fitted model")

  ###### Dispersion tests #######

  expect_snapshot(testDispersion(simulationOutput, plot = FALSE))
  expectTest(testDispersion(simulationOutput, plot = FALSE,
                  alternative = "less"))
  expectTest(testDispersion(simulationOutput, plot = FALSE,
                   alternative = "greater"))
  expectTest(testDispersion(simulationOutput, plot = FALSE,
                                 alternative = "two.sided"))

  expect_message(testOverdispersion(simulationOutput))
  expect_message(testOverdispersionParametric(simulationOutput))

  ###### Both together###########

  out = testResiduals(simulationOutput, plot = FALSE)
  expectTest(out$uniformity)
  expectTest(out$dispersion)
  expectTest(out$outliers)
  expect_message(testSimulatedResiduals(simulationOutput))

  ###### zero-inflation ##########

  # testing zero inflation
  expect_snapshot(testZeroInflation(simulationOutput, plot = FALSE))
  expectTest(testZeroInflation(simulationOutput, plot = FALSE,
                                    alternative = "less"))

  # testing generic summaries

  # testing for number of 1s
  countOnes <- function(x) sum(x == 1)
  expectTest(testGeneric(simulationOutput, summary = countOnes,
                              plot = FALSE)) # 1-inflation
  expectTest(testGeneric(simulationOutput, summary = countOnes,
                              plot = FALSE,
                              alternative = "less")) # 1-deficit

  # testing if mean prediction fits
  means <- function(x) mean(x)
  expect_snapshot(testGeneric(simulationOutput, summary = means, plot = FALSE))

  # testing if mean sd fits
  spread <- function(x) sd(x)
  expectTest(testGeneric(simulationOutput, summary = spread, plot = FALSE))

  ##################################################################

  # grouped
  simulationOutput <- recalculateResiduals(simulationOutput, group = testData$group)

  ###### Distribution tests #####

  expectTest(testUniformity(simulationOutput, plot = FALSE))
  expectTest(testUniformity(simulationOutput, plot = FALSE,
                                 alternative = "less"))
  expectTest(testUniformity(simulationOutput, plot = FALSE,
                                 alternative = "greater"))

  ###### Dispersion tests #######

  expectTest(testDispersion(simulationOutput, plot = FALSE))
  expectTest(testDispersion(simulationOutput, plot = FALSE,
                  alternative = "less"))
  expectTest(testDispersion(simulationOutput, plot = FALSE,
                alternative = "greater"))
  expectTest(testDispersion(simulationOutput, plot = FALSE,
                               alternative = "two.sided"))

  expect_message(testOverdispersion(simulationOutput))
  expect_message(testOverdispersionParametric(simulationOutput))

  ###### Both together###########

  out = testResiduals(simulationOutput, plot = FALSE)
  expectTest(out$uniformity)
  expectTest(out$dispersion)
  expectTest(out$outliers)
  expect_message(testSimulatedResiduals(simulationOutput))

  # testing if mean prediction fits
  means <- function(x) mean(x)
  expectTest(testGeneric(simulationOutput, summary = means, plot = FALSE))

  # testing if mean sd fits
  spread <- function(x) sd(x)
  expectTest(testGeneric(simulationOutput, summary = spread, plot = FALSE))


  ###### Refited ##############

  # if model is refitted, a different test will be called

  simulationOutput <- simulateResiduals(fittedModel = fittedModel, refit = T)
  expectTest(testDispersion(simulationOutput, plot = FALSE))

})



###### Correlation tests #####

test_that("correlation tests work", {
  set.seed(123)
  testData = createData(sampleSize = 200, overdispersion = 0.5,
                        pZeroInflation = 0, randomEffectVariance = 0)
  fittedModel <- glm(observedResponse ~ Environment1 , family = "poisson",
                     data = testData)
  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  # grouped
  simulationOutputGrouped <- recalculateResiduals(simulationOutput,
                                                  group = testData$group)

  ###### testSpatialAutocorrelation #####

  # Standard use
  expect_snapshot(testSpatialAutocorrelation(simulationOutput, x =  testData$x,
                                             y = testData$y, plot = FALSE))
  expectTest(testSpatialAutocorrelation(simulationOutput, x =  testData$x,
                                             y = testData$y, plot = FALSE,
                             alternative = "two.sided"))
  # chosen alternative is returned (#633)
  expect_equal(testSpatialAutocorrelation(simulationOutput, x = testData$x, y = testData$y,
                                          plot = FALSE, alternative = "greater")$alternative,
               "greater")

  # If x and y is not provided, random values will be created
  expect_error(testSpatialAutocorrelation(simulationOutput))

  # Alternatively, one can provide a distance matrix
  dM = as.matrix(dist(cbind(testData$x, testData$y)))
  expectTest(testSpatialAutocorrelation(simulationOutput, distMat = dM,
                                             plot = FALSE))
  expectTest(testSpatialAutocorrelation(simulationOutput, distMat = dM,
                                             plot = FALSE,
                                             alternative = "two.sided"))

  # testting when x and y have different length
  # Error different length
  expect_error(testSpatialAutocorrelation(simulationOutput, plot = FALSE,
                                             x =  testData$x[1:10],
                                          y = testData$y[1:9]),
               "do not have the same length")
  # x and y have equal length but unequal to simulationOutput
  expect_error(testSpatialAutocorrelation(simulationOutput, plot = FALSE,
                                          x =  testData$x[1:10],
                                          y = testData$y[1:10]),
               "do not have the same length")
  # see Issue #190  'https://github.com/florianhartig/DHARMa/issues/190'

  # testing distance matrix and an extra x or y argument
  expect_message(out <- testSpatialAutocorrelation(simulationOutput, distMat = dM,
                                             plot = FALSE, x = testData$x),
                 "coordinates will be ignored")
  expectTest(out)
  expect_message(out <- testSpatialAutocorrelation(simulationOutput, distMat = dM,
                                             plot = FALSE, y = testData$y),
                 "coordinates will be ignored")
  expectTest(out)


  ###### testTemporalAutocorrelation #####

  # Standard use
  expectTest(testTemporalAutocorrelation(simulationOutput, plot = FALSE,
                                              time =  testData$time))
  expectTest(testTemporalAutocorrelation(simulationOutput, plot = FALSE,
                                              time =  testData$time, alternative = "greater"))

})


### Test phylogenetic autocorrelation
test_that("test phylogenetic autocorrelation", {
  skip_if_not_installed("phylolm")

  set.seed(123)
  tre <<- ape::rcoal(60)
  b0 = 0; b1 = 1;
  x <- runif(length(tre$tip.label), 0,1)
  y <- b0 + b1*x +
    phylolm::rTrait(n = 1, phy = tre, model = "BM",
           parameters = list(ancestral.state = 0, sigma2 = 10))
  dat <<- data.frame(trait = y, pred = x)

  fit = lm(trait ~ pred, data = dat)
  res = simulateResiduals(fit, plot = F)

  restest <- testPhylogeneticAutocorrelation(res, tree = tre)

  expect_true(restest$p.value <= 0.05)
  # chosen alternative is returned (#633)
  expect_equal(testPhylogeneticAutocorrelation(res, tree = tre, alternative = "less")$alternative,
               "less")

  fit2 = phylolm::phylolm(trait ~ pred, data = dat, phy = tre, model = "BM")
  res2 = simulateResiduals(fit2, plot = F, rotation = "estimated")

  restest2 <- testPhylogeneticAutocorrelation(res2, tree = tre)

  expect_snapshot(restest2)
  expect_true(restest2$p.value > 0.05)
})



# Test Outliers
test_that("testOutliers", {
  set.seed(123)
  testData = createData(sampleSize = 1000, overdispersion = 0,
                        pZeroInflation = 0, randomEffectVariance = 0)
  fittedModel <- glm(observedResponse ~ Environment1 , family = "poisson",
                     data = testData)
  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  expect_snapshot(testOutliers(simulationOutput, plot = F, margin = "lower"))
  expectTest(testOutliers(simulationOutput, plot = F,
                               alternative = "two.sided", margin = "lower"))
  expectTest(testOutliers(simulationOutput, plot = F,
                                               margin = "upper"))

  x = testOutliers(simulationOutput, type = "bootstrap", nBoot = 5, plot = F)
  expect_equal(attr(x$conf.int, "conf.level"), 0.95)

  # deprecated argument name plotBoostrap, see #560
  expect_warning(testOutliers(simulationOutput, plot = F, type = "bootstrap",
                              nBoot = 10, plotBoostrap = F), "deprecated")
  expect_error(testOutliers(simulationOutput, plot = F, plotBootstrap = F,
                            plotBoostrap = F), "deprecated")
  expect_message(testOutliers(simulationOutput, plot = F, type = "binomial",
                              plotBootstrap = T), "ignored")

  # type = "default": bootstrap only for traditional residuals with duplicated non-integer simulations (#653)
  sims = matrix(rpois(200 * 50, 3), 200)
  obs = rpois(200, 3)
  pit = createDHARMa(sims, obs, fittedPredictedResponse = rep(3, 200), integerResponse = TRUE)
  trad = suppressMessages(createDHARMa(sims, obs, fittedPredictedResponse = rep(3, 200), integerResponse = TRUE, method = "traditional"))
  tradCont = suppressMessages(createDHARMa(sims + rnorm(200 * 50), obs + rnorm(200), fittedPredictedResponse = rep(3, 200), method = "traditional"))
  expect_equal(testOutliers(pit, plot = F)$method, "DHARMa outlier test based on exact binomial test")
  expect_equal(testOutliers(trad, plot = F)$method, "DHARMa outlier test based on exact binomial test")
  expect_equal(testOutliers(tradCont, plot = F)$method, "DHARMa outlier test based on exact binomial test")
  tradTies = suppressMessages(createDHARMa(sims / 2, obs / 2, fittedPredictedResponse = rep(1.5, 200), method = "traditional"))
  expect_equal(testOutliers(tradTies, plot = F, nBoot = 10)$method, "DHARMa bootstrapped outlier test")
  expect_match(testOutliers(tradTies, plot = F, type = "binomial")$method, "approximate expectations")
  expect_silent(testOutliers(tradTies, plot = F, nBoot = 10))
  # simulations with NA values (e.g. failed refits) are left out of the bootstrap
  simsNA = sims / 2; simsNA[, 3] = NA
  tiesNA = suppressMessages(createDHARMa(simsNA, obs / 2, fittedPredictedResponse = rep(1.5, 200), method = "traditional"))
  expect_false(is.na(testOutliers(tiesNA, plot = F, nBoot = 10)$p.value))

  # bootstrap expectation without resampling bias: for continuous responses, each row has exactly
  # 2 outliers among the nSim + 1 observed and simulated values (#653)
  cont = createDHARMa(matrix(rnorm(200 * 50), 200), rnorm(200), fittedPredictedResponse = rep(0, 200))
  x = testOutliers(cont, type = "bootstrap", nBoot = 50, plot = F)
  expect_equal(as.numeric(sub(".*expected: ([^ ]+) .*", "\\1", names(x$estimate))), (2 - unname(x$estimate)) / 50)

  # one outlier is not significant if many simulations also have one (ties were lost)
  sims = matrix(rnorm(20 * 100), 20)
  one = suppressMessages(createDHARMa(sims, c(10, rowMeans(sims)[-1])))
  x = testOutliers(one, type = "bootstrap", alternative = "greater", plot = F)
  expect_equal(unname(x$statistic), 1)
  expect_gt(x$p.value, 0.1)
})

test_that("testDispersion is not significant if observed and many simulated data contain no events", {
  set.seed(123)
  sims = matrix(rbinom(100 * 250, 1, 0.01), 100)
  noEvents = createDHARMa(sims, rep(0, 100), fittedPredictedResponse = rep(0.01, 100), integerResponse = TRUE)
  expect_gt(mean(colSums(sims) == 0), 0.2)
  expect_gt(testDispersion(noEvents, plot = FALSE)$p.value, 0.4)
})


# Test Categorical
test_that("testCategorical", {
  set.seed(123)
  testData = createData(sampleSize = 200, randomEffectVariance = 0)
  fittedModel <- glm(observedResponse ~ Environment1 , family = "poisson",
                     data = testData)
  simulationOutput <- simulateResiduals(fittedModel = fittedModel, n = 50)

  # plot = FALSE must not call title(), which fails if no plot was started
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(testCategorical(simulationOutput, catPred = testData$group, plot = F))

  # unused levels; user ylim is ignored without warning (#616)
  expect_no_warning(testCategorical(simulationOutput, catPred = factor(testData$group, levels = c(1:10, "x")), ylim = c(0, 0.5)))
})


test_that("testDispersion with refit = TRUE after grouping (#575)", {
  set.seed(123)
  testData = createData(sampleSize = 100, family = poisson(), randomEffectVariance = 0)
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  simulationOutput = simulateResiduals(fittedModel, n = 20, refit = TRUE)
  grouped = recalculateResiduals(simulationOutput, group = testData$group)
  x = testDispersion(grouped, plot = FALSE)
  observed = sum(rowsum(residuals(fittedModel, type = "pearson"), testData$group)^2)
  expect_equal(unname(x$statistic), observed / mean(colSums(grouped$refittedPearsonResiduals^2)))
})


test_that("testDispersion is not biased by shrunk random effects (#663)", {
  set.seed(123)
  g = factor(rep(1:1000, each = 2))
  x = runif(2000, -1, 1)
  testData = data.frame(y = x + rnorm(1000)[g] + rnorm(2000), x = x, g = g)
  fittedModel = lme4::lmer(y ~ x + (1|g), data = testData)
  simulationOutput = simulateResiduals(fittedModel, n = 100)
  x = testDispersion(simulationOutput, plot = FALSE)
  # spread around the fitted values alone gives about 1.2 for this correct model
  expect_lt(abs(x$statistic - 1), 0.1)
  # simulations are not centred at a mean that includes them (would give about 1 + 1/nSim)
  testData = createData(sampleSize = 20000, family = poisson(), randomEffectVariance = 0)
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  x = testDispersion(simulateResiduals(fittedModel, n = 10), plot = FALSE)
  expect_lt(abs(x$statistic - 1), 0.05)
})


test_that("testDispersion is less biased for negative binomial mixed models (#663, #707)", {
  set.seed(1)
  testData = data.frame(group = factor(rep(1:1000, each = 3)), x = runif(3000, -1, 1))
  testData$y = rnbinom(3000, mu = exp(1.5 + testData$x + rnorm(1000, sd = 0.5)[testData$group]), size = 2)
  fittedModel = glmmTMB::glmmTMB(y ~ x + (1 | group), family = glmmTMB::nbinom2, data = testData)
  expect_lt(testDispersion(simulateResiduals(fittedModel), plot = FALSE)$statistic, 1.1) # 1.24 without the correction
})


test_that("testDispersion does not flag correct binary and Bayesian mixed models as underdispersed (#663)", {
  set.seed(1)
  g = factor(rep(1:200, 10))
  x = runif(2000, -1, 1)
  testData = data.frame(x, g, y = rbinom(2000, 1, plogis(x + rnorm(200)[g])))
  fittedModel = lme4::glmer(y ~ x + (1|g), data = testData, family = binomial)
  simulationOutput = simulateResiduals(fittedModel)
  x = testDispersion(simulationOutput, plot = FALSE) # 0/1 data contain no information about dispersion
  expect_equal(c(unname(x$statistic), x$p.value), c(1, 1))
  # also if the random effects change the means only slightly
  testData = data.frame(x = runif(1000, -1, 1), g = factor(rep(1:500, 2)))
  testData$y = rbinom(1000, 1, plogis(testData$x + rnorm(500, sd = 0.2)[testData$g]))
  smallGroups = simulateResiduals(lme4::glmer(y ~ x + (1|g), data = testData, family = binomial))
  expect_equal(testDispersion(smallGroups, plot = FALSE)$p.value, 1)
  # 0/1 data summed over different random effects
  expect_gt(testDispersion(recalculateResiduals(simulationOutput, group = rep(1:200, each = 10)), plot = FALSE)$p.value, 0.05)

  # simulations from the exact posterior of a linear mixed model (SD of random effects and errors 1)
  re = rnorm(1000)
  g = rep(1:1000, 5)
  y = re[g] + rnorm(5000)
  posteriorMean = tapply(y, g, sum) / 6
  sims = replicate(100, rnorm(1000, posteriorMean, sqrt(1/6))[g] + rnorm(5000))
  x = testDispersion(createDHARMa(sims, y, fittedPredictedResponse = rep(0, 5000)), plot = FALSE)
  expect_gt(x$p.value, 0.05)
  # a constant difference to the fitted values does not matter, a single value is recycled
  expect_equal(testDispersion(createDHARMa(sims, y, fittedPredictedResponse = 2), plot = FALSE)$statistic, x$statistic)
})


test_that("testDispersion adds the squared standard errors of the predictions (#663)", {
  ratio = function(x) unname(testDispersion(x, plot = FALSE)$statistic)
  spread = function(res, fitted, correction = 0){ # of the observed data, relative to the simulations
    squares = colSums((cbind(res$observedResponse, res$simulatedResponse) - fitted)^2)
    unname(squares[1] + correction) / mean(squares[-1])
  }
  set.seed(1)
  testData = createData(sampleSize = 200, family = poisson(), numGroups = 20)
  testData$normal = rnorm(200)
  # linear models: n - p in the residual variance
  fittedModel = lm(normal ~ Environment1 + group, data = testData)
  res = simulateResiduals(fittedModel)
  expect_equal(ratio(res), spread(res, fitted(fittedModel), sum(predict(fittedModel, se.fit = TRUE)$se.fit^2)), tolerance = 0.02)
  expect_equal(ratio(res), 1, tolerance = 0.02)
  # unconditional simulations: variance around the fitted values
  fittedModel = lme4::glmer(observedResponse ~ Environment1 + (1|group), family = poisson, data = testData)
  res = simulateResiduals(fittedModel, simulateREs = "unconditional")
  plain = function(res, fitted = res$fittedPredictedResponse){
    v = apply(cbind(res$observedResponse, res$simulatedResponse) - fitted, 2, var)
    unname(v[1] / mean(v[-1]))
  }
  expect_equal(ratio(res), plain(res))
  # user-specified simulations: detected from the simulations
  expect_equal(ratio(simulateResiduals(fittedModel, simulateREs = "user-specified", re.form = NULL)), ratio(simulateResiduals(fittedModel)))
  res = simulateResiduals(fittedModel, simulateREs = "user-specified", re.form = NA)
  expect_equal(ratio(res), plain(res))
  # other aggregations than sum and mean: variance around the average of fitted values and means; sum and mean are equal for groups of equal size
  res = simulateResiduals(fittedModel)
  group = rep(1:50, 4)
  grouped = function(f) suppressMessages(recalculateResiduals(res, group = group, aggregateBy = f))
  x = grouped(median)
  expect_equal(ratio(x), plain(x, (x$fittedPredictedResponse + rowMeans(cbind(x$observedResponse, x$simulatedResponse))) / 2))
  expect_equal(ratio(grouped(mean)), ratio(grouped(sum)))
  expect_equal(ratio(grouped(function(x) sum(x))), ratio(grouped(sum)))
  expect_equal(ratio(recalculateResiduals(res, sel = 1:200)), ratio(res))
  # a large constant fitted value causes no rounding errors
  sim = matrix(rpois(2000, 3), 20)
  ratio = function(fitted) unname(testDispersion(createDHARMa(sim, 0:19, rep(fitted, 20)), plot = FALSE)$statistic)
  expect_equal(ratio(1e8), ratio(0), tolerance = 1e-6)
  # identical simulations
  expect_lt(testDispersion(createDHARMa(matrix(0, 20, 100), c(1, rep(0, 19)), rep(0, 20)), alternative = "greater", plot = FALSE)$p.value, 0.05)
})


test_that("uncertainty of the predictions is the same in all packages (#663)", {
  set.seed(1)
  testData = data.frame(x = runif(200), z = runif(200), g = factor(sample(rep(1:50, 4))), trials = 5)
  testData$y = rpois(200, exp(rnorm(50, sd = 0.8)[testData$g]))
  testData$k = rbinom(200, 5, plogis(rnorm(50)[testData$g]))
  groups = Matrix::sparseMatrix(i = 1:200, j = rep(1:20, 10), x = 1) # groups contain several random effects
  uncertainty = function(model){
    x = getLinearPredictor(model, suppressMessages(simulateResiduals(model, n = 50)))
    list(x$variance, as.vector(x$getVariance(groups)))
  }
  glmer = lme4::glmer(y ~ x + (1|g), testData, family = poisson)
  expected = uncertainty(glmer)
  expect_equal(expected[[1]], unname(suppressWarnings(predict(glmer, se.fit = TRUE))$se.fit^2), tolerance = 1e-3)
  models = list(glmmTMB::glmmTMB(y ~ x + (1|g), testData, family = poisson))
  if(requireNamespace("spaMM", quietly = TRUE)) models = c(models, list(spaMM::fitme(y ~ x + (1|g), data = testData, family = poisson())))
  for(model in models) expect_equal(uncertainty(model), expected, tolerance = 0.02)
  # other estimation methods: similar
  models = list(glmmTMB::glmmTMB(y ~ x + (1|g), testData, family = poisson, REML = TRUE), mgcv::gam(y ~ x + s(g, bs = "re"), data = testData, family = poisson, method = "REML"))
  for(model in models) expect_equal(uncertainty(model), expected, tolerance = 0.05)
  if(requireNamespace("GLMMadaptive", quietly = TRUE)){ # sorts the data by group
    model = GLMMadaptive::mixed_model(y ~ x, ~ 1 | g, testData, poisson())
    expect_equal(uncertainty(model)[[1]], expected[[1]][order(testData$g)], tolerance = 0.05)
  }
  # estimated dispersion parameter: not counted twice
  testData$gamma = rgamma(200, 2, 2 / exp(rnorm(50, sd = 0.8)[testData$g]))
  expect_equal(uncertainty(lme4::glmer(gamma ~ x + (1|g), testData, family = Gamma("log"))), uncertainty(glmmTMB::glmmTMB(gamma ~ x + (1|g), testData, family = Gamma("log"))), tolerance = 0.2)
  # truncated and zero-inflated models: mean of the response, and conditional simulations are recognized
  testData$positive = qpois(runif(200, exp(-1), 1), 1) # truncated Poisson
  testData$zi = testData$y * rbinom(200, 1, plogis(1 + 2 * testData$z))
  for(model in suppressWarnings(list(glmmTMB::glmmTMB(positive ~ x + (1|g), testData, family = glmmTMB::truncated_poisson()),
                                     glmmTMB::glmmTMB(positive ~ x + (1|g), testData, family = glmmTMB::truncated_nbinom2()),
                                     glmmTMB::glmmTMB(zi ~ x + (1|g), testData, family = poisson, ziformula = ~z)))){
    predictor = getLinearPredictor(model, simulateResiduals(model, n = 50))
    expect_false(is.null(predictor))
    if(model$modelInfo$family$family != "poisson") expect_lt(max(predictor$relativeVariance / predictor$variance), 1) # small means hardly depend on eta
  }
  # without random effects, with redundant predictors and missing values
  testData$x[3] = NA
  model = glm(cbind(k, trials - k) ~ x + I(2 * x) + z, family = binomial, data = testData, na.action = na.exclude)
  se = na.omit(suppressWarnings(predict(model, se.fit = TRUE)$se.fit))
  res = simulateResiduals(model, n = 50)
  expect_equal(getLinearPredictor(model, res)$variance, as.vector(se)^2)
  model = suppressMessages(glmmTMB::glmmTMB(cbind(k, trials - k) ~ x + I(2 * x) + z, family = binomial, data = testData))
  expect_equal(getLinearPredictor(model, simulateResiduals(model, n = 50))$variance, as.vector(se)^2, tolerance = 1e-3)
  # singular fit: vcov() is NaN
  testData$y = qpois(rep(c(0.1, 0.4, 0.6, 0.9), 50), 3)
  model = suppressWarnings(glmmTMB::glmmTMB(y ~ 1 + (1|g), testData, family = poisson))
  expect_equal(getLinearPredictor(model, simulateResiduals(model, n = 50))$variance, rep(1 / sum(testData$y), 200), tolerance = 0.01)
  # inverse link: means close to the pole of the link do not count
  model = glm(y ~ f, family = Gamma(), data = data.frame(f = factor(rep(1:10, 5)), y = rgamma(50, 2)))
  predictor = getLinearPredictor(model, simulateResiduals(model, n = 50))
  expect_equal(unname(predictor$relativeVariance), unname(predict(model, type = "response", se.fit = TRUE)$se.fit^2 / fitted(model)^2), tolerance = 1e-3)
  # fixed effects fixed by the user
  model = glmmTMB::glmmTMB(y ~ x + z + (1|g), testData, family = poisson, map = list(beta = factor(c(1, NA, 2))), start = list(beta = c(0, 0.5, 0)))
  expect_false(is.null(getLinearPredictor(model, simulateResiduals(model, n = 50))))
  # dispersion fixed by the user
  model = glmmTMB::glmmTMB(y ~ x + (1|g), testData, family = glmmTMB::nbinom2, map = list(betadisp = factor(NA)), start = list(betadisp = 2))
  expect_silent(predictor <- getLinearPredictor(model, simulateResiduals(model, n = 50)))
  expect_false(is.null(predictor))
  # not available: message, and variance around the fitted values
  local_mocked_bindings(vcov = function(...) stop("no covariance"))
  model = glm(y ~ z, family = poisson, data = testData)
  res = simulateResiduals(model, n = 50)
  expect_message(x <- testDispersion(res, plot = FALSE), "no covariance")
  expect_true(is.finite(x$statistic))
})


test_that("testDispersion does not depend on simulateREs if it has no effect on the simulations (#663)", {
  set.seed(1)
  testData = data.frame(x = runif(200), g = factor(rep(1:100, 2)))
  testData$y = rpois(200, exp(testData$x + rnorm(100, sd = 0.5)[testData$g]))
  testData$h = rep(1:20, each = 10)
  testData$z = rnorm(200, testData$x, exp(rnorm(20)[testData$h]))
  statistic = function(model, simulateREs) unname(testDispersion(suppressWarnings(simulateResiduals(model, simulateREs = simulateREs)), plot = FALSE)$statistic)
  for(model in list(glm(y ~ x, poisson, testData), glmmTMB::glmmTMB(y ~ x, testData, family = poisson), spaMM::fitme(y ~ x, data = testData, family = poisson()), glmmTMB::glmmTMB(z ~ x, testData, dispformula = ~ 1 + (1|h)), mgcv::gam(y ~ x + s(g, bs = "re"), data = testData, family = poisson, method = "REML"))){
    expect_equal(statistic(model, "unconditional"), statistic(model, "conditional"))
  }
  # fitted probabilities of 1 up to rounding errors
  testData = data.frame(x = runif(300, -2, 4), g = rep(1:30, 10), trials = 10)
  testData$k = rbinom(300, 10, binomial("cloglog")$linkinv(testData$x))
  model = suppressWarnings(glm(cbind(k, trials - k) ~ x, binomial("cloglog"), testData))
  expect_silent(x <- testDispersion(recalculateResiduals(simulateResiduals(model), group = testData$g), plot = FALSE))
  expect_true(is.finite(x$statistic))
})

test_that("testDispersion works for saved glmmTMB models in a new session (#663)", { # calculating the uncertainty of the predictions could crash R
  skip_on_cran()
  path = system.file("Meta", package = "DHARMa") # empty if loaded with load_all()
  skip_if(path == "", "needs the installed package")
  set.seed(1)
  testData = data.frame(y = rpois(100, 3), g = factor(rep(1:20, 5)))
  simulationOutput = simulateResiduals(glmmTMB::glmmTMB(y ~ 1 + (1|g), testData, family = poisson), n = 50)
  file = tempfile(fileext = ".rds")
  saveRDS(simulationOutput, file)
  cluster = parallel::makePSOCKcluster(1)
  on.exit(parallel::stopCluster(cluster))
  result = parallel::clusterCall(cluster, function(file, lib, paths){
    .libPaths(paths)
    loadNamespace("DHARMa", lib.loc = lib)
    DHARMa::testDispersion(readRDS(file), plot = FALSE)$statistic
  }, file, dirname(dirname(path)), .libPaths())[[1]]
  expect_equal(result, testDispersion(simulationOutput, plot = FALSE)$statistic)
})


test_that("testDispersion for zero-inflated mixed models (#663)", {
  # the approximated variance is extremely large (1e8) for a group with only zeros
  set.seed(56)
  g = rep(1:100, each = 5)
  testData = data.frame(x = runif(500, -1, 1), g = factor(g))
  invisible(rnorm(7500))
  eta = 1 + testData$x + rnorm(100, sd = 0.7)[g] + rnorm(500, sd = 0.6)
  invisible(sample(1:5, 500, TRUE))
  testData$y = rpois(500, exp(eta)) * rbinom(500, 1, 0.7)
  fittedModel = suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1|g), testData, family = poisson, ziformula = ~1))
  x = testDispersion(simulateResiduals(fittedModel), plot = FALSE)
  expect_true(x$statistic > 1 && x$statistic < 3)
  expect_lt(x$p.value, 0.05)
})


test_that("testDispersion finds extreme overdispersion and handles extreme fitted values and infinite simulations (#663)", {
  set.seed(1)
  g = factor(rep(1:50, 4))
  x = runif(200, -1, 1)
  testData = data.frame(x, g, y = rpois(200, exp(1 + x + rnorm(50, sd = 0.5)[g])))
  fittedModel = lme4::glmer(y ~ x + (1|g), data = testData, family = poisson)
  simulationOutput = simulateResiduals(fittedModel)
  simulationOutput$observedResponse[1:2] = 500
  x = testDispersion(simulationOutput, plot = FALSE)
  expect_gt(x$statistic, 100)
  expect_lt(x$p.value, 0.05)
  expect_lt(testDispersion(simulationOutput, alternative = "greater", plot = FALSE)$p.value, 0.05)
  expect_gt(testDispersion(simulationOutput, alternative = "less", plot = FALSE)$p.value, 0.95)
  # badly estimated models with extremely small or large fitted values
  extreme = simulationOutput
  extreme$fittedPredictedResponse = simulationOutput$fittedPredictedResponse * 1e-156
  expect_lt(testDispersion(extreme, plot = FALSE)$p.value, 0.05)
  extreme$fittedPredictedResponse[1:3] = c(1e160, 1e-156, 0)
  expect_lt(testDispersion(extreme, plot = FALSE)$p.value, 0.05)
  simulationOutput$simulatedResponse[1, 1] = Inf
  expect_true(is.na(testDispersion(simulationOutput, plot = FALSE)$p.value))
})


test_that("testDispersion works for beta-binomial GLMMs with different numbers of trials (#663)", {
  set.seed(1)
  g = rep(1:200, 2)
  trials = sample(30, 400, replace = TRUE)
  p = plogis(rnorm(200, sd = 4)[g])
  k = rbinom(400, trials, rbeta(400, p, 1 - p))
  fittedModel = suppressWarnings(glmmTMB::glmmTMB(cbind(k, trials - k) ~ 1 + (1|g), data = data.frame(k, trials, g = factor(g)), family = glmmTMB::betabinomial()))
  simulationOutput = simulateResiduals(fittedModel)
  # the variance depends on the number of trials, p = 0.008 if only the mean is considered
  expect_gt(testDispersion(simulationOutput, plot = FALSE)$p.value, 0.1)
  # the trials follow the order of the groups
  recalculated = suppressMessages(recalculateResiduals(simulationOutput, group = 400:1))
  expect_equal(testDispersion(recalculated, plot = FALSE)$p.value, testDispersion(simulationOutput, plot = FALSE)$p.value)
})


test_that("testDispersion(type = \"partialRefit\") (#663)", {
  set.seed(123)
  testData = createData(sampleSize = 200, numGroups = 50, family = poisson())
  testData$k = rbinom(200, 5, 0.3)
  models = list(lme4::glmer(observedResponse ~ Environment1 + (1|group), family = poisson, data = testData),
                lme4::lmer(observedResponse ~ Environment1 + (1|group), data = testData),
                lme4::glmer(cbind(k, 5 - k) ~ Environment1 + (1|group), family = binomial, data = testData))
  if(requireNamespace("glmmTMB", quietly = TRUE)) models$tmb = glmmTMB::glmmTMB(observedResponse ~ Environment1 + (1|group), family = glmmTMB::nbinom2, data = testData)
  if(requireNamespace("spaMM", quietly = TRUE)) models$spaMM = spaMM::fitme(observedResponse ~ Environment1 + (1|group), family = poisson(), data = testData)
  for(fittedModel in models){
    # refit to the observed response with fixed parameters reproduces the fitted model
    newresp = model.frame(fittedModel)[[1]]
    if(inherits(fittedModel, "HLfit")) newresp = testData$observedResponse
    expect_equal(as.vector(residuals(getPartialRefit(fittedModel, newresp), type = "pearson")),
                 as.vector(residuals(fittedModel, type = "pearson")), tolerance = 1e-5)
    x = testDispersion(simulateResiduals(fittedModel, n = 20), type = "partialRefit", plot = FALSE)
    expect_true(is.finite(x$statistic) && x$p.value >= 0 && x$p.value <= 1)
  }
  if(requireNamespace("spaMM", quietly = TRUE)){ # cbind() response: refits to the numbers of successes
    fittedModel = spaMM::fitme(cbind(k, 5 - k) ~ Environment1 + (1|group), family = binomial(), data = testData)
    expect_equal(as.vector(residuals(getPartialRefit(fittedModel, testData$k), type = "pearson")), as.vector(residuals(fittedModel, type = "pearson")), tolerance = 1e-5)
    expect_gt(testDispersion(simulateResiduals(fittedModel, n = 20), type = "partialRefit", plot = FALSE)$p.value, 0.05)
  }
  grouped = recalculateResiduals(simulateResiduals(models[[1]], n = 20), group = testData$group)
  expect_true(is.finite(testDispersion(grouped, type = "partialRefit", plot = FALSE)$statistic))
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  expect_error(testDispersion(simulateResiduals(fittedModel, n = 20), type = "partialRefit"), "^DHARMa: refits with fixed parameters .* not available for models of class glm")
  if(requireNamespace("glmmTMB", quietly = TRUE)){
    fittedModel = glmmTMB::glmmTMB(observedResponse ~ Environment1, family = poisson, data = testData)
    expect_error(getPartialRefit(fittedModel, testData$observedResponse), "need a glmmTMB model with random effects")
  }
})


test_that("testQuantiles with categorical, formula and few-valued predictors (#576)", {
  set.seed(123)
  testData = createData(sampleSize = 100, family = poisson(), randomEffectVariance = 0)
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  simulationOutput = simulateResiduals(fittedModel, n = 50)
  expect_error(testQuantiles(simulationOutput, predictor = testData$group, plot = FALSE), "testCategorical")
  expect_error(testQuantiles(simulationOutput, predictor = ~Environment1 + group), "exactly one variable")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  pred = round(testData$Environment1)
  expect_equal(testQuantiles(simulationOutput, predictor = pred, plot = FALSE)$p.value,
               testQuantiles(simulationOutput, predictor = pred, plot = TRUE)$p.value)
})


test_that("formula predictors: transformations, grouped residuals, model order (#607, #359, #609)", {
  set.seed(123)
  testData = createData(sampleSize = 100, family = poisson(), numGroups = 10, randomEffectVariance = 0)
  testData$year = rep(1:20, each = 5)
  testData$siteX = runif(10)[testData$group]
  testData$siteY = runif(10)[testData$group]
  testData$f = factor(as.integer(testData$group) > 5)
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  simulationOutput = simulateResiduals(fittedModel, n = 50)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # #607: transformations in plotResiduals()
  expect_equal(plotResiduals(simulationOutput, form = ~abs(Environment1), rank = FALSE)$p.value,
               testQuantiles(simulationOutput, predictor = abs(testData$Environment1), rank = FALSE, plot = FALSE)$p.value)

  # matrix-valued terms, other objects from the environment of the formula
  expect_equal(getPredictor(simulationOutput, ~scale(Environment1)), as.vector(scale(testData$Environment1)))
  env1 = testData$Environment1
  expect_equal(getPredictor(simulationOutput, ~poly(env1, 2)), testData$Environment1)

  # formula operators: + inside transformations, | in sel, interactions in panels
  expect_no_error(plotResiduals(simulationOutput, form = ~log(Environment1 + 3) | group == 1))
  expect_equal(recalculateResiduals(simulationOutput, sel = ~Environment1 < -0.5 | Environment1 > 0.5)$nObs,
               sum(abs(testData$Environment1) > 0.5))
  expect_no_error(plotResiduals(simulationOutput, form = ~Environment1:f))
  expect_error(plotResiduals(simulationOutput, form = ~Environment1 * f | group), "Detected both")
  expect_error(testQuantiles(simulationOutput, predictor = ~Environment1 * f), "exactly one variable")
  expect_error(plotResiduals(simulationOutput, form = ~doesNotExist), "DHARMa: unable to evaluate")
  expect_error(recalculateResiduals(simulationOutput, group = 1:10), "residuals and group do not have the same length")
  # #640: formula results need one value per observation; panels only in plotResiduals()
  resGroup = recalculateResiduals(simulationOutput, group = ~group)
  z = rnorm(7)
  expect_error(testQuantiles(resGroup, predictor = ~z, plot = FALSE), "returned 7 values")
  gv = rnorm(10)
  expect_error(testQuantiles(resGroup, predictor = ~gv, plot = FALSE), "returned 10 values")
  expect_error(recalculateResiduals(simulationOutput, sel = ~which(Environment1 > 0)), "TRUE or FALSE")
  # one value per observation, but not logical: must not be used as row indices
  expect_error(recalculateResiduals(simulationOutput, sel = ~as.numeric(Environment1 > 0)), "numeric values.*TRUE or FALSE")
  expect_error(recalculateResiduals(simulationOutput, sel = ~f), "factor values.*TRUE or FALSE")
  expect_error(testQuantiles(simulationOutput, predictor = ~Environment1 | group, plot = FALSE), "within groups")
  expect_error(recalculateResiduals(simulationOutput, group = ~group + f), "interaction")
  expect_error(recalculateResiduals(simulationOutput, sel = rep(FALSE, 100)), "number of residuals < 2")

  # #359: formula predictors are aggregated per group, in the order of the grouped residuals
  resYear = recalculateResiduals(simulationOutput, group = ~year)
  expect_equal(testTemporalAutocorrelation(resYear, time = ~year, plot = FALSE)$p.value,
               testTemporalAutocorrelation(resYear, time = 1:20, plot = FALSE)$p.value)
  resSite = recalculateResiduals(simulationOutput, group = factor(testData$group, levels = 10:1))
  expect_equal(resSite$groupLevels, as.character(10:1))
  site = testData[match(10:1, testData$group), ]
  expect_equal(testSpatialAutocorrelation(resSite, x = ~siteX, y = ~siteY, plot = FALSE)$p.value,
               testSpatialAutocorrelation(resSite, x = site$siteX, y = site$siteY, plot = FALSE)$p.value)
  expect_equal(testSpatialAutocorrelation(resSite, x = testData$siteX, y = testData$siteY, plot = FALSE)$p.value,
               testSpatialAutocorrelation(resSite, x = site$siteX, y = site$siteY, plot = FALSE)$p.value) # vectors per observation are aggregated too
  expect_message(plotResiduals(resSite, form = ~Environment1), "averaged per group")
  expect_message(plotResiduals(resSite, form = testData$Environment1), "averaged per group")
  expect_error(testCategorical(resSite, catPred = ~factor(year), plot = FALSE), "not constant within the groups")
  groupNA = testData$group
  groupNA[1] = NA
  resNA = recalculateResiduals(simulationOutput, group = groupNA)
  expect_silent(getPredictor(resNA, ~siteX))
  expect_equal(getPredictor(resNA, testData$siteX), getPredictor(resNA, ~siteX))
  sel = testData$Environment1 > 0
  expect_equal(getPredictor(recalculateResiduals(simulationOutput, sel = sel), testData$year), testData$year[sel])
  # one observation per group: formulas are reordered to groupLevels, vectors with one value per grouped residual are kept
  perm = sample(100)
  expect_message(resPerm <- recalculateResiduals(simulationOutput, group = perm), "each group has one observation")
  expect_equal(testQuantiles(resPerm, ~Environment1, plot = FALSE)$p.value,
               testQuantiles(resPerm, testData$Environment1[order(perm)], plot = FALSE)$p.value)
  expect_equal(getPredictor(resPerm, testData$Environment1[order(perm)]), testData$Environment1[order(perm)])
  expect_message(recalculateResiduals(simulationOutput, group = perm, sel = 1:50), "each group has one observation")
  # model without data argument: formula evaluated in its environment (#622)
  y = testData$observedResponse; x = testData$Environment1; g = testData$group
  resNoData = simulateResiduals(lme4::glmer(y ~ x + (1|g), family = poisson), n = 50)
  expect_equal(recalculateResiduals(resNoData, sel = ~x > 0)$nObs, sum(x > 0))
  expect_equal(getPredictor(resNoData, ~x), x)
  xNA = x; xNA[1] = NA
  resNA = simulateResiduals(lme4::glmer(y ~ xNA + (1|g), family = poisson), n = 50)
  expect_equal(getPredictor(resNA, ~xNA), xNA[-1])
  expect_error(getPredictor(resNA, ~x), "no stored data")

  # #609: formula predictors in the order of the residuals
  skip_if_not_installed("GLMMadaptive")
  shuffledData = testData[sample(nrow(testData)), ]
  fittedModel = GLMMadaptive::mixed_model(observedResponse ~ Environment1, random = ~ 1 | group,
                                          family = poisson(), data = shuffledData)
  simulationOutput = simulateResiduals(fittedModel, n = 50)
  expect_equal(getPredictor(simulationOutput, ~observedResponse), simulationOutput$observedResponse,
               ignore_attr = TRUE)

  skip_if_not_installed("phylolm")
  phyloTree = ape::rtree(40)
  phyloData = data.frame(x = runif(40), row.names = phyloTree$tip.label)
  phyloData$y = rbinom(40, 1, plogis(phyloData$x))
  phyloData = phyloData[sample(40), ]
  fittedModel = phylolm::phylolm(y ~ x, data = phyloData, phy = phyloTree)
  expect_equal(getPredictor(simulateResiduals(fittedModel, n = 50), ~x), fittedModel$X[, "x"], ignore_attr = TRUE)
  fittedModel = phylolm::phyloglm(y ~ x, data = phyloData, phy = phyloTree, method = "logistic_MPLE")
  simulationOutput = simulateResiduals(fittedModel, n = 50)
  expect_equal(getPredictor(simulationOutput, ~y), simulationOutput$observedResponse, ignore_attr = TRUE)
  expect_no_error(plotResiduals(simulationOutput, form = ~.))
  dotModel = phylolm::phyloglm(y ~ ., data = phyloData, phy = phyloTree, method = "logistic_MPLE")
  expect_equal(coef(getRefit(dotModel, dotModel$y)), coef(dotModel))
  # phyloglm: data changed after fitting are detected via the design matrix (#625)
  expect_equal(coef(getRefit(fittedModel, fittedModel$y)), coef(fittedModel))
  phyloData$x = phyloData$x * 2
  expect_error(getRefit(fittedModel, fittedModel$y), "Values differ for: x")
})


test_that("testQuantiles: calibrated p-values, also for small data (#185)", {
  set.seed(123)
  # quantileScoreTest under H0 (uniform residuals) and with a pattern; fixed seed without changing the random state
  p = replicate(200, {res = runif(20); pred = runif(20); quantileScoreTest(res, pred, c(0.25, 0.5, 0.75), nRep = 200)})
  expect_true(all(rowMeans(p < 0.05) < 0.1))
  pred = runif(200)
  res = ifelse(pred > 0.5, runif(200)^2, runif(200))
  state = .Random.seed
  expect_lt(quantileScoreTest(res, pred, c(0.25, 0.5, 0.75))[1], 0.05)
  expect_identical(.Random.seed, state)
  # parallel shift of all quantile curves (level part), also for a constant predictor; singular covariance at tiny n
  res = pnorm(rnorm(200) + 0.5)
  expect_lt(quantileScoreTest(res, runif(200), c(0.25, 0.5, 0.75))[1], 0.05)
  expect_lt(quantileScoreTest(res, rep(1, 200), c(0.25, 0.5, 0.75))[1], 0.05)
  expect_false(anyNA(quantileScoreTest(c(0.1, 0.2, 0.9, 0.95, 0.6), 1:5, c(0.3, 0.31))))
  # NA or non-finite values are omitted, the shape part is kept; asymptotic null for n > 10000
  pred = c(Inf, runif(299))
  res = ifelse(pred < 0.5, runif(300) / 2, 0.5 + runif(300) / 2)
  expect_lt(max(quantileScoreTest(c(res[1], NA, res[-(1:2)]), pred, c(0.25, 0.5, 0.75))), 0.05)
  pred = runif(10001)
  expect_lt(quantileScoreTest(ifelse(pred > 0.5, runif(10001)^2, runif(10001)), pred, c(0.25, 0.5, 0.75))[1], 0.05)
  # no NA p-value for tiny data where a qgam fit fails (seed chosen for that), same p-value in repeated calls
  set.seed(5)
  testData = createData(sampleSize = 5, family = poisson(), numGroups = 1, randomEffectVariance = 0)
  simulationOutput = simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = testData))
  expect_message(out <- testQuantiles(simulationOutput, plot = FALSE), "qgam was unable")
  expect_false(anyNA(c(out$p.value, out$pvals)))
  expect_equal(suppressMessages(testQuantiles(simulationOutput, plot = FALSE))$p.value, out$p.value)
  expect_error(testQuantiles(simulationOutput, quantiles = c(0.5, 1.2)), "between 0 and 1")
  # NA predictor value with rank = FALSE: one prediction row less
  expect_equal(nrow(suppressMessages(testQuantiles(simulationOutput, predictor = c(NA, 1:4), rank = FALSE, plot = FALSE))$predictions), 4)
  # intercept-only model: constant predictor
  simulationOutput = simulateResiduals(glm(observedResponse ~ 1, family = poisson, data = testData))
  expect_false(is.na(suppressMessages(testQuantiles(simulationOutput, plot = FALSE))$p.value))
})

test_that("input checks and clear errors (#612)", {
  set.seed(1)
  testData = createData(sampleSize = 100, family = poisson(), numGroups = 1, randomEffectVariance = 0)
  fittedModel = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  res = simulateResiduals(fittedModel, n = 50)
  expect_error(testTemporalAutocorrelation(res), "please provide time")
  expect_error(testTemporalAutocorrelation(res, time = NULL), "please provide time")
  expect_error(testTemporalAutocorrelation(res, time = as.character(1:100), plot = FALSE), "alphabetical")
  expect_error(testTemporalAutocorrelation(res, time = replace(1:100, 50, NA), plot = FALSE), "NA values")
  expect_error(testTemporalAutocorrelation(res, time = factor(as.character(1:100)), plot = FALSE), "levels are numbers in alphabetical order")
  for(lev in list(1:100, 100:1)) expect_equal(testTemporalAutocorrelation(res, time = factor(1:100, levels = lev), plot = FALSE)$p.value,
                                              testTemporalAutocorrelation(res, time = 1:100, plot = FALSE)$p.value)
  expect_error(testSpatialAutocorrelation(res, x = testData$x, y = factor(testData$y), plot = FALSE), "y is a factor")
  for(first in c(1, 1.1, 2001)) expect_equal(testSpatialAutocorrelation(res, x = factor(rep(first + 0:9, 10)), y = rep(1:10, each = 10), plot = FALSE)$p.value,
                                             testSpatialAutocorrelation(res, x = rep(1:10, 10), y = rep(1:10, each = 10), plot = FALSE)$p.value)
  expect_error(testGeneric(res, summary = "mean", plot = FALSE), "must be a function")
  expect_error(testGeneric(res, summary = range, plot = FALSE), "must return one number")
  expect_error(testGeneric(res, summary = function(x) if(identical(x, res$observedResponse)) 1 else range(x), plot = FALSE), "must return one number")
  expect_error(testSpatialAutocorrelation(res, x = replace(testData$x, 50, NA), y = testData$y, plot = FALSE), "NA values")
  expect_equal(testSpatialAutocorrelation(res, distMat = dist(cbind(testData$x, testData$y)), plot = FALSE)$p.value,
               testSpatialAutocorrelation(res, distMat = as.matrix(dist(cbind(testData$x, testData$y))), plot = FALSE)$p.value)
  expect_error(createData(sampleSize = 15), "multiple of numGroups")
  expect_error(simulateResiduals(fittedModel, n = 10.5), "whole number")
  expect_error(simulateResiduals(fittedModel, n = "100"), "whole number")
  expect_error(plotResiduals(res, form = "Environment1"), "character string")
  sims = replicate(50, rpois(100, 3))
  expect_s3_class(suppressMessages(createDHARMa(as.data.frame(sims), testData$observedResponse, integerResponse = TRUE)), "DHARMa")
  resNoModel = suppressMessages(createDHARMa(sims, testData$observedResponse, integerResponse = TRUE))
  expect_error(plotResiduals(resNoModel, form = ~Environment1), "createDHARMa")
  testData2 = createData(sampleSize = 100, family = gaussian())
  expect_message(testZeroInflation(simulateResiduals(lm(observedResponse ~ Environment1, data = testData2), n = 50), plot = FALSE), "not informative")
  m = lm(observedResponse ~ Environment1, data = testData, model = FALSE)
  expect_equal(simulateResiduals(m, refit = TRUE, n = 5)$scaledResiduals,
               simulateResiduals(update(m, model = TRUE), refit = TRUE, n = 5)$scaledResiduals)
  testData$habitat = sample(c("forest", "meadow"), 100, replace = TRUE)
  res3 = simulateResiduals(glm(observedResponse ~ Environment1 + habitat, family = poisson, data = testData), n = 50)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_warning(plotResiduals(res3, form = ~habitat))
  expect_warning(plotResiduals(res3, form = testData$habitat), "converted to a factor")
  skip_if_not_installed("lme4")
  testData3 = createData(sampleSize = 100, family = poisson())
  expect_error(simulateResiduals(lme4::glmer(observedResponse ~ Environment1 + (1|group), family = poisson, data = testData3), use.u = TRUE), "user-specified")
  skip_if_not_installed("glmmTMB")
  expect_error(simulateResiduals(glmmTMB::glmmTMB(observedResponse ~ Environment1 + (1|group), family = poisson, data = testData3), re.form = NA), "not available for glmmTMB")
})


test_that("simulateLRT: failed refits are removed with a warning, all failed stops (#642)", {
  set.seed(1)
  testData = createData(sampleSize = 50, family = poisson())
  m0 = glm(observedResponse ~ 1, family = poisson, data = testData)
  m1 = glm(observedResponse ~ Environment1, family = poisson, data = testData)
  originalRefit = getRefit
  i = 0
  local_mocked_bindings(getRefit = function(object, newresp, ...) {
    i <<- i + 1
    if(i %% 6 == 0) stop("refit failed") # fails in every third simulation
    originalRefit(object, newresp, ...)
  })
  expect_warning(res <- simulateLRT(m0, m1, n = 12, plot = FALSE), "4 of 12 refits failed.*refit failed")
  expect_equal(sum(is.na(res$simulatedLR)), 4)
  expect_equal(res$p.value, (sum(res$simulatedLR[!is.na(res$simulatedLR)] >= res$observedLRT) + 1) / 9) # 8 successful refits
  expect_false(is.na(res$p.value))

  local_mocked_bindings(getRefit = function(object, newresp, ...) stop("refit failed"))
  expect_error(simulateLRT(m0, m1, n = 5), "all refits failed. Last error: refit failed")
})

test_that("rankTransform leaves NA predictor values as NA instead of the highest rank", {
  expect_equal(rankTransform(c(3, 1, NA, 2)), c(1, 1/3, NA, 2/3))
  set.seed(1)
  sim = createDHARMa(simulatedResponse = matrix(rnorm(200 * 20), 200), observedResponse = rnorm(200), fittedPredictedResponse = rnorm(200), integerResponse = FALSE)
  z = rnorm(200)
  zNA = z; zNA[1:30] = NA
  set.seed(2); p1 = testQuantiles(sim, predictor = zNA, plot = FALSE)$p.value
  sim30 = sim; sim30$scaledResiduals = sim$scaledResiduals[-(1:30)]
  set.seed(2); p2 = testQuantiles(sim30, predictor = z[-(1:30)], plot = FALSE)$p.value
  expect_equal(p1, p2)
})

test_that("testTemporalAutocorrelation and testCategorical report the name of the object passed in", {
  set.seed(1)
  testData = createData(sampleSize = 50, family = poisson())
  res = simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = testData), plot = FALSE)
  expect_equal(testTemporalAutocorrelation(res, time = 1:50, plot = FALSE)$data.name, "res")
  cat = testCategorical(res, rep(c("a", "b"), 25), plot = FALSE)
  expect_match(cat$uniformity$details[["a"]]$data.name, "^res \\(a\\)$")
})

test_that("testDispersion(type = \"partialRefit\") stops for unsupported classes before simulating, without a warning (#684)", {
  skip_if_not_installed("mgcv")
  set.seed(1)
  testData = createData(sampleSize = 100, family = poisson(), randomEffectVariance = 1)
  m = mgcv::gam(observedResponse ~ Environment1 + s(group, bs = "re"), family = poisson, data = testData)
  res = suppressWarnings(simulateResiduals(m, n = 20, plot = FALSE))
  expect_no_warning(expect_error(testDispersion(res, type = "partialRefit", plot = FALSE), "not available for models of class gam"))
})

test_that("rankTransform stops with a clear message if all predictor values are NA", {
  expect_error(rankTransform(c(NA_real_, NA_real_)), "no non-missing predictor values")
})

test_that("testQuantiles with rank = TRUE and a predictor with few distinct values plus NA does not fail in qgam", {
  set.seed(1)
  d = createData(sampleSize = 60, family = poisson())
  res = simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = d), plot = FALSE)
  z = rep(1:5, 12); z[c(3, 17, 40)] = NA # NA must not count as a distinct value for k in qgam
  msg = capture.output(out <- testQuantiles(res, predictor = z, plot = FALSE), type = "message")
  expect_false(any(grepl("qgam", msg)))
  expect_false(is.na(out$p.value))
})

test_that("getP gives the exact Monte Carlo p-value (b + 1) / (nSim + 1)", {
  simulated = 1:9
  expect_equal(DHARMa:::getP(simulated, 10, "greater"), 1/10)
  expect_equal(DHARMa:::getP(simulated, 10, "less"), 1)
  expect_equal(DHARMa:::getP(simulated, 10, "two.sided"), 2/10)
  expect_equal(DHARMa:::getP(simulated, 5, "greater"), 6/10) # ties count as at least as extreme
  expect_equal(DHARMa:::getP(simulated, 5, "two.sided"), 1)
  expect_true(is.na(DHARMa:::getP(numeric(0), 5, "two.sided")))
  # under H0 (continuous statistic), the rejection rate at alpha = 0.05 is at most 0.05 (b / nSim gave 2/30)
  set.seed(123)
  p = replicate(4000, {x = rnorm(30); DHARMa:::getP(x[-1], x[1], "greater")})
  expect_lte(mean(p <= 0.05), 0.05 + 2 * sqrt(0.05 * 0.95 / 4000))
  expect_true(all(p > 0))
})

test_that("tests and plots omit observations with NA residuals, with a message (#134)", {
  set.seed(1)
  n = 60
  mu = exp(1 + rnorm(n) / 3)
  sims = replicate(50, rpois(n, mu))
  y = rpois(n, mu)
  y[c(2, 10, 30)] = NA
  ok = !is.na(y)
  d = data.frame(x = runif(n), y = runif(n), time = sample(n), cat = factor(rep(1:3, 20)))
  res = createDHARMa(sims, y, mu)
  expect_message(testDispersion(res, plot = FALSE), "3 of 60 observations have no residual")
  complete = res # the same residuals without the NA observations
  complete$nObs = sum(ok)
  complete$simulatedResponse = sims[ok, ]
  for(i in c("scaledResiduals", "observedResponse", "fittedPredictedResponse")) complete[[i]] = res[[i]][ok]
  dist = as.matrix(dist(d[, c("x", "y")]))
  tree = ape::rcoal(n)

  tests = function(res, d, dist, tree) list(
    testUniformity(res, plot = FALSE)$p.value, testDispersion(res, plot = FALSE)$p.value, testZeroInflation(res, plot = FALSE)$p.value,
    testOutliers(res, plot = FALSE)$p.value, {set.seed(1); testOutliers(res, type = "bootstrap", nBoot = 20, plot = FALSE)$p.value},
    testQuantiles(res, plot = FALSE)$p.value, testQuantiles(res, d$x, plot = FALSE)$p.value,
    testCategorical(res, d$cat, plot = FALSE)$uniformity$p.value, testTemporalAutocorrelation(res, d$time, plot = FALSE)$p.value,
    testSpatialAutocorrelation(res, d$x, d$y, plot = FALSE)$p.value, testSpatialAutocorrelation(res, distMat = dist, plot = FALSE)$p.value,
    testPhylogeneticAutocorrelation(res, tree)$p.value)
  expected = tests(complete, d[ok, ], dist[ok, ok], ape::drop.tip(tree, which(!ok)))
  expect_false(anyNA(unlist(expected)))
  expect_equal(tests(res, d, dist, tree), expected)
  expect_equal(tests(res, d[ok, ], dist[ok, ok], ape::drop.tip(tree, which(!ok))), expected) # predictors without the omitted observations

  # one message, also for plots with several tests
  for(f in list(plot, testResiduals, function(x) plotResiduals(x, d$x), function(x) testSpatialAutocorrelation(x, d$x, d$y)))
    expect_equal(sum(grepl("have no residual", capture_messages(f(res)))), 1)

  # NA in the group variable of plotResiduals() is not reported as missing residual
  d$h = rep(c("a", "b", NA), 20)
  d$resp = rpois(n, 5)
  expect_no_message(plotResiduals(simulateResiduals(glm(resp ~ x, family = poisson, data = d), n = 50), ~ x | h == "a", quantreg = FALSE), message = "have no residual")
})

test_that("predictors can have one value per row of the data (#134)", {
  set.seed(1)
  d = createData(sampleSize = 100, family = poisson())
  d$z = runif(100)
  d$Environment1[c(5, 20)] = NA
  d = d[sample(100), ] # row names differ from positions
  res = simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = d, subset = x > 0.1), n = 50)
  expect_message(testQuantiles(res, d$z, plot = FALSE), "one value per row of the data")
  expect_identical(getPredictor(res, d$z), getPredictor(res, ~z))
  expect_identical(getPredictor(res, d$group), getPredictor(res, ~group))
  expect_equal(residuals(recalculateResiduals(res, group = d$group)), residuals(recalculateResiduals(res, group = ~group)))
  dist = as.matrix(dist(d[, c("x", "y")]))
  expect_equal(testSpatialAutocorrelation(res, distMat = dist, plot = FALSE)$p.value, testSpatialAutocorrelation(res, ~x, ~y, plot = FALSE)$p.value)
  expect_error(testSpatialAutocorrelation(res, distMat = cbind(dist, dist), plot = FALSE), "must be a square matrix")
  expect_error(testSpatialAutocorrelation(res, distMat = dist[1:50, 1:50], plot = FALSE), "one row and column per residual")

  # NA in the subset variable
  res = simulateResiduals(glm(observedResponse ~ x, family = poisson, data = d, subset = Environment1 > -0.5), n = 50)
  expect_identical(getPredictor(res, d$z), getPredictor(res, ~z))

  # data sorted after the fit: the order of the vector is unknown
  dSorted = d
  res = simulateResiduals(lm(log(observedResponse + 1) ~ Environment1, data = dSorted), n = 50)
  dSorted = dSorted[order(dSorted$z), ]
  expect_error(testQuantiles(res, d$z, plot = FALSE), "do not have the same length")
  d = d[order(d$Environment1), ]
  d = dSorted = d[order(is.na(d$Environment1), decreasing = TRUE), ]
  res = simulateResiduals(lm(log(observedResponse + 1) ~ Environment1, data = dSorted), n = 50)
  dSorted = dSorted[order(dSorted$Environment1), ] # only the rows with NAs move
  expect_error(testQuantiles(res, d$z, plot = FALSE), "do not have the same length")
  dSorted = rbind(d[-1, ], new = d[2, ]) # a row with NA replaced by another row
  expect_error(testQuantiles(res, d$z, plot = FALSE), "do not have the same length")
})
