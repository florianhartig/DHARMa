
test_that("ensureDHARMa", {

  set.seed(123)

  testData = createData(sampleSize = 200, overdispersion = 3, pZeroInflation = 0.4, randomEffectVariance = 0)

  pred = testData$Environment1

  fittedModel <- glm(observedResponse ~ Environment1 , family = "poisson", data = testData)

  expect_error(getSimulations(fittedModel, 1, type = "refdt"), "should be one of")

  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  expect_s3_class(DHARMa:::ensureDHARMa(simulationOutput), "DHARMa")
  expect_error(DHARMa:::ensureDHARMa(simulationOutput$scaledResiduals), "DHARMa")
  expect_error(DHARMa:::ensureDHARMa(fittedModel), "DHARMa")

  expect_s3_class(DHARMa:::ensureDHARMa(simulationOutput, convert = T), "DHARMa")
  expect_s3_class(DHARMa:::ensureDHARMa(simulationOutput$scaledResiduals, convert = T), "DHARMa")
  expect_s3_class(DHARMa:::ensureDHARMa(fittedModel, convert = T), "DHARMa")
  expect_error(DHARMa:::ensureDHARMa(matrix(rnorm(100), nrow = 4), convert = T))
  expect_error(DHARMa:::ensureDHARMa(list(c = 1), convert = T))

  expect_s3_class(DHARMa:::ensureDHARMa(fittedModel, convert = "Model"), "DHARMa")
  expect_error(DHARMa:::ensureDHARMa(simulationOutput$scaledResiduals, convert = "Model"))
  expect_error(DHARMa:::ensureDHARMa(matrix(rnorm(100))), "DHARMa")

  DHARMa:::ensurePredictor(simulationOutput, predictor = pred)
  DHARMa:::ensurePredictor(simulationOutput)
  DHARMa:::ensurePredictor(simulationOutput, predictor = testData$observedResponse)
  expect_error(DHARMa:::ensurePredictor(simulationOutput, predictor = c(1,2,3)))

  # testResiduals tests distribution, dispersion and outliers
  expect_error(testQuantiles(simulationOutput$scaledResiduals))

})



test_that("randomSeed", {

  runif(1)
  # testing the function in standard settings
  currentSeed = .Random.seed
  x = getRandomState(123)
  runif(1)
  x$restoreCurrent()
  expect_true(all(.Random.seed == currentSeed))

  # if no seed was set in env, this will also be restored

  rm(.Random.seed, envir = globalenv()) # now, there is no random seed
  x = getRandomState(123)
  expect_true(exists(".Random.seed"))  # TRUE
  runif(1)
  x$restoreCurrent()
  expect_false(exists(".Random.seed")) # False
  runif(1) # re-create a seed

  # with seed = false
  currentSeed = .Random.seed
  x = getRandomState(FALSE)
  runif(1)
  x$restoreCurrent()
  expect_false(all(.Random.seed == currentSeed))

  # with seed = NULL
  currentSeed = .Random.seed
  x = getRandomState(NULL)
  runif(1)
  x$restoreCurrent()
  expect_true(all(.Random.seed == currentSeed))

})



test_that("hasWeights", {

  set.seed(123)

  # k/n binomial data: observedResponse1 = successes out of 20
  d = createData(sampleSize = 200, overdispersion = 0, randomEffectVariance = 0,
                 family = binomial(), binomialTrials = 20)
  d$prop = d$observedResponse1 / 20
  d$y01 = as.numeric(d$prop > 0.5)
  w = rep(c(1, 2), each = 100)

  # no weights
  m = suppressWarnings(glm(prop ~ Environment1, family = binomial, data = d)) # non-integer successes
  expect_false(DHARMa:::hasWeights(m))

  # proportion response + number of trials as weights: no warning (issue #540)
  m = glm(prop ~ Environment1, family = binomial, data = d, weights = rep(20, 200))
  expect_false(DHARMa:::hasWeights(m))

  # 0/1 response with prior weights
  m = glm(y01 ~ Environment1, family = binomial, data = d, weights = w)
  expect_true(DHARMa:::hasWeights(m))

  # factor response with prior weights
  d$yFactor = factor(ifelse(d$y01 == 1, "yes", "no"))
  m = glm(yFactor ~ Environment1, family = binomial, data = d, weights = w)
  expect_true(DHARMa:::hasWeights(m))

  # cbind response + weights
  m = glm(cbind(observedResponse1, observedResponse0) ~ Environment1,
          family = binomial, data = d, weights = w)
  expect_true(DHARMa:::hasWeights(m))

  # non-integer weights in binomial (glm warns about non-integer #successes)
  m = suppressWarnings(glm(prop ~ Environment1, family = binomial, data = d,
                           weights = rep(c(20, 20.5), each = 100)))
  expect_true(DHARMa:::hasWeights(m))

  # poisson with prior weights
  dp = createData(sampleSize = 200, randomEffectVariance = 0, family = poisson())
  m = glm(observedResponse ~ Environment1, family = poisson, data = dp, weights = w)
  expect_true(DHARMa:::hasWeights(m))

  # weights that are all 1 are not prior weights (gamm4 passes them to glmer)
  m = glm(observedResponse ~ Environment1, family = poisson, data = dp, weights = rep(1, 200))
  expect_false(DHARMa:::hasWeights(m))

})

test_that("runBenchmarks", {

  expect_no_warning(runBenchmarks(function() runif(2), nRep = 3))
  i = 0
  withNA = function() {i <<- i + 1; c(runif(1), if (i == 1) NA else runif(1))}
  expect_warning(runBenchmarks(withNA, nRep = 3), "NA values")

  # one statistic (#628)
  out = runBenchmarks(function() runif(1), nRep = 3)
  expect_equal(dim(out$simulations), c(3, 3))
  expect_no_error(plot(out))
  out = runBenchmarks(function(control) runif(1), controlValues = c(0, 1), nRep = 3)
  expect_equal(dim(out$simulations), c(6, 3))
  expect_no_error(plot(out))
  out = runBenchmarks(function() c(p = runif(1)), nRep = 3)
  expect_equal(colnames(out$simulations)[1], "p")
  expect_equal(colnames(out$summaries$propSignificant), c("controlValues", "p"))

})

test_that("runBenchmarks results are reproducible (#704)", {

  returnStatistics = function(control = 0) c(runif(1), rnorm(1, control))
  runSims = function(...) runBenchmarks(returnStatistics, controlValues = c(0, 1), nRep = 5, ...)$simulations

  # seed argument, or set.seed() before the call; replicates and calls differ
  expect_identical(runSims(seed = 1), runSims(seed = 1))
  set.seed(1); out1 = runSims(); out2 = runSims()
  set.seed(1); expect_identical(runSims(), out1)
  expect_false(any(out1[, 1] %in% out2[, 1]))
  expect_equal(anyDuplicated(out1[, 1]), 0)
  expect_error(runSims(seed = FALSE), "seed must be a number or NULL")

  # random state of the session is restored
  set.seed(1); x = runif(1)
  set.seed(1); runSims(seed = 5)
  expect_identical(runif(1), x)

  # same results on a cluster
  skip_on_cran()
  expect_identical(suppressMessages(runSims(seed = 1, parallel = 2)), runSims(seed = 1))
  out = suppressMessages(runBenchmarks(function() runif(2), nRep = 5, seed = 1, parallel = 2))
  expect_identical(out$simulations, runBenchmarks(function() runif(2), nRep = 5, seed = 1)$simulations)

  expect_message(runSims(parallel = 1), "by hand to 1")

  # also with other random number generators
  kind = RNGkind("L'Ecuyer-CMRG"); on.exit(RNGkind(kind[1]))
  expect_identical(suppressMessages(runSims(seed = 1, parallel = 2)), runSims(seed = 1))

})

test_that("PIT residuals are exactly uniform, outliers are the outer cells (#653)", {

  set.seed(123)
  n = 20000; nSim = 20

  # continuous: previously on the grid k/nSim
  sims = matrix(rnorm(n * nSim), n)
  obs = rnorm(n)
  res = getQuantile(sims, obs, integerResponse = FALSE)
  expect_false(any(res == 0 | res == 1))
  expect_gt(ks.test(res, punif)$p.value, 0.01)
  k = rowSums(sims < obs)
  expect_identical(isOutlier(res, nSim), k == 0 | k == nSim) # outside the envelope
  expect_identical(isOutlier(c(0, 0.01, 0.99, 1), NULL), c(TRUE, FALSE, FALSE, TRUE)) # vector without nSim

  # traditional residuals: outliers are exactly 0 / 1
  resTrad = getQuantile(sims, obs, integerResponse = FALSE, method = "traditional")
  expect_identical(isOutlier(resTrad, nSim), resTrad == 0 | resTrad == 1)

  # discrete: ties randomized within the cell
  resPois = getQuantile(matrix(rpois(n * nSim, 3), n), rpois(n, 3), integerResponse = TRUE)
  expect_gt(ks.test(resPois, punif)$p.value, 0.01)
  expect_gt(binom.test(sum(isOutlier(resPois, nSim)), n, 2/(nSim + 1))$p.value, 0.01)

  # outliers(), testOutliers() and hist use the same definition
  simulationOutput = createDHARMa(sims[1:500, ], obs[1:500], fittedPredictedResponse = rep(0, 500))
  expect_equal(length(outliers(simulationOutput)),
               unname(testOutliers(simulationOutput, type = "binomial", plot = FALSE)$statistic))
  expect_equal(length(outliers(simulationOutput)), sum(k[1:500] == 0 | k[1:500] == nSim))

  # failed refits give NA simulations; traditional residuals of continuous data still work
  sims = matrix(rnorm(500), 50); sims[, 3] = NA
  expect_false(anyNA(getQuantile(sims, rnorm(50), integerResponse = FALSE, method = "traditional")))
  expect_error(getQuantile(sims, rnorm(50), integerResponse = FALSE, method = "PIT"), "NA values")
})

test_that("outliers(strict = TRUE) and warning for objects from DHARMa < 0.6.0 (#653)", {
  # rows: strictly below, tied with minimum, inside, tied with maximum, strictly above, NA
  sims = matrix(rep(c(1, 2, 3, 4, 4, 3, 2, 1, 2, 3), each = 6), nrow = 6)
  obs = c(0, 1, 2.5, 4, 5, NA)
  res = createDHARMa(sims, obs, integerResponse = TRUE)
  expect_equal(outliers(res, strict = TRUE), c(1, 5))
  expect_equal(outliers(res, strict = TRUE, return = "logical"), c(TRUE, FALSE, FALSE, FALSE, TRUE, NA))
  expect_true(all(outliers(res, strict = TRUE) %in% outliers(res)))
  expect_error(outliers(res, lowerQuantile = 0.1, strict = TRUE), "cannot be combined")
  # plots mark only strict outliers; residual vectors without simulations (and nSim) use 0 and 1
  expect_identical(plotOutlier(res), c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(plotOutlier(ensureDHARMa(c(0, 0.5, 1), convert = TRUE)), c(TRUE, FALSE, TRUE))
  # rotated residuals: the same outliers as in testOutliers(), not those of the unrotated values
  set.seed(1)
  rotated = createDHARMa(matrix(rnorm(400), 4), c(3, 3, 0, NA), rotation = 0.9 + 0.1 * diag(4))
  expect_identical(which(plotOutlier(rotated)), outliers(rotated))
  expect_false(identical(outliers(rotated), outliers(rotated, strict = TRUE)))

  res = createDHARMa(sims[-6, ], obs[-6], integerResponse = TRUE)
  expect_silent(ensureDHARMa(res))
  old = res; old$DHARMaVersion = NULL
  DHARMaState$oldObjectWarned = FALSE
  expect_warning(ensureDHARMa(old), "DHARMa < 0.6.0")
  expect_silent(ensureDHARMa(old)) # once per session
  DHARMaState$oldObjectWarned = FALSE
  old$method = "traditional"
  expect_silent(ensureDHARMa(old))
})

test_that("createData(hasNA = TRUE) sets the first value of Environment1 to NA (#672)", {
  d = createData(sampleSize = 20, binomialTrials = 5, hasNA = TRUE)
  expect_true(is.na(d$Environment1[1]))
  expect_false(anyNA(d$observedResponse1))
  d = createData(sampleSize = 20, replicates = 2, hasNA = TRUE)
  expect_true(all(sapply(d, function(x) is.na(x$Environment1[1]))))
})
