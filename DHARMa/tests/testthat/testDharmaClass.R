
test_that("createDHARMa works", {

  testData = createData(sampleSize = 200, family = poisson(),
                        randomEffectVariance = 0, numGroups = 5)
  fittedModel <- glm(observedResponse ~ Environment1,
                     family = "poisson", data = testData)
  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  truth = testData$observedResponse
  pred = simulationOutput$fittedPredictedResponse
  simulatedResponse = simulationOutput$simulatedResponse

  sim = createDHARMa(simulatedResponse = simulatedResponse,
                     observedResponse = truth,
                     fittedPredictedResponse = pred,
                     integerResponse = T)
  expect_match(class(sim), "DHARMa")

  expect_message(sim2 <- createDHARMa(simulatedResponse = simulatedResponse,
                              observedResponse = truth), "No fitted predicted")
  expect_match(class(sim2), "DHARMa")

  # method is stored, as testOutliers(type = "bootstrap") uses it (#634)
  expect_equal(sim$method, "PIT")
  expect_warning(createDHARMa(simulatedResponse, truth, fittedPredictedResponse = pred[1:5]), "one value per observation")

  expect_message(sim3 <- createDHARMa(simulatedResponse = simulatedResponse, observedResponse = truth,
                      fittedPredictedResponse = pred, integerResponse = T,
                      method = "traditional"), "no longer recommended")
  expect_equal(sim3$method, "traditional")

  # message for method = "traditional" only with refit = FALSE (#660)
  expect_message(simulateResiduals(fittedModel, n = 10, method = "traditional"), "no longer recommended")
  expect_message(suppressWarnings(recalculateResiduals(simulationOutput, group = testData$group, method = "traditional")), "no longer recommended")
  expect_silent(simulateResiduals(fittedModel, n = 10))
  expect_no_message(refitted <- simulateResiduals(fittedModel, n = 5, refit = TRUE, method = "traditional"))
  expect_no_message(suppressWarnings(recalculateResiduals(refitted, group = testData$group, method = "traditional")))

})


test_that("recalcuateResiduals works", {

  testData = createData(sampleSize = 200, family = poisson(), numGroups = 20,
                        randomEffectVariance = 1)

  fittedModel <- glm(observedResponse ~ Environment1, family = "poisson",
                     data = testData)

  simulationOutput = simulateResiduals(fittedModel)

  ##### only grouping #####

  simulationOutput2 = recalculateResiduals(simulationOutput,
                                           group = testData$group)
  expect_true(length(residuals(simulationOutput2)) == simulationOutput2$nGroups)
  expect_equal(simulationOutput2$nObs, 20)
  expect_equal(suppressWarnings(recalculateResiduals(simulationOutput,
    group = testData$group, sel = testData$group %in% 1:3))$nGroups, 3)


  ##### only selection #####

  #error
  expect_error(recalculateResiduals(simulationOutput, sel = 1), "number of residuals < 2")

  #more than nObs in selection
  simulationOutput3 = recalculateResiduals(simulationOutput, sel = 1:400)
  expect_true(length(residuals(simulationOutput3))==simulationOutput3$nObs)

  #less than nObs in selection
  expect_warning(res2 <- recalculateResiduals(simulationOutput, sel = 1:2),
                 "less than 10 residuals")
  expect_true(length(residuals(res2)) == 2)

  expect_true(length(residuals(suppressWarnings(recalculateResiduals(
    simulationOutput, sel = c(1,6,8))))) == 3)

  expect_true(length(residuals(recalculateResiduals(
    simulationOutput, sel = testData$group == 1))) == 10)

  ##### selection and grouping #####
  # selection by different variables
  simulationOutput4 = recalculateResiduals(simulationOutput,
                                           sel = testData$group)
  expect_true(length(residuals(simulationOutput4)) ==
                nlevels(simulationOutput4$sel))


  #selecting = float   -   wrong dimensions (Sel has length 0)
  expect_true(length(residuals(recalculateResiduals(
    simulationOutput, sel = 1.0:20.0))) == 20)
  #just one group within the selection
  expect_error(recalculateResiduals(simulationOutput, group = testData$group,
                                    sel = 1.0:10.0), "number of residuals < 2")


  expect_true(length(residuals(recalculateResiduals(
    simulationOutput, sel = 1.5 :10.7))) == 10) # not checking float
  # simulationOutput2 = recalculateResiduals(simulationOutput, group = testData$group, sel = 1.5:10.6)    # not working, don´t has to work


  # selecting = negative Values
  expect_error(length(residuals(recalculateResiduals(
    simulationOutput, sel = -10 : 5))), "only 0's may be mixed with negative subscripts")
  expect_true(length(residuals(recalculateResiduals(simulationOutput,
                                                    sel = -10:-5))) == 194)

  # checking NULL functions
  simulationOutput3 = recalculateResiduals(simulationOutput, sel =  NULL)
  expect_true(length(residuals(simulationOutput3)) ==
                simulationOutput3$nObs)
  simulationOutput3 = recalculateResiduals(simulationOutput, group = NULL,
                                           sel = NULL)
  expect_true(length(residuals(simulationOutput3)) ==
                simulationOutput3$nObs)
  simulationOutput3 = suppressWarnings(recalculateResiduals(simulationOutput,
    group = NULL, sel = c(1:5,8,9), method = "PIT"))

  simulationOutput3 = suppressMessages(suppressWarnings(recalculateResiduals(simulationOutput,
    group = NULL, sel = c(1:5,8,9), method = "traditional")))
  expect_true(length(residuals(simulationOutput3)) ==
                length(simulationOutput3$sel))

  # checking for
  expect_no_error(suppressMessages(recalculateResiduals(simulationOutput,
                                           group = 1:simulationOutput$nObs,
                      sel = simulationOutput$nObs/2:simulationOutput$nObs,
                      method = "traditional")))

  expect_no_error(recalculateResiduals(simulationOutput,
                                           group = 1:simulationOutput$nObs,
                      sel = simulationOutput$nObs/3.5:simulationOutput$nObs,
                      method = "PIT"))

})



test_that("createDHARMa and recalculateResiduals: random draws in the arguments are not affected by the seed (#661)", {
  set.seed(1)

  a = createDHARMa(matrix(rnorm(100), 10), rnorm(10), fittedPredictedResponse = rep(0, 10))
  b = createDHARMa(matrix(rnorm(100), 10), rnorm(10), fittedPredictedResponse = rep(0, 10))
  expect_false(identical(a$observedResponse, b$observedResponse))
  expect_false(identical(a$simulatedResponse, b$simulatedResponse))

  sim = createDHARMa(matrix(rnorm(400), 40), rnorm(40), fittedPredictedResponse = rep(0, 40))
  g1 = recalculateResiduals(sim, group = sample(1:20, 40, replace = TRUE))
  g2 = recalculateResiduals(sim, group = sample(1:20, 40, replace = TRUE))
  expect_false(identical(g1$group, g2$group))
  s1 = suppressMessages(recalculateResiduals(sim, sel = sample(40, 20)))
  s2 = suppressMessages(recalculateResiduals(sim, sel = sample(40, 20)))
  expect_false(identical(s1$scaledResiduals, s2$scaledResiduals))
})

test_that("randomization is independent of data simulated with the same seed", {
  # runif() after set.seed(123) gave the predictor and the randomization of the residuals
  set.seed(123)
  n = 1000
  x = runif(n)
  g = rep(1:n, 2)
  res = createDHARMa(matrix(rpois(2 * n * 50, 1), 2 * n), rpois(2 * n, 1), fittedPredictedResponse = rep(1, 2 * n), integerResponse = TRUE)
  expect_lt(abs(cor(residuals(recalculateResiduals(res, sel = 1:n)), x)), 0.13)
  expect_lt(abs(cor(residuals(recalculateResiduals(res, group = g)), x)), 0.13)
  expect_lt(abs(cor(residuals(res)[1:n], x)), 0.13)

  # seed = FALSE: a new randomization in each call
  create = function(seed) residuals(createDHARMa(res$simulatedResponse, res$observedResponse, fittedPredictedResponse = rep(1, 2 * n), seed = seed))
  recalculate = function(seed) residuals(recalculateResiduals(res, group = g, seed = seed))
  expect_false(identical(create(FALSE), create(FALSE)))
  expect_false(identical(recalculate(FALSE), recalculate(FALSE)))
  # seed = NULL: the random state is restored
  state = .Random.seed
  create(NULL)
  expect_identical(.Random.seed, state)
  recalculate(NULL)
  expect_identical(.Random.seed, state)
})
