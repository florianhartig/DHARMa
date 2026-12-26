
doClassFunctions <- function(simulationOutput){
  print(simulationOutput)
  expect_true(class(residuals(simulationOutput)) == "numeric")
}

doPlots <- function(simulationOutput, testData){
  plot(simulationOutput, quantreg = T, rank = F, asFactor = T)
  plot(simulationOutput, quantreg = F, rank = F)

  plot(simulationOutput, quantreg = T, rank = T)
  plot(simulationOutput, quantreg = F, rank = T)

  # qq plot
  plotQQunif(simulationOutput = simulationOutput)

  # residual vs. X plots, various options
  plotResiduals(simulationOutput)
  plotResiduals(simulationOutput, rank = T, quantreg = F)
  plotResiduals(simulationOutput, quantiles = 0.5)
  plotResiduals(simulationOutput, quantiles = c(0.3, 0.6))
  plotResiduals(simulationOutput$scaledResiduals, form =
                  simulationOutput$fittedPredictedResponse)

  # hist
  hist(simulationOutput)
}

doTests <- function(simulationOutput, testData){
  testUniformity(simulationOutput = simulationOutput)
  testZeroInflation(simulationOutput = simulationOutput)
  testTemporalAutocorrelation(simulationOutput = simulationOutput, time = testData$time)
  testSpatialAutocorrelation(simulationOutput = simulationOutput, x = testData$x,
                             y = testData$y)
}

# currently not testing the following because of warning
#testOverdispersion(simulationOutput)
#testOverdispersion(simulationOutput, alternative = "both", plot = T)


# simulationOutput2 <- simulateResiduals(fittedModel = fittedModel, refit = T, n = 10) # n=10 is very low, set higher for serious tests
#
# print(simulationOutput2)
# plot(simulationOutput2, quantreg = F)
#
# testOverdispersion(simulationOutput2)
# testOverdispersion(simulationOutput2, alternative = "both", plot = T)
# testOverdispersionParametric(fittedModel)



test_that("Plots work",
          {
            skip_on_cran()
            testData = createData(sampleSize = 100, overdispersion = 0,
                                  randomEffectVariance = 0, family = binomial())
            fittedModel <- glm(observedResponse ~ Environment1 ,
                               family = "binomial", data = testData)
            simulationOutput <- simulateResiduals(fittedModel = fittedModel)
            doClassFunctions(simulationOutput)
            doPlots(simulationOutput, testData)
            doTests(simulationOutput, testData)


            testData = createData(sampleSize = 100, overdispersion = 0,
                                  randomEffectVariance = 2, numGroups = 4,
                                  family = gaussian())
            fittedModel <- glm(observedResponse ~ group , data = testData)
            simulationOutput <- simulateResiduals(fittedModel = fittedModel)
            doClassFunctions(simulationOutput)
            doPlots(simulationOutput, testData)
            plotResiduals(simulationOutput, testData$group)
          }
)

test_that("different form arguments in plotResiduals work",
          {
            testData = createData(100, hasNA = TRUE, randomEffectVariance = 2, numGroups = 10)
            fittedModel <- lme4::glmer(observedResponse ~ Environment1 + (Environment1|group),
                               family = "poisson", data = testData)
            simulationOutput <- simulateResiduals(fittedModel = fittedModel)

            expect_no_error(plotResiduals(simulationOutput, form = ~Environment1))
            expect_no_error(plotResiduals(simulationOutput, form = ~Environment1|group=="1"))
            expect_no_error(plotResiduals(simulationOutput, form = ~x))
            expect_no_error(plotResiduals(simulationOutput, form = ~.))
            offsetModel = glm(observedResponse ~ Environment1, family = "poisson", data = testData, offset = log(abs(Environment1) + 1))
            expect_no_error(plotResiduals(simulateResiduals(offsetModel), form = ~.)) # "(offset)" column
            expect_message(plotResiduals(simulationOutput, form = testData$Environment1), "rows not used in the fit [(]1 of 100[)]") # one value per row of the data (#134)
            expect_error(plotResiduals(simulationOutput, form = testData$Environment1[-(1:2)]), "same length")

            # one panel per group level (issue #573)
            n = 0
            setHook("plot.new", function() n <<- n + 1)
            on.exit(setHook("plot.new", NULL, "replace"))
            plotResiduals(simulationOutput, form = ~Environment1|group, quantreg = FALSE)
            expect_equal(n, 10)

            # one panel per selected group level (issue #596)
            n = 0
            plotResiduals(simulationOutput, form = ~Environment1|group %in% c("1", "3"), quantreg = FALSE)
            expect_equal(n, 2)
            expect_error(plotResiduals(simulationOutput, form = ~Environment1|group %in% c("1", "99")), "find specified group level")
            expect_error(plotResiduals(simulationOutput, form = ~Environment1|group != "1"), "group levels")
            expect_message(plotResidualsAll(simulationOutput, predictorNames = "Environment1", quantreg = FALSE), "deprecated")

            # absoluteDeviation also for a selected group level (#597)
            set.seed(1)
            testData = createData(200, numGroups = 2, randomEffectVariance = 0)
            simulationOutput <- simulateResiduals(glm(observedResponse ~ Environment1, family = "poisson", data = testData))
            expect_false(isTRUE(all.equal(plotResiduals(simulationOutput, form = ~Environment1|group == "1")$pvals,
                           plotResiduals(simulationOutput, form = ~Environment1|group == "1", absoluteDeviation = TRUE)$pvals)))

            # jitterPoints for numeric and categorical predictors (#616)
            x = c(1, 1, 3, 3)
            expect_identical(jitterPredictor(x, FALSE), x)
            expect_identical(jitterPredictor(x, 0), x)
            set.seed(1); r = runif(1); set.seed(1)
            j = jitterPredictor(x, 0.1)
            expect_identical(runif(1), r) # user's random state unchanged
            expect_true(all(j != x & abs(j - x) <= 0.2))
            expect_no_error(plotResiduals(simulationOutput, form = ~Environment1, jitterPoints = TRUE, quantreg = FALSE))
            expect_no_error(plotResiduals(simulationOutput, form = testData$group, jitterPoints = FALSE))

            # default xlab without data$ prefix for vector form (#616)
            lab = NULL
            local_mocked_bindings(testCategorical = function(...) lab <<- list(...)$xlab)
            plotResiduals(simulationOutput, form = testData$group)
            expect_equal(lab, "group")
          }
)

test_that("plotQQunif legends show test results and their interpretation (#563)",
          {
            simulationOutput = simulateResiduals(glm(observedResponse ~ Environment1, family = "poisson", data = createData(50)))
            legendText = function(statistic, p.value, testUniformity = FALSE, outliers = NULL){
              out = NULL
              # text of each legend line; for the arrow lines (plotmath calls), the text after the arrow
              local_mocked_bindings(testDispersion = function(...) list(statistic = c(dispersion = statistic), p.value = p.value),
                                    testUniformity = function(...) list(p.value = 0.5),
                                    testOutliers = function(...) outliers,
                                    legend = function(x, legend, text.col, ...) out <<- c(out, sapply(legend, function(l) if(is.call(l)) l[[length(l)]] else l), text.col))
              plotQQunif(simulationOutput, testUniformity = testUniformity, testOutliers = !is.null(outliers))
              out
            }
            # outlier legend (shown before the dispersion legend): direction from binomial (null.value) or bootstrap (conf.int) output
            signal = getOption("DHARMaSignalColor")
            expect_equal(legendText(1.5, 0.3, outliers = list(p.value = 0.001, estimate = 0, null.value = 0.008))[1:3],
                         c("Outlier test: p=0.001", "Too few outliers", signal))
            expect_equal(legendText(1.5, 0.3, outliers = list(p.value = 0.001, estimate = 0.05, conf.int = c(0, 0.02)))[1:3],
                         c("Outlier test: p=0.001", "Too many outliers", signal))
            expect_equal(legendText(1.5, 0.3, outliers = list(p.value = 0.3, estimate = 0.01, null.value = 0.008))[1:3],
                         c("Outlier test: p=0.3", "No outlier problem", "black"))
            expect_equal(legendText(1.5, 0.001), c("Dispersion 1.5, p=0.001", "Overdispersion", getOption("DHARMaSignalColor")))
            expect_equal(legendText(0.5, 0.001), c("Dispersion 0.5, p=0.001", "Underdispersion", getOption("DHARMaSignalColor")))
            expect_equal(legendText(1.5, 0.3), c("Dispersion 1.5, p=0.3", "No dispersion problem", "black"))
            expect_equal(legendText(NA, NA), c("Dispersion NA, p=NA", "Test not available", "black"))
            # dispersion legend below the KS test legend
            expect_equal(legendText(1.5, 0.3, testUniformity = TRUE),
                         c("KS test: p=0.5", "No distribution problem", "black",
                           "", "", "", "Dispersion 1.5, p=0.3", "No dispersion problem", "black"))
          }
)



test_that("test plots interpret results with the threshold p < 0.05 (#650)",
          {
            signal = getOption("DHARMaSignalColor")
            expect_equal(interpretTest(0.05, testTexts$dispersion, TRUE), list(text = "No dispersion problem", col = "black"))
            expect_equal(interpretTest(0.049, testTexts$dispersion, TRUE), list(text = "Overdispersion", col = signal))
            expect_equal(interpretTest(0.049, testTexts$dispersion, FALSE)$text, "Underdispersion")
            expect_equal(interpretTest(NA, testTexts$dispersion, NA), list(text = "Test not available", col = "black"))
            expect_equal(interpretTest(0.01, testTexts$levene, FALSE)$text, "Unequal variances between groups") # no direction
            expect_equal(interpretTest(0.5, testTexts$levene)$text, "No variance problem")

            set.seed(123)
            testData = createData(sampleSize = 200, overdispersion = 2, family = poisson())
            simulationOutput = simulateResiduals(glm(observedResponse ~ Environment1, family = "poisson", data = testData))
            titles = function(f){
              out = NULL
              plot.new() # abline() etc. need an open plot, as hist() is mocked
              local_mocked_bindings(title = function(main = NULL, ...) out <<- c(out, main),
                                    hist = function(x, main = NULL, ...) out <<- c(out, main))
              f
              out[out != ""]
            }
            expect_equal(titles(testOutliers(simulationOutput, type = "binomial")), "Outlier test: Too many outliers")
            expect_match(titles(testDispersion(simulationOutput)), "\nOverdispersion$")
            expect_match(titles(testCategorical(simulationOutput, catPred = testData$group)),
                         "^(KS tests per group|Levene test): ", all = TRUE)
            # direction from observed vs. simulated summary, also for negative summaries; texts of length 2
            expect_match(titles(testGeneric(simulationOutput, summary = function(x) -var(x))), "\nObserved smaller than simulated$")
            expect_match(titles(testGeneric(simulationOutput, summary = var, interpretation = c("Problem", "OK"))), "\nProblem$")
            expect_error(testGeneric(simulationOutput, summary = var, interpretation = "Problem"), "length 2 or 3")
          }
)


test_that("plotQQunif draws with base R; options of gap::qqunif() give a warning (#648)", {
  set.seed(1)
  simulationOutput = simulateResiduals(glm(observedResponse ~ Environment1, family = "poisson", data = createData(50)))
  expect_no_warning(plotQQunif(simulationOutput, xlab = "x", ylab = "y"))
  expect_no_warning(plotQQunif(simulationOutput, logscale = FALSE))
  expect_warning(plotQQunif(simulationOutput, ci = TRUE), "no longer supported")
  expect_warning(plotQQunif(simulationOutput, logscale = TRUE), "no longer supported")
})


test_that("plots and tests do not change the random state (#619)", {
  set.seed(1)
  testData = createData(sampleSize = 100, family = poisson(), randomEffectVariance = 0)
  res = simulateResiduals(glm(observedResponse ~ Environment1, family = "poisson", data = testData), n = 100)
  bootstrap = function(x) testOutliers(x, type = "bootstrap", plot = FALSE)
  state = .Random.seed
  for(f in list(plot, plotResiduals, testResiduals, testQuantiles, bootstrap)){
    f(res)
    expect_identical(.Random.seed, state)
    assign(".Random.seed", state, envir = globalenv()) # independent checks
  }
  # bootstrap with randomized residuals: same result from another random state
  first = bootstrap(res)
  runif(1)
  expect_identical(bootstrap(res), first)
  # the fixed seed does not repeat the random numbers of the simulations (too many expected outliers)
  set.seed(123)
  res = createDHARMa(matrix(rpois(200 * 250, 1), 200), rpois(200, 1), integerResponse = TRUE)
  expected = as.numeric(sub(".*expected: ([0-9.]+).*", "\\1", names(bootstrap(res)$estimate)))
  expect_lt(abs(expected - 2 / 251), 0.002)
})
