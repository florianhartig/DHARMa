library(lme4)
set.seed(123)

testData = createData(sampleSize = 100, overdispersion = 0.5, randomEffectVariance = 1)
fittedModel <- glmer(observedResponse ~ Environment1 + (1|group),
                     family = "poisson", data = testData)
simulationOutput <- simulateResiduals(fittedModel = fittedModel)

# default DHARMa dispersion test using simulations conditional on fitted REs
# (often conservative for mixed models, see type = "partialRefit" below)
testDispersion(simulationOutput)
testDispersion(simulationOutput, alternative = "less", plot = FALSE) # only underdispersion
testDispersion(simulationOutput, alternative = "greater", plot = FALSE) # only overdispersion

# DHARMa also implements the popular Pearson-chisq test that is also on the glmmWiki by Ben Bolker
# The issue with this test is that it requires the df of the model, which are not well defined
# for GLMMs. It is biased towards underdispersion, with bias getting larger with the number
# of RE groups. In doubt, only test for overdispersion
testDispersion(simulationOutput, type = "PearsonChisq", alternative = "greater")

# if refit = TRUE, a different test on simulated Pearson residuals will calculated (see help)
# (n = 20 here and below only to save run time, use at least the default of 250 in practice)
simulationOutput2 <- simulateResiduals(fittedModel = fittedModel, refit = TRUE, seed = 12, n = 20)
testDispersion(simulationOutput2)

# for mixed models (lme4, glmmTMB, spaMM): refits with all parameters except the
# random effects fixed, slower but more powerful, and more accurate for rare events and many groups
testDispersion(simulateResiduals(fittedModel, n = 20), type = "partialRefit")

# dispersion per group (needed e.g. for binomial 0/1 data, see vignette); do not group by a
# random effect of the model, which takes up the variation between groups
blocks = cut(testData$Environment1, 10)
simulationOutputAggregated = recalculateResiduals(simulationOutput, group = blocks)
testDispersion(simulationOutputAggregated)




