library(lme4)
testData = createData(sampleSize = 200, family = poisson())
fittedModel <- glmer(observedResponse ~ Environment1 + (1|group),
                     family = "poisson", data = testData)

# refit to one new response, simulated with new random effects
newresp = getSimulations(fittedModel, nsim = 1, type = "refit",
                         simulateREs = "unconditional")[[1]]
refit = getPartialRefit(fittedModel, newresp)

# fixed effects and random-effect variance are those of fittedModel,
# only the random effects (conditional modes) are estimated again
fixef(refit)
fixef(fittedModel)
head(ranef(refit)$group)
