testData = createData(sampleSize = 200, overdispersion = 1, family = poisson())
fittedModel <- glm(observedResponse ~ Environment1, family = "poisson", data = testData)
simulationOutput <- simulateResiduals(fittedModel = fittedModel)

outliers(simulationOutput) # includes a random share of observations tied with the most extreme simulations
outliers(simulationOutput, strict = TRUE) # only observations strictly outside all simulations
