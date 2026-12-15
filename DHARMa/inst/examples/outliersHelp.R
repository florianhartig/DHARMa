testData = createData(sampleSize = 200, overdispersion = 1, family = poisson())
fittedModel <- glm(observedResponse ~ Environment1, family = "poisson", data = testData)
simulationOutput <- simulateResiduals(fittedModel = fittedModel)

# includes a random share of the observations tied with the most extreme simulations
outliers(simulationOutput)
# only observations strictly outside all simulations
outliers(simulationOutput, strict = TRUE)
