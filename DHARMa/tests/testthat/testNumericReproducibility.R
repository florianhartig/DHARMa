
test_that("residuals are numerically reproducible", {
  
  set.seed(123)
  
  library(lme4)
  
  testData = createData(sampleSize = 100, overdispersion = 0.5, family = poisson())
  fittedModel <- glmer(observedResponse ~ Environment1 + (1|group), 
                       family = "poisson", data = testData)
  
  simulationOutput <- simulateResiduals(fittedModel = fittedModel)

  # reference residuals in a file instead of a snapshot (unlike other tests, #602), because expect_snapshot_value()
  # cannot report the size of a shift below the tolerance; the shift is logged to follow dependency updates (#681, #662).
  # After an intended change, update with dput(residuals(simulationOutput), file).
  reference = dget(test_path("numericReproducibilityReference.txt"))
  maxShift = max(abs(residuals(simulationOutput) - reference))
  message("Numeric reproducibility: max(abs(residuals - reference)) = ", signif(maxShift, 3))
  expect_lt(maxShift, 0.01) # not expect_equal(), whose tolerance refers to the average, so that single residuals could move by 0.4 (#662)
})
