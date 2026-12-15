# Issue 630 / 496 (PR #644, 10cc3cf): the seed change shifted all residuals once. The k/n binomial test data of
# testModelTypes.R (data seed 1234) then gave a spatial-autocorrelation p-value < 0.001 by chance, so the test
# seed was changed to 2. This script reproduces that value and checks that the test is calibrated.
# Usage: Rscript 630_spatialSeed.R <library with the DHARMa version to test>
#   compared versions: 6d70a6e (before #644) and 10cc3cf (after). Recorded results: 496.md.
# R 4.6.2, DHARMa as given. Runtime: about 1 min.

lib = commandArgs(trailingOnly = TRUE)[1]
library(DHARMa, lib.loc = lib)
cat("DHARMa", as.character(packageVersion("DHARMa")), "\n")

# the same createData() calls as in testModelTypes.R up to testData$binomial_nk_matrix (order matters for the seed stream)
makeData = function(seed) {
  set.seed(seed)
  createData(sampleSize = 200, fixedEffects = c(1,0), overdispersion = 0, randomEffectVariance = 0, family = gaussian())
  createData(sampleSize = 200, overdispersion = 0, randomEffectVariance = 0.5, family = gaussian())
  createData(sampleSize = 200, randomEffectVariance = 0, family = binomial())
  createData(sampleSize = 200, fixedEffects = c(1,0), overdispersion = 0, randomEffectVariance = 0, family = binomial(), factorResponse = T)
  createData(sampleSize = 200, overdispersion = 0, randomEffectVariance = 0, family = binomial(), binomialTrials = 20)
}
spatialP = function(seed) {
  d = makeData(seed)
  m = glm(cbind(observedResponse1, observedResponse0) ~ Environment1, family = binomial, data = d)
  res = simulateResiduals(m, n = 200)   # default seed 123, as in runEverything()
  testSpatialAutocorrelation(res, x = d$x, y = d$y, plot = FALSE)$p.value
}

cat("data seed 1234: p =", signif(spatialP(1234), 3), "\n")
cat("data seed 2:    p =", signif(spatialP(2), 3), "\n")
p = sapply(1:100, spatialP)
cat("data seeds 1-100: share p < 0.05 =", mean(p < 0.05), ", share p < 0.001 =", mean(p < 0.001), ", min p =", signif(min(p), 3), "\n")
