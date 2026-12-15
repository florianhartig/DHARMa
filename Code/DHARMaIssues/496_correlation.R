# Issue 496 (and 630): do MASS::glm.nb and glmmTMB give the same residuals for the same model?
# Compares DHARMa before (6d70a6e) and after (10cc3cf, PR #644) the seed change.
# Usage (from Code/DHARMaIssues): Rscript 496_correlation.R <library with the DHARMa version to test>
# Recorded results: see 496.md. Versions of the recorded run: R 4.6.2, MASS 7.3.66, glmmTMB 1.1.15.2.
# Data: the `clusters` data.frame at the top of 496.R. Runtime: < 1 min.

lib = commandArgs(trailingOnly = TRUE)[1]
library(DHARMa, lib.loc = lib)
library(MASS)
library(glmmTMB)

exprs = parse("496.R")            # run from Code/DHARMaIssues
eval(exprs[[1]])                  # defines `clusters`

m.1 = glm.nb(Cancers ~ Distance, data = clusters)
m.2 = glmmTMB(Cancers ~ Distance, family = nbinom2, data = clusters)

cat("DHARMa", as.character(packageVersion("DHARMa")), "\n")
for (s in c(123, 1:4)) {
  r1 = simulateResiduals(m.1, plot = FALSE, n = 5000, seed = s)
  r2 = simulateResiduals(m.2, plot = FALSE, n = 5000, seed = s)
  cat("seed", s, "cor(MASS, glmmTMB) =", round(cor(residuals(r1), residuals(r2)), 4),
      " max abs diff =", round(max(abs(residuals(r1) - residuals(r2))), 4), "\n")
}
