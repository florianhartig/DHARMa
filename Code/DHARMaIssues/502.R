# Issue 502 (PR #646, 9ac0daa): simulateResiduals() stores fittedPredictedResponse as expected successes for k/n models.
# Part A: testDispersion() is unchanged by the move (it read getFittedResponse() before, the stored field now).
# Part B: budworm example of the vignette: testQuantiles() p-values before and after (also over seeds 1-20).
# Part C: betabinomial dispersion parameter of glmmTMB on non-overdispersed k/n data (why a test model uses overdispersed data).
# Results and discussion: 502.md.
# Usage: Rscript 502.R <library with the DHARMa version to test>;
#   compared versions: 10cc3cf (before) and 9ac0daa (after). The outputs of both runs are compared with diff.
# Recorded results: 502.md. R 4.6.2, MASS 7.3.66, lme4 2.1.0, glmmTMB 1.1.15.2, mgcv 1.9.4, mgcViz 0.2.1, qgam 2.0.0.
# Runtime: about 1 min.

lib = commandArgs(trailingOnly = TRUE)[1]
library(DHARMa, lib.loc = lib)
suppressMessages({library(lme4); library(glmmTMB); library(mgcv)})
cat("DHARMa library:", lib, "\n")

###### Part A: testDispersion, statistic and p-value ######
set.seed(1)
d = data.frame(x = runif(200), N = sample(c(2, 5, 50), 200, replace = TRUE), group = factor(rep(1:20, 10)))
d$k = rbinom(200, d$N, plogis(d$x + rnorm(200)))
d$prop = d$k / d$N
d$count = rpois(200, exp(d$x + rnorm(200, 0, 0.3)))
d$y = d$x + rnorm(200) + rep(rnorm(20), 10)

models = list(
  glm_cbind    = glm(cbind(k, N - k) ~ x, family = binomial, data = d),
  glm_weights  = glm(prop ~ x, family = binomial, weights = N, data = d),
  glmer_cbind  = suppressWarnings(glmer(cbind(k, N - k) ~ x + (1|group), family = binomial, data = d)),
  tmb_cbind    = glmmTMB(cbind(k, N - k) ~ x + (1|group), family = binomial, data = d),
  tmb_weights  = glmmTMB(prop ~ x + (1|group), family = binomial, weights = N, data = d),
  gam_cbind    = gam(cbind(k, N - k) ~ s(x), family = binomial, data = d),
  glm_poisson  = glm(count ~ x, family = poisson, data = d),
  lmer         = lmer(y ~ x + (1|group), data = d))

out = list()
for (nm in names(models)) {
  res = simulateResiduals(models[[nm]], n = 250, seed = 123)
  g = recalculateResiduals(res, group = d$group)
  s = recalculateResiduals(res, sel = which(d$x > 0.3))
  for (v in c("ungrouped", "grouped", "sel")) {
    r = switch(v, ungrouped = res, grouped = g, sel = s)
    t = testDispersion(r, plot = FALSE)
    out[[paste(nm, v)]] = c(t$statistic, p = t$p.value)
  }
}
# createDHARMa object (stored field is user-supplied, unchanged by the PR)
sims = simulate(models$glm_poisson, 100)
cd = createDHARMa(as.matrix(sims), d$count, fittedPredictedResponse = fitted(models$glm_poisson), integerResponse = TRUE)
t = testDispersion(cd, plot = FALSE); out[["createDHARMa"]] = c(t$statistic, p = t$p.value)
print(do.call(rbind, out), digits = 10)

###### Part B: budworm (vignette, section "Budworm example") ######
data = structure(list(N_parasitized = c(226, 689, 481, 960, 1177, 266, 
46, 4, 884, 310, 19, 4, 7, 1, 3, 0, 365, 388, 369, 829, 532, 
5), N_adult = c(1415, 2227, 2854, 3699, 2094, 376, 8, 1, 1379, 
323, 2, 2, 11, 2, 0, 1, 1394, 1392, 1138, 719, 685, 3), density.attack = 
  c(216.461273226486, 
214.662143448767, 251.881252132684, 400.993643475831, 207.897856251888, 
57.0335141562012, 6.1642552100285, 0.503930659141302, 124.673812637575, 
27.3764667492035, 0.923453215863429, 0.399890030241684, 0.829818131526174, 
0.146640466903247, 0.216795117773948, 0.215498663908284, 110.635445098884, 
91.3766566822467, 126.157080458047, 82.9699108890686, 61.0476207779938, 
0.574539291305784), Plot = structure(c(1L, 1L, 1L, 1L, 1L, 1L, 
1L, 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 3L, 3L, 3L, 3L, 3L, 3L
), levels = c("1", "2", "3", "4"), class = "factor"), PY = c("p1y82", 
"p1y83", "p1y84", "p1y85", "p1y86", "p1y87", "p1y88", "p1y89", 
"p2y86", "p2y87", "p2y88", "p2y89", "p2y90", "p2y91", "p2y92", 
"p2y93", "p3y88", "p3y89", "p3y90", "p3y91", "p3y92", "p3y93"
), Year = c(82, 83, 84, 85, 86, 87, 88, 89, 86, 87, 88, 89, 90, 
91, 92, 93, 88, 89, 90, 91, 92, 93), ID = 1:22), names = c("N_parasitized", 
"N_adult", "density.attack", "Plot", "PY", "Year", "ID"), row.names = c("p1y82", 
"p1y83", "p1y84", "p1y85", "p1y86", "p1y87", "p1y88", "p1y89", 
"p2y86", "p2y87", "p2y88", "p2y89", "p2y90", "p2y91", "p2y92", 
"p2y93", "p3y88", "p3y89", "p3y90", "p3y91", "p3y92", "p3y93"
), class = "data.frame")
data$logDensity = log10(data$density.attack + 1)
mod1 = glm(cbind(N_parasitized, N_adult) ~ logDensity, data = data, family = binomial)
mod2 = glmmTMB(cbind(N_parasitized, N_adult) ~ logDensity + (1|ID), data = data, family = betabinomial)
mod3 = glmmTMB(cbind(N_parasitized, N_adult) ~ logDensity + I(logDensity^2) + (1|ID), data = data, family = betabinomial)
for (nm in c("mod1", "mod2", "mod3")) {
  res = simulateResiduals(get(nm), seed = 123)   # same default seed as in the vignette plots
  cat(nm, "testQuantiles p =", signif(testQuantiles(res, plot = FALSE)$p.value, 3),
      " testDispersion p =", signif(testDispersion(res, plot = FALSE)$p.value, 3), "\n")
}

# The p-values depend on the randomization seed (22 observations): share of 20 seeds with testQuantiles p < 0.05
for (nm in c("mod2", "mod3")) {
  p = sapply(1:20, function(s) testQuantiles(simulateResiduals(get(nm), seed = s), plot = FALSE)$p.value)
  cat(nm, "seeds 1-20: median p =", signif(median(p), 2), ", share p < 0.05 =", mean(p < 0.05), "\n")
}

###### Part C: why the betabinomial test model was refitted to overdispersed data (R-devel CI failure) ######
# On non-overdispersed k/n data the betabinomial dispersion parameter runs towards the boundary.
cat("\nbetabinomial dispersion parameter (glmmTMB sigma), createData(binomialTrials = 20), seeds 1-6:\n")
for (od in c(0, 1)) for (s in 1:6) {
  set.seed(s)
  d = createData(sampleSize = 200, overdispersion = od, randomEffectVariance = 0, family = binomial(), binomialTrials = 20)
  m = suppressWarnings(glmmTMB(cbind(observedResponse1, observedResponse0) ~ Environment1 + (1|group),
                               family = betabinomial(), data = d))
  cat("overdispersion", od, "seed", s, "dispersion =", signif(sigma(m), 3), " pdHess =", m$sdr$pdHess, "\n")
}
