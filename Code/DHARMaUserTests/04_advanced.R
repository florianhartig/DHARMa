# User-perspective test 4: advanced use - refit = TRUE (incl. k/n binomial calibration),
# offsets, simulateREs options, createDHARMa(), runBenchmarks(), models fitted inside a function,
# data changed after fitting, further model types and families, data order of GLMMadaptive.
# No brms (compiles Stan).
source("Code/DHARMaUserTests/helper.R")
library(lme4); library(glmmTMB)
set.seed(5)

# k/n binomial with refit = TRUE: residuals of a correct model should be uniform,
# overdispersion should be detected (cf. #598)
n = 200; size = sample(1:25, n, TRUE); x = runif(n)
k = rbinom(n, size, plogis(-0.5 + x))
kOD = rbinom(n, size, plogis(-0.5 + x + rnorm(n)))
dk = data.frame(k, kOD, size, x, g = factor(sample(1:10, n, TRUE)))
for(cl in c("glm", "glmer", "glmmTMB")){
  fit = function(resp) switch(cl,
    glm = glm(as.formula(paste0("cbind(", resp, ", size - ", resp, ") ~ x")), family = binomial, data = dk),
    glmer = glmer(as.formula(paste0("cbind(", resp, ", size - ", resp, ") ~ x + (1|g)")), family = binomial, data = dk),
    glmmTMB = glmmTMB(as.formula(paste0("cbind(", resp, ", size - ", resp, ") ~ x + (1|g)")), family = binomial, data = dk))
  chk(paste(cl, "k/n refit, correct model, uniformity"), testUniformity(simulateResiduals(fit("k"), refit = TRUE, n = 50), plot = FALSE))
  chk(paste(cl, "k/n refit, overdispersion"), testDispersion(simulateResiduals(fit("kOD"), refit = TRUE, n = 50), plot = FALSE), expect = "detect")
}

# offsets in the formula and as argument should give the same residuals; a missing offset should be detected
d = createData(sampleSize = 200, family = poisson(), numGroups = 10)
d$area = runif(200, 1, 5); d$y2 = rpois(200, exp(log(d$area) + 0.5 * d$Environment1))
so1 = simulateResiduals(glm(y2 ~ Environment1 + offset(log(area)), family = poisson, data = d), seed = 1)
so2 = simulateResiduals(glm(y2 ~ Environment1, offset = log(area), family = poisson, data = d), seed = 1)
chk("offset in formula and as argument give the same residuals", stopifnot(isTRUE(all.equal(residuals(so1), residuals(so2)))))
chk("missing offset", testDispersion(simulateResiduals(glm(y2 ~ Environment1, family = poisson, data = d)), plot = FALSE), expect = "detect")

# simulateREs options and refit for mixed models
m = glmer(observedResponse ~ Environment1 + (1|group), family = poisson, data = d)
for(s in c("conditional", "unconditional")) chk(paste("glmer simulateREs =", s), testUniformity(simulateResiduals(m, simulateREs = s), plot = FALSE))
chk("glmer user-specified, re.form = NA", testUniformity(simulateResiduals(m, simulateREs = "user-specified", re.form = NA), plot = FALSE))
sor = chk("glmer refit = TRUE", simulateResiduals(m, refit = TRUE, n = 50))
chk("glmer refit = TRUE, grouped dispersion", testDispersion(recalculateResiduals(sor, group = d$group), plot = FALSE))

# createDHARMa() with own simulations
sims = replicate(250, rpois(200, exp(log(d$area) + 0.5 * d$Environment1)))
sob = createDHARMa(sims, d$y2, integerResponse = TRUE)
chk("createDHARMa, integer response", testUniformity(sob, plot = FALSE))
chk("createDHARMa, plotResiduals with vector predictor", plotResiduals(sob, form = d$Environment1))
chk("createDHARMa, grouped", testDispersion(recalculateResiduals(sob, group = d$group), plot = FALSE))
chk("createDHARMa, transposed simulations", createDHARMa(t(sims), d$y2, integerResponse = TRUE), expect = "error")
# a function that returns one value, as allowed by ?runBenchmarks (#628)
chk("runBenchmarks, one statistic", runBenchmarks(function() testDispersion(sob, plot = FALSE)$p.value, nRep = 3))

# model fitted inside a function with local data: refit and formula predictors should work
f = function(){
  dl = createData(sampleSize = 100, family = poisson(), randomEffectVariance = 0)
  ml = glm(observedResponse ~ Environment1, family = poisson, data = dl)
  sl = simulateResiduals(ml, refit = TRUE, n = 20)
  plotResiduals(sl, form = ~Environment1)
}
chk("model fitted inside a function", f())

# data changed after fitting (#611): refits stop if used rows or values changed, other changes are harmless
dr = d; mr = glm(y2 ~ Environment1 + offset(log(area)), family = poisson, data = dr)
dr = d[order(d$Environment1), ]; dr$newColumn = 1
chk("rows sorted and column added after fit, refit", simulateResiduals(mr, refit = TRUE, n = 10))
ml = lm(y2 ~ Environment1, data = dr)  # lm does not store the data, glm does (#625)
dr$Environment1[1] = 99
chk("value changed after fit, glm refit (uses data stored in the model)", simulateResiduals(mr, refit = TRUE, n = 10))
chk("value changed after fit, lm refit", simulateResiduals(ml, refit = TRUE, n = 10), expect = "error")
ms = glm(y2 ~ scale(Environment1), family = poisson, data = d, subset = Environment1 > 0)
chk("scale() with subset, refit (no false stop)", simulateResiduals(ms, refit = TRUE, n = 10))

# refit and prior weights fixes (#626)
if(requireNamespace("lmerTest", quietly = TRUE)) chk("lmerTest refit", testUniformity(simulateResiduals(lmerTest::lmer(Environment1 ~ area + (1|group), data = d), refit = TRUE, n = 20), plot = FALSE))
if(requireNamespace("gamm4", quietly = TRUE)) chk("gamm4 $mer without prior-weights warning", testUniformity(simulateResiduals(gamm4::gamm4(y2 ~ s(Environment1), random = ~(1|group), family = poisson, data = d)$mer), plot = FALSE))
if(requireNamespace("spaMM", quietly = TRUE)) chk("spaMM log(y + 1) response, refit", testUniformity(simulateResiduals(spaMM::fitme(log(y2 + 1) ~ Environment1, data = d), refit = TRUE, n = 20), plot = FALSE))

# further glmmTMB families for zero-inflated and overdispersed data: zero-inflated, hurdle and betabinomial models
# should pass, the Poisson and binomial models should be detected
dz = data.frame(x = runif(300, -1, 1), g = factor(sample(1:15, 300, TRUE)), size = sample(5:20, 300, TRUE))
mu = exp(0.5 + dz$x + rnorm(15, 0, 0.5)[dz$g])
dz$y = ifelse(runif(300) < 0.3, 0, rnbinom(300, mu = mu, size = 2))
dz$k = rbinom(300, dz$size, rbeta(300, 4 * plogis(dz$x), 4 * (1 - plogis(dz$x))))
chk("glmmTMB zero-inflated nbinom2", testZeroInflation(simulateResiduals(glmmTMB(y ~ x + (1|g), ziformula = ~1, family = nbinom2, data = dz)), plot = FALSE))
chk("glmmTMB hurdle (truncated_nbinom2)", testUniformity(simulateResiduals(glmmTMB(y ~ x + (1|g), ziformula = ~1, family = truncated_nbinom2, data = dz)), plot = FALSE))
chk("glmmTMB Poisson for zero-inflated data", testZeroInflation(simulateResiduals(glmmTMB(y ~ x + (1|g), family = poisson, data = dz)), plot = FALSE), expect = "detect")
chk("glmmTMB betabinomial", testDispersion(simulateResiduals(glmmTMB(cbind(k, size - k) ~ x, family = betabinomial, data = dz)), plot = FALSE))
chk("glmmTMB binomial for betabinomial data", testDispersion(simulateResiduals(glmmTMB(cbind(k, size - k) ~ x, family = binomial, data = dz)), plot = FALSE), expect = "detect")

# GLMMadaptive sorts the data by group: predictors must be in that order (see vignette)
if(requireNamespace("GLMMadaptive", quietly = TRUE)){
  g = factor(sample(letters[1:10], 300, TRUE)); x = runif(300)
  dga = data.frame(y = rpois(300, exp(0.5 + 2 * x^2 + rnorm(10)[g])), x, g)
  fitga = function(dat) GLMMadaptive::mixed_model(y ~ x, random = ~ 1 | g, data = dat, family = poisson())
  # pitfall: misaligned predictor, so the missing quadratic term is not detected
  chk("GLMMadaptive, data not sorted by group", testQuantiles(simulateResiduals(fitga(dga)), predictor = dga$x, plot = FALSE))
  dgs = dga[order(dga$g), ]
  chk("GLMMadaptive, data sorted by group", testQuantiles(simulateResiduals(fitga(dgs)), predictor = dgs$x, plot = FALSE), expect = "detect")
  chk("GLMMadaptive, formula predictor (in residual order, #609)", testQuantiles(simulateResiduals(fitga(dga)), predictor = ~x, plot = FALSE), expect = "detect")
} else cat("GLMMadaptive not installed, skipped\n")

# changes in 0.6.0: dispersion test for mixed models (#663), PIT residuals and outliers (#653), rotation (#664)
d = createData(sampleSize = 300, family = poisson(), numGroups = 30)
mg = glmer(observedResponse ~ Environment1 + (1|group), family = poisson, data = d); so = simulateResiduals(mg)
chk("glmer dispersion partialRefit", testDispersion(so, type = "partialRefit", plot = FALSE))
chk("glmmTMB dispersion partialRefit", testDispersion(simulateResiduals(glmmTMB(observedResponse ~ Environment1 + (1|group), family = poisson, data = d)), type = "partialRefit", plot = FALSE))
chk("glm dispersion partialRefit (not available)", testDispersion(simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = d)), type = "partialRefit", plot = FALSE), expect = "error")
dOD = createData(sampleSize = 300, family = poisson(), numGroups = 30, overdispersion = 1)
chk("glmer overdispersion, partialRefit", testDispersion(simulateResiduals(glmer(observedResponse ~ Environment1 + (1|group), family = poisson, data = dOD)), type = "partialRefit", plot = FALSE), expect = "detect")
chk("method = traditional without refit gives a message", simulateResiduals(mg, method = "traditional"))
dl = createData(sampleSize = 3000, family = poisson(), randomEffectVariance = 0)
chk("outliers of a correct count model with n = 3000 (not inflated)", testOutliers(simulateResiduals(glm(observedResponse ~ Environment1, family = poisson, data = dl)), plot = FALSE))
old = so; old$DHARMaVersion = package_version("0.5.1")
chk("object from DHARMa < 0.6.0 gives a warning (once per session)", testUniformity(old, plot = FALSE))
dt = data.frame(t = 1:100, x = rnorm(100)); dt$y = 1 + dt$x + as.numeric(arima.sim(list(ar = 0.7), 100))
dt$times = numFactor(dt$t); dt$grp = factor(1)
sar = chk("glmmTMB ar1, rotation = fitted", simulateResiduals(glmmTMB(y ~ x + ar1(times + 0 | grp), data = dt), simulateREs = "unconditional", rotation = "fitted"))
chk("glmmTMB ar1, rotated residuals without autocorrelation", testTemporalAutocorrelation(sar, time = dt$t, plot = FALSE))
chk("recalculateResiduals of rotated residuals without rotation gives a message", recalculateResiduals(sar, sel = 1:50))
chk("lm on AR data, temporal autocorrelation", testTemporalAutocorrelation(simulateResiduals(lm(y ~ x, data = dt)), time = dt$t, plot = FALSE), expect = "detect")
chk("rotation = fitted for glmer (not available)", simulateResiduals(mg, simulateREs = "unconditional", rotation = "fitted"), expect = "error")

# observations with 0 trials (#701): a clear error, no problem after removing them
d0 = data.frame(x = rnorm(200), g = factor(rep(1:20, 10)), size = rep(0:9, each = 20)); d0$k = rbinom(200, d0$size, plogis(d0$x + rnorm(20, sd = 0.5)[d0$g]))
fit0 = function(f, dat, ...) f(cbind(k, size - k) ~ x + (1|g), family = binomial, data = dat, ...)
chk("glmer with 0 trials", simulateResiduals(fit0(glmer, d0)), expect = "error")
chk("glmmTMB with 0 trials", simulateResiduals(fit0(glmmTMB, d0)), expect = "error")
chk("glm with 0 trials", simulateResiduals(glm(cbind(k, size - k) ~ x, family = binomial, data = d0)), expect = "error")
chk("glmer, rows with 0 trials removed", testUniformity(simulateResiduals(fit0(glmer, d0[d0$size > 0, ])), plot = FALSE))

# seeds (#619, #644, #699): same residuals for the same seed, independent of the session; a seed drawn in the call differs; tests do not change the random state
r1 = simulateResiduals(mg, seed = 5); invisible(runif(10)); r2 = simulateResiduals(mg, seed = 5)
chk("same seed, same residuals", stopifnot(identical(residuals(r1), residuals(r2))))
chk("seed drawn in the call differs between calls", stopifnot(!identical(residuals(simulateResiduals(mg, seed = sample.int(1e6, 1))), residuals(simulateResiduals(mg, seed = sample.int(1e6, 1))))))
state = .Random.seed; pdf(NULL); plot(r1); invisible(testOutliers(r1, type = "bootstrap")); invisible(testQuantiles(r1)); invisible(dev.off())
chk("plots and tests do not change the random state", stopifnot(identical(state, .Random.seed)))

# mixed models for repeated measures (#358)
if(requireNamespace("mmrm", quietly = TRUE)){
  dm = expand.grid(visit = factor(1:4), id = factor(1:60)); dm$x = rnorm(240); dm$arm = factor(as.integer(dm$id) %% 2)
  dm$y = 1 + dm$x + as.vector(t(chol(0.7^abs(outer(1:4, 1:4, "-")))) %*% matrix(rnorm(240), 4))
  dm$yCurved = dm$y + 1.5 * dm$x^2; dm$y[sample(240, 20)] = NA
  sm = chk("mmrm with missing responses, rotation = fitted", simulateResiduals(mmrm::mmrm(y ~ x + arm * visit + us(visit | id), data = dm), rotation = "fitted"))
  chk("mmrm uniformity", testUniformity(sm, plot = FALSE))
  chk("mmrm quantiles against x", testQuantiles(sm, predictor = ~x, plot = FALSE))
  chk("mmrm categorical, visit", testCategorical(sm, catPred = ~visit, plot = FALSE))
  chk("mmrm plot", plot(sm), png = "mmrm_plot")
  chk("mmrm, missing quadratic term", testQuantiles(simulateResiduals(mmrm::mmrm(yCurved ~ x + arm * visit + us(visit | id), data = dm), rotation = "fitted"), predictor = ~x, plot = FALSE), expect = "detect")
} else cat("mmrm not installed, skipped\n")

saveLog("04_advanced")
