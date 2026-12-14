# Issue #670: prior weights in simulateResiduals()
# Numbers reported in https://github.com/florianhartig/DHARMa/issues/670
# R 4.6.2, lme4 2.1-0, glmmTMB 1.1.15.2, mgcv 1.9-4; DHARMa master 398f420 (only read, not used here)
# Runtime: part 1 about 15 s, part 2 a few seconds

########## Part 1: likelihood weights as a "tempered" generative model (Poisson) ##########
set.seed(1)
nRep = 100; n = 200; nSim = 1000

# CMP pmf for observation-specific tempered Poisson: g(y) ∝ dpois(y, mu)^w
gpmf = function(mu, w, ymax = 200){ l = w * dpois(0:ymax, mu, log = TRUE); p = exp(l - max(l)); p / sum(p) }
rtemp = function(mu, w) sample(0:200, 1, prob = gpmf(mu, w))

pitTempered = function(y, sims, w){  # importance-resampling PIT from simulations only
  r = numeric(length(y))
  for(i in seq_along(y)){
    s = sims[i, ]
    ph = table(s) / length(s); pf = as.numeric(ph[as.character(s)])
    iw = pf^(w[i] - 1); iw = iw / sum(iw)
    lo = sum(iw[s < y[i]]); hi = sum(iw[s <= y[i]])
    r[i] = runif(1, lo, hi)
  }
  r
}
pitPlain = function(y, sims){ sapply(seq_along(y), function(i) runif(1, mean(sims[i,] < y[i]), mean(sims[i,] <= y[i]))) }
pitExact = function(y, mu, w){ sapply(seq_along(y), function(i){ p = gpmf(mu[i], w[i]); c = cumsum(p); runif(1, if(y[i] == 0) 0 else c[y[i]], c[y[i] + 1]) }) }

out = t(replicate(nRep, {
  x = runif(n, -1, 1); w = runif(n, 0.3, 3); mu = exp(1 + x)
  y = mapply(rtemp, mu, w)
  m = suppressWarnings(glm(y ~ x, family = poisson, weights = w))
  muh = fitted(m)
  sims = matrix(rpois(n * nSim, muh), n)
  c(plain = ks.test(pitPlain(y, sims), "punif")$p.value,
    tempered = ks.test(pitTempered(y, sims, w), "punif")$p.value,
    exactFitted = ks.test(pitExact(y, muh, w), "punif")$p.value, exactTrue = ks.test(pitExact(y, mu, w), "punif")$p.value, meanRatio = mean(muh/mu))
}))
cat("Share of KS p < 0.05 (nominal 0.05), n =", n, ", reps =", nRep, "\n")
print(colMeans(out[,1:4] < 0.05)); print(summary(out[,5]))

########## Part 2: precision weights in Gaussian mixed models ##########
suppressMessages({library(lme4); library(glmmTMB); library(mgcv)})
set.seed(1); n = 1000; g = factor(sample(1:20, n, TRUE)); w = runif(n, 1, 9); x = runif(n)
y = 1 + x + rnorm(20)[g] + rnorm(n, 0, 1/sqrt(w)); d = data.frame(y, x, g, w)
sdw = function(s) round(c(lowW = mean(apply(s[w < 2, ], 1, sd)), highW = mean(apply(s[w > 8, ], 1, sd))), 3)
m1 = lmer(y ~ x + (1|g), weights = w, data = d); cat("lmer sigma", sigma(m1), "\n"); print(sdw(as.matrix(simulate(m1, 200, use.u = TRUE))))
m2 = glmmTMB(y ~ x + (1|g), weights = w, data = d); cat("glmmTMB sigma", sigma(m2), "\n"); print(sdw(as.matrix(simulate(m2, 200))))
m3 = gam(y ~ x + s(g, bs = "re"), weights = w, data = d); cat("gam scale", m3$sig2, "\n"); print(sdw(as.matrix(simulate(m3, 200))))
# loglik: weighted (multiplied) vs precision model N(mu, sigma^2/w)
cat("glmmTMB logLik", logLik(m2), " lmer ML logLik", logLik(update(m1, REML = FALSE)), "\n")
mu = predict(m2); s = sigma(m2)
cat("precision-model ll at glmmTMB fit (marginal ignored, conditional):", sum(dnorm(y, mu, s/sqrt(w), log = TRUE)), " multiplied:", sum(w * dnorm(y, mu, s, log = TRUE)), "\n")
cat(packageDescription("lme4")$Version, packageDescription("glmmTMB")$Version, packageDescription("mgcv")$Version, "\n")
