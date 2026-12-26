# ISSUE 671: simulations of mgcv bam(rho = ) models with AR1 errors, and rotation = "fitted" for them
# Results and decisions: 671.md
# R 4.6.2, mgcv 1.9.4, mgcViz (for the simulations before the change); DHARMa 0.6.0 (master 8be81c0) with the changes for #671
# Run from the repository root; single thread; a few minutes

devtools::load_all("DHARMa", quiet = TRUE)
library(mgcv)

R = 200    # data sets per scenario
rho = 0.7
n = 200

# AR1 errors with marginal sd 1 in nSeries series
sim = function(nSeries){
  len = n / nSeries
  d = data.frame(x = runif(n), start = rep(1:len, nSeries) == 1)
  d$y = sin(3 * d$x) + as.vector(replicate(nSeries, arima.sim(list(ar = rho), len, sd = sqrt(1 - rho^2))))
  d
}


# 1. variance and covariance of the simulations ----

set.seed(671)
d = sim(4)
d$w = runif(n, 0.5, 3)
d$y = sin(3 * d$x) + (d$y - sin(3 * d$x)) / sqrt(d$w)
for(discrete in c(FALSE, TRUE)){
  fit = bam(y ~ s(x), rho = rho, AR.start = start, weights = w, data = d, discrete = discrete)
  V = getResponseCovariance(fit)
  s = getSimulations(fit, nsim = 20000)
  C = cov(t(s))
  z = (s - fitted(fit)) * sqrt(d$w)          # errors without weights
  lag1 = sapply(2:n, function(i) cor(z[i, ], z[i - 1, ]))
  cat("discrete =", discrete, "\n variance / sig2: mean", round(mean(apply(z, 1, var)) / fit$sig2, 3),
      "\n lag-1 correlation within series: mean", round(mean(lag1[!d$start[-1]]), 3),
      "\n lag-1 correlation across a restart (3 values):", round(lag1[d$start[-1]], 3),
      "\n largest |cov(simulations) - getResponseCovariance()| / largest variance:", round(max(abs(C - V)) / max(V), 3), "\n")
  # whitening with getResponseCovariance() gives mgcv's own standardized AR1 residuals
  white = forwardsolve(t(chol(V)), d$y - fitted(fit)) * sqrt(fit$sig2)
  stopifnot(isTRUE(all.equal(white, as.vector(fit$std.rsd))))
}
# the marginal error variance is sig2 (true value 1)
cat("sig2, 200 data sets: mean", round(mean(replicate(R, bam(y ~ s(x), rho = rho, AR.start = start, data = sim(4))$sig2)), 2), "\n")


# 2. type I error and power ----

tests = function(res) c(
  autocorrelation = testTemporalAutocorrelation(res, time = 1:n, plot = FALSE)$p.value,
  uniformity = testUniformity(res, plot = FALSE)$p.value,
  dispersion = testDispersion(res, plot = FALSE)$p.value)

one = function(nSeries){
  d = sim(nSeries)
  fit0 = bam(y ~ s(x), data = d)                                      # rho left out
  fit = bam(y ~ s(x), rho = rho, AR.start = start, data = d)          # correct model
  r = resid(fit0)
  rhoHat = cor(r[!d$start], r[which(!d$start) - 1])                   # rho estimated from the residuals of fit0
  fitHat = bam(y ~ s(x), rho = rhoHat, AR.start = start, data = d)
  fitLow = bam(y ~ s(x), rho = 0.3, AR.start = start, data = d)       # rho too small
  simRes = function(fit, ...) suppressMessages(simulateResiduals(fit, seed = FALSE, ...))
  # simulations before the change: fitted values and independent errors
  old = createDHARMa(as.matrix(mgcViz::simulate.gam(fit, nsim = 250)), d$y, fitted(fit), integerResponse = FALSE)
  rbind(
    "correct, before (independent errors)" = tests(old),
    "correct, AR1 errors" = tests(simRes(fit)),
    "correct, AR1 errors, rotated" = tests(simRes(fit, rotation = "fitted")),
    "estimated rho, AR1 errors, rotated" = tests(simRes(fitHat, rotation = "fitted")),
    "rho = 0.3, AR1 errors, rotated" = tests(simRes(fitLow, rotation = "fitted")),
    "rho left out" = tests(simRes(fit0)))
}

for(nSeries in c(1, 4)){
  set.seed(671)
  p = replicate(R, one(nSeries))
  cat("\nshare p < 0.05,", nSeries, "series of", n / nSeries, "observations\n")
  print(round(apply(p < 0.05, 1:2, mean), 3))
}


# 3. type I error of the autocorrelation test for given and estimated rho ----

# mgcv's std.rsd are the rotated residuals without simulation noise (see 1.), so no simulations are needed
set.seed(671)
p = replicate(1500, {
  d = sim(1)
  r = resid(bam(y ~ s(x), data = d))
  sapply(c(given = rho, estimated = cor(r[-1], r[-n])), function(rho){
    fit = bam(y ~ s(x), rho = rho, data = d)
    u = pnorm(fit$std.rsd / sqrt(fit$sig2))
    lmtest::dwtest(u ~ 1, alternative = "two.sided")$p.value
  })
})
cat("\nshare p < 0.05, Durbin-Watson test on std.rsd, 1500 data sets\n")
print(round(rowMeans(p < 0.05), 3))
