# Issue #664: residual checks for models with correlation structures
#
# Rejection rates of correct glmmTMB AR1 models with rotated residuals
# (simulateREs = "unconditional", rotation = "fitted" or "estimated"), Gaussian
# and Poisson, and a Poisson check with known parameters that separates the
# effect of the PIT of rotated counts from the effect of parameter estimation.
# Builds on Code/DHARMaIssues/527.R.
#
# Run from the repository root with the package of the branch installed:
#   Rscript Code/DHARMaIssues/664.R
# R 4.6.2, glmmTMB 1.1.15.2, DHARMa 0.6.0; results at the end of this file. Run time
# about 20 minutes with 4 threads on a Mac M5 Pro, over 1 h on slower computers.

Sys.setenv(OMP_NUM_THREADS = "1")
suppressMessages({library(DHARMa); library(glmmTMB)})

G = 4; Tn = 50; N = G * Tn; phi = 0.7; s = 0.7   # 4 series x 50 time steps, AR1 correlation 0.7, SD 0.7 (Poisson)

simData = function(fam, b0 = 0.5){   # b0 = 0.5: mean count 2.5
  d = do.call(rbind, lapply(1:G, function(g){
    b = as.numeric(arima.sim(list(ar = phi), Tn, sd = sqrt(1 - phi^2)))
    data.frame(g = factor(g), times = factor(1:Tn, levels = 1:Tn), z = runif(Tn, -1, 1), b = b)
  }))
  if(fam == "gaussian") d$y = d$z + d$b + rnorm(N, sd = 0.5)
  else d$y = rpois(N, exp(b0 + d$z + s * d$b))
  d
}

# p-values of the temporal autocorrelation test (Durbin-Watson, series
# concatenated in data order) and of the uniformity test, DW statistic, sd
stats = function(r){
  tt = testTemporalAutocorrelation(r, time = 1:N, plot = FALSE)
  c(ac = tt$p.value, dw = unname(tt$statistic[1]),
    unif = testUniformity(r, plot = FALSE)$p.value, sd = sd(residuals(r)))
}

oneFit = function(fam, ...){
  d = simData(fam, ...)
  fit = glmmTMB(y ~ z + ar1(times + 0 | g), data = d,
                family = if(fam == "gaussian") gaussian else poisson)
  sim = function(n, rot) suppressMessages(stats(simulateResiduals(fit, n = n, seed = FALSE,
                         simulateREs = "unconditional", rotation = rot)))
  c(fitted = sim(250, "fitted"), est250 = sim(250, "estimated"), est1000 = sim(1000, "estimated"))
}

summ = function(res){
  p = grepl("\\.(ac|unif)$", colnames(res))
  print(round(colMeans(res[, p] < 0.05), 3))   # rejection rates at alpha = 0.05
  print(round(colMeans(res[, !p]), 4))        # mean DW statistic and residual sd
}

# 1. Fitted models, 200 data sets per family
for(fam in c("gaussian", "poisson")){
  set.seed(11)
  res = t(replicate(200, oneFit(fam)))
  cat("\n", fam, ", fitted model, 200 data sets\n", sep = "")
  summ(res)
}

# 2. Poisson with known parameters: rotation with the true response covariance
#    (log-normal moments), simulations from the true model
set.seed(5)
Sig = kronecker(diag(G), s^2 * phi^abs(outer(1:Tn, 1:Tn, "-")))
eta = 0.5 + runif(N, -1, 1)
m = exp(eta + diag(Sig) / 2)
V = outer(m, m) * (exp(Sig) - 1) + diag(m)
L = t(chol(Sig))
draw = function(k) matrix(rpois(N * k, exp(eta + L %*% matrix(rnorm(N * k), N))), N)
res = t(replicate(300, {
  r = suppressMessages(createDHARMa(draw(250), as.vector(draw(1)), integerResponse = TRUE, rotation = V, seed = FALSE))
  c(known = stats(r))
}))
cat("\npoisson, known parameters, 300 data sets\n")
summ(res)

# 3. Poisson, mean counts of 1 and 5, 4 x 50 and 1 x 100 observations, and
#    with SD 1, 1 x 150 (correlation 0.9) and 1 x 300 (0.7 and 0.9):
#    fitted model as in 1, and known parameters as in 2; seeds 1-500 for each setting
cl = parallel::makeCluster(4)
for(design in list(c(4, 50, 0.7, 0.7), c(1, 100, 0.7, 0.7), c(1, 150, 0.9, 1), c(1, 300, 0.7, 1), c(1, 300, 0.9, 1))) for(mu in c(1, 5)){
  G = design[1]; Tn = design[2]; N = G * Tn; phi = design[3]; s = design[4]
  b0 = log(mu) - log(sinh(1)) - s^2 / 2   # mean of exp(z) is sinh(1)
  Sig = kronecker(diag(G), s^2 * phi^abs(outer(1:Tn, 1:Tn, "-")))
  L = t(chol(Sig))
  parallel::clusterExport(cl, c("G", "Tn", "N", "phi", "s", "b0", "Sig", "L", "simData", "stats", "oneFit", "draw"))
  res = parallel::parLapplyLB(cl, 1:500, function(i){
    suppressMessages({library(DHARMa); library(glmmTMB)})
    set.seed(i)
    fit = tryCatch(suppressWarnings(oneFit("poisson", b0)), error = function(e) NULL)
    eta <<- b0 + runif(N, -1, 1)
    m = exp(eta + diag(Sig) / 2)
    V = outer(m, m) * (exp(Sig) - 1) + diag(m)
    r = suppressMessages(createDHARMa(draw(250), as.vector(draw(1)), integerResponse = TRUE, rotation = V, seed = FALSE))
    if(!is.null(fit)) c(fit, known = stats(r))
  })
  res = do.call(rbind, res)
  cat("\npoisson, mean count ", mu, ", ", G, " x ", Tn, ", correlation ", phi, ", ", nrow(res), " data sets\n", sep = "")
  summ(res)
}
parallel::stopCluster(cl)

# RESULTS AND CONCLUSIONS (run 2027-01-01, R 4.6.2 on macOS, glmmTMB 1.1.15.2,
# DHARMa 0.6.0 (e77954b) plus ties of counts broken at random before the
# rotation, see 664_rotationTies.R)
#
# Rejection rates at alpha = 0.05 (ac = testTemporalAutocorrelation, unif =
# testUniformity), mean Durbin-Watson statistic (dw) and residual sd:
#
# Gaussian, fitted model, 200 data sets
#   rotation           ac     unif   dw     sd
#   "fitted"           0.000  0.000  1.991  0.290
#   "estimated", 250   0.010  0.015  1.994  0.289
#   "estimated", 1000  0.000  0.000  1.991  0.290
#
# Poisson, mean count 2.5, fitted model, 200 data sets
#   "fitted"           0.075  0.000  2.079  0.290
#   "estimated", 250   0.045  0.010  2.029  0.289
#   "estimated", 1000  0.045  0.000  2.043  0.290
#
# Poisson, mean count 2.5, known parameters, rotation with the true response
# covariance, 300 data sets
#   true covariance    0.140  0.050  2.121  0.288
#
# Poisson, part 3, 500 data sets per setting, ac / unif:
#   mean count, data     "fitted"      "estimated", 250  "estimated", 1000  known parameters
#   1, 4 x 50            0.046/0.002   0.064/0.006       0.054/0.004        0.110/0.028
#   5, 4 x 50            0.060/0.002   0.042/0.014       0.038/0.004        0.140/0.044
#   1, 1 x 100           0.020/0.000   0.030/0.002       0.034/0.004        0.082/0.030
#   5, 1 x 100           0.026/0.000   0.036/0.002       0.034/0.000        0.114/0.038
#   SD 1, correlation 0.9:
#   1, 1 x 150           0.140/0.000   0.076/0.014       0.078/0.006        0.236/0.060
#   5, 1 x 150           0.166/0.000   0.050/0.016       0.092/0.000        0.362/0.138
#   1, 1 x 300           0.306/0.000   0.068/0.052       0.148/0.008        0.450/0.084
#   5, 1 x 300           0.392/0.000   0.062/0.082       0.166/0.012        0.526/0.118
#   SD 1, correlation 0.7:
#   1, 1 x 300           0.272/0.000   0.054/0.070       0.110/0.008        0.458/0.026
#   5, 1 x 300           0.200/0.000   0.044/0.084       0.094/0.034        0.300/0.060
#
# - Gaussian: tests on rotated residuals are strongly conservative (0-1.5 %),
#   as in 527.R; the residuals are uniform (sd 0.289 = sqrt(1/12)).
# - Poisson: the rotated responses are uncorrelated, but not independent, and
#   the quantile residuals calculated from them are negatively autocorrelated
#   (DW > 2): with known parameters, the temporal test rejects 8-14 % of the
#   correct models with SD 0.7 (24-53 % with SD 1). Estimating the parameters
#   makes the test more conservative and compensates this for SD 0.7 (2-8 %),
#   but not for SD 1 (14-39 % with "fitted"; with "estimated" 4-8 % for 250
#   and 8-17 % for 1000 simulations).
#   testUniformity() rejects less than 5 % in fitted models, except with
#   "estimated", 250 simulations and 300 observations (5-8 %).
# - Before ties were broken at random (runs of 2026-12-13 and 2026-12-26; SD 1:
#   2027-01-01, e77954b), the temporal test rejected with SD 0.7 13-26 %
#   ("fitted", mean count of 1) and 12-21 % (known parameters, mean counts of
#   1 to 5). With SD 1,
#   "fitted" rejected 9 / 17 % (mean count 1 / 5; correlation 0.9, 150
#   observations), 20 / 38 % (0.9, 300) and 25 / 19 % (0.7, 300): for a mean
#   count of 1, the two errors had opposite signs.
# - Documentation: "conservative" only for Gaussian models; for non-Gaussian
#   models, results are approximate.
