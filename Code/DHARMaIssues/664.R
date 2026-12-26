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
# R 4.6.2, glmmTMB 1.1.15.2, DHARMa 0.5.2 (development version of 0.6.0, branch
# i664-autocorrelation; part 3: 0.6.0); results at the end of this file. Parts 1
# and 2 run about 1 h on one thread, part 3 about 10 minutes on 4 threads.

Sys.setenv(OMP_NUM_THREADS = "1")
suppressMessages({library(DHARMa); library(glmmTMB)})

G = 4; Tn = 50; N = G * Tn; phi = 0.7   # 4 series x 50 time steps, AR1 correlation 0.7

simData = function(fam, b0 = 0.5){   # b0 = 0.5: mean count 2.5
  d = do.call(rbind, lapply(1:G, function(g){
    b = as.numeric(arima.sim(list(ar = phi), Tn, sd = sqrt(1 - phi^2)))
    data.frame(g = factor(g), times = factor(1:Tn, levels = 1:Tn), z = runif(Tn, -1, 1), b = b)
  }))
  if(fam == "gaussian") d$y = d$z + d$b + rnorm(N, sd = 0.5)
  else d$y = rpois(N, exp(b0 + d$z + 0.7 * d$b))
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
s = 0.7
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

# 3. Poisson, mean counts of 1 and 5, 4 x 50 and 1 x 100 observations: fitted
#    model as in 1, and known parameters as in 2; seeds 1-500 for each setting
cl = parallel::makeCluster(4)
for(design in list(c(4, 50), c(1, 100))) for(mu in c(1, 5)){
  G = design[1]; Tn = design[2]; N = G * Tn
  b0 = log(mu) - log(sinh(1)) - s^2 / 2   # mean of exp(z) is sinh(1)
  Sig = kronecker(diag(G), s^2 * phi^abs(outer(1:Tn, 1:Tn, "-")))
  L = t(chol(Sig))
  parallel::clusterExport(cl, c("G", "Tn", "N", "phi", "b0", "Sig", "L", "simData", "stats", "oneFit", "draw"))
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
  cat("\npoisson, mean count ", mu, ", ", G, " x ", Tn, ", ", nrow(res), " data sets\n", sep = "")
  summ(res)
}
parallel::stopCluster(cl)

# RESULTS AND CONCLUSIONS (run 2026-12-13, R 4.6.2, glmmTMB 1.1.15.2)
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
# Poisson, fitted model, 200 data sets
#   "fitted"           0.090  0.000  2.105  0.289
#   "estimated", 250   0.085  0.015  2.038  0.289
#   "estimated", 1000  0.050  0.000  2.051  0.290
#
# Poisson, known parameters, rotation with the true response covariance,
# 300 data sets
#   true covariance    0.160  0.053  2.119  0.289
#
# Poisson, part 3 (run 2026-12-26), 500 data sets per setting, ac / unif:
#   mean count, data     "fitted"      "estimated", 250  "estimated", 1000  known parameters
#   1, 4 x 50            0.264/0.004   0.054/0.012       0.064/0.002        0.214/0.018
#   5, 4 x 50            0.056/0.000   0.042/0.014       0.048/0.000        0.130/0.044
#   1, 1 x 100           0.126/0.000   0.034/0.008       0.034/0.002        0.160/0.024
#   5, 1 x 100           0.022/0.000   0.042/0.004       0.032/0.000        0.116/0.038
#
# - Gaussian: tests on rotated residuals are strongly conservative (0-1.5 %),
#   as in 527.R; the residuals are uniform (sd 0.289 = sqrt(1/12)).
# - Poisson: the rotated responses are uncorrelated, but the quantile
#   residuals calculated from the rotated counts are weakly negatively
#   autocorrelated (DW > 2), so the temporal test rejects correct models more
#   often than nominal: about 9 % with fitted parameters and 16 % with known
#   parameters at a mean count of 2.5 (estimating them makes the test more conservative and
#   partly compensates). The cause is the PIT of rotated non-Gaussian data, not
#   parameter estimation. Uniformity is not affected. With rotation =
#   "estimated" and n = 1000, the rate was 5 % (10/200 vs 18/200 for "fitted";
#   the difference is within Monte Carlo error, 95 % CI of 9 % about 5-13 %).
# - Small counts (part 3): with a mean count of 1, the temporal test rejects
#   13-26 % of the correct models with rotation = "fitted", but 3-6 % with
#   "estimated". Parameter estimation does not compensate here (4 x 50).
# - Documentation of PR #665: "conservative" only for Gaussian models; for
#   non-Gaussian models, results are approximate and the temporal test can
#   reject correct models more often than nominal, in particular for small counts.
