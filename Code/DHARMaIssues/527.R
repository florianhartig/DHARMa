# ISSUE 527 (also #489, #533): residuals and autocorrelation tests for correctly specified
# models with temporal (AR1) or spatial (Matern / exponential) correlation structures
#
# Question: do conditional simulations (the default since DHARMa 0.5.0) bias the residual
# tests, in particular testTemporalAutocorrelation() / testSpatialAutocorrelation(), for
# correct models with an AR1 or spatial random field, and which residuals are valid instead?
#
# Residual variants, each for the correct model:
#   cond     simulateREs = "conditional" (default), no rotation
#   uncond   simulateREs = "unconditional", no rotation
#   rotFit   unconditional + rotation with the fitted covariance (field covariance + residual variance)
#   rotEst   unconditional + rotation = "estimated" (n = 1000 = 5 N, see #489)
# and for a misspecified model without the correlation structure (power reference):
#   noCor
#
# Usage (from the repository root): Rscript Code/DHARMaIssues/527.R <temporal|spatial> <nugget sd> <replicates> <output csv>
# temporal: glmmTMB y ~ z + ar1(times + 0 | g), 4 series x 50 time steps, phi = 0.7, AR variance 1
# spatial:  spaMM fitme(y ~ z + Matern(1 | cx + cy), fixed nu = 0.5), 200 locations on the unit
#           square, field variance 1, rho = 5 (correlation exp(-5 d))
# Both: N = 200, slope 1 on z ~ U(-1, 1), Gaussian residual sd = <nugget sd>, 250 simulations
# (1000 for rotEst), set.seed(1). Autocorrelation tests are two-sided; "stat" is the DW statistic
# (2 = no autocorrelation, > 2 negative) or Moran's I observed minus expected (< 0 negative).
# Run 2026-12-07: R 4.6.2, DHARMa master cde6790 (loaded from source), glmmTMB 1.1.15.2, spaMM 4.7.17.

Sys.setenv(OMP_NUM_THREADS = "1")
suppressMessages({pkgload::load_all("DHARMa", quiet = TRUE); library(glmmTMB); library(spaMM)})
spaMM.options(nb_cores = 1)
args = commandArgs(TRUE)
type = args[1]; nugget = as.numeric(args[2]); reps = as.integer(args[3]); outFile = args[4]
N = 200

if (type == "temporal") {
  G = 4; Tn = 50; phi = 0.7
  simData = function(){
    d = do.call(rbind, lapply(1:G, function(g){
      b = as.numeric(arima.sim(list(ar = phi), Tn, sd = sqrt(1 - phi^2)))
      data.frame(g = factor(g), times = factor(1:Tn, levels = 1:Tn), z = runif(Tn, -1, 1), b = b)
    }))
    d$y = d$z + d$b + rnorm(N, sd = nugget)
    d
  }
  fitModels = function(d){
    fit = glmmTMB(y ~ z + ar1(times + 0 | g), data = d)
    Sigma = kronecker(diag(G), VarCorr(fit)$cond$g[1:Tn, 1:Tn]) + sigma(fit)^2 * diag(N)
    list(fit = fit, Sigma = Sigma, fit0 = glmmTMB(y ~ z, data = d),
         par = c(corHat = attr(VarCorr(fit)$cond$g, "correlation")[1, 2], sigmaHat = sigma(fit)))
  }
  # data are ordered by series, then time; DW over the concatenated series (3 breaks, negligible)
  acTest = function(r, d){
    t = testTemporalAutocorrelation(r, time = 1:N, plot = FALSE)
    c(acP = t$p.value, acStat = unname(t$statistic))
  }
} else if (type == "spatial") {
  rho = 5
  simData = function(){
    d = data.frame(cx = runif(N), cy = runif(N), z = runif(N, -1, 1))
    C = exp(-rho * as.matrix(dist(d[, c("cx", "cy")])))
    d$y = d$z + as.numeric(t(chol(C)) %*% rnorm(N)) + rnorm(N, sd = nugget)
    d
  }
  fitModels = function(d){
    fit = fitme(y ~ z + Matern(1 | cx + cy), data = d, fixed = list(nu = 0.5))
    rp = get_ranPars(fit)
    Sigma = rp$lambda[[1]] * MaternCorr(as.matrix(dist(d[, c("cx", "cy")])), rho = rp$corrPars[[1]]$rho, nu = 0.5) +
      residVar(fit, which = "phi")[1] * diag(N)
    list(fit = fit, Sigma = as.matrix(Sigma), fit0 = fitme(y ~ z, data = d),
         par = c(corHat = rp$corrPars[[1]]$rho, sigmaHat = sqrt(residVar(fit, which = "phi")[1])))
  }
  acTest = function(r, d){
    t = testSpatialAutocorrelation(r, x = d$cx, y = d$cy, plot = FALSE)
    c(acP = t$p.value, acStat = unname(t$statistic["observed"] - t$statistic["expected"]))
  }
} else stop("type must be temporal or spatial")

stats = function(r, d, label){
  td = testDispersion(r, plot = FALSE)  # uses the simulations only, so not affected by rotation
  out = c(acTest(r, d),
          unif = testUniformity(r, plot = FALSE)$p.value,
          disp = unname(td$statistic), dispP = td$p.value,
          sdRes = sd(residuals(r)))
  setNames(out, paste0(label, "_", names(out)))
}

one = function(){
  d = simData()
  m = fitModels(d)
  c(stats(simulateResiduals(m$fit, n = 250, seed = FALSE), d, "cond"),
    stats(simulateResiduals(m$fit, n = 250, seed = FALSE, simulateREs = "unconditional"), d, "uncond"),
    stats(simulateResiduals(m$fit, n = 250, seed = FALSE, simulateREs = "unconditional", rotation = m$Sigma), d, "rotFit"),
    stats(simulateResiduals(m$fit, n = 1000, seed = FALSE, simulateREs = "unconditional", rotation = "estimated"), d, "rotEst"),
    stats(simulateResiduals(m$fit0, n = 250, seed = FALSE), d, "noCor"),
    m$par)
}

set.seed(1)
# record messages (e.g. a fallback to unconditional simulations) and errors instead of hiding them
msgs = c(); errs = c()
res = do.call(rbind, lapply(1:reps, function(i) tryCatch(
  withCallingHandlers(one(), message = function(m) {msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage")}),
  error = function(e) {errs <<- c(errs, conditionMessage(e)); NULL})))
write.csv(res, outFile, row.names = FALSE)
if (length(msgs)) {cat("Messages:\n"); print(table(msgs))}
if (length(errs)) {cat("Errors:\n"); print(table(errs))}

cat(type, "| nugget", nugget, "| data sets", nrow(res), "of", reps, "| DHARMa", as.character(packageVersion("DHARMa")),
    "| glmmTMB", as.character(packageVersion("glmmTMB")), "| spaMM", as.character(packageVersion("spaMM")), "\n")
cat("mean corHat", round(mean(res[, "corHat"]), 3), " mean sigmaHat", round(mean(res[, "sigmaHat"]), 3), "\n")
rate = function(p){
  ci = binom.test(sum(p < 0.05), length(p))$conf.int
  sprintf("%.2f [%.2f, %.2f]", mean(p < 0.05), ci[1], ci[2])
}
for (m in c("cond", "uncond", "rotFit", "rotEst", "noCor"))
  cat(sprintf("%-7s autocor rej %s, stat %.3f | KS rej %s | disp %.3f rej %s | sd(res) %.3f (uniform 0.289)\n", m,
              rate(res[, paste0(m, "_acP")]), mean(res[, paste0(m, "_acStat")]), rate(res[, paste0(m, "_unif")]),
              mean(res[, paste0(m, "_disp")]), rate(res[, paste0(m, "_dispP")]), mean(res[, paste0(m, "_sdRes")])))

# ---------------------------------------------------------------------------------------------
# RESULTS AND CONCLUSIONS
#
# Run 2026-12-07 with R 4.6.2, DHARMa master cde6790, glmmTMB 1.1.15.2, spaMM 4.7.17, `set.seed(1)`, 200 data sets per row; rerunning the script reproduces the numbers and their 95% CIs.
#
# ## Results
#
# Rejection rates at alpha = 0.05 of the autocorrelation test (two-sided), `testUniformity()` (KS) and `testDispersion()`, for the correct model. "stat": Durbin-Watson statistic (2 = no autocorrelation, > 2 negative) or Moran's I minus its expectation (< 0 negative). sd(res): sd of the residuals (uniform: 0.289). `testDispersion()` uses only the simulations, not the rotated residuals, so its values for rotFit and rotEst equal those of uncond.
#
# Temporal (glmmTMB `ar1()`, 4 series x 50 time steps, phi = 0.7):
#
# | nugget sd | residuals | autocorrelation test | DW stat | KS | dispersion stat | dispersion | sd(res) |
# |---|---|---|---|---|---|---|---|
# | 0.2 | cond | 0.62 | 2.47 | 1.00 | 1.03 | 0.11 | 0.097 |
# | 0.2 | uncond | 1.00 | 0.73 | 0.00 | 1.03 | 0.00 | 0.291 |
# | 0.2 | rotFit | 0.00 | 1.97 | 0.00 | 1.03 | 0.00 | 0.291 |
# | 0.2 | rotEst | 0.02 | 1.97 | 0.00 | 1.03 | 0.00 | 0.306 |
# | 0.5 | cond | 0.93 | 2.63 | 0.88 | 1.12 | 0.64 | 0.183 |
# | 0.5 | uncond | 1.00 | 0.95 | 0.00 | 1.02 | 0.00 | 0.291 |
# | 0.5 | rotFit | 0.00 | 1.99 | 0.00 | 1.02 | 0.00 | 0.291 |
# | 0.5 | rotEst | 0.00 | 1.99 | 0.01 | 1.02 | 0.00 | 0.307 |
# | 1 | cond | 0.87 | 2.42 | 0.40 | 1.19 | 0.71 | 0.236 |
# | 1 | uncond | 0.99 | 1.34 | 0.00 | 1.02 | 0.00 | 0.291 |
# | 1 | rotFit | 0.00 | 1.99 | 0.00 | 1.02 | 0.00 | 0.290 |
# | 1 | rotEst | 0.00 | 2.00 | 0.01 | 1.02 | 0.00 | 0.307 |
#
# Spatial (spaMM `Matern(1 | cx + cy)`, nu = 0.5, 200 locations, correlation exp(-5 d)):
#
# | nugget sd | residuals | autocorrelation test | Moran I - E(I) | KS | dispersion stat | dispersion | sd(res) |
# |---|---|---|---|---|---|---|---|
# | 0.2 | cond | 0.90 | -0.053 | 1.00 | 1.03 | 0.03 | 0.133 |
# | 0.2 | uncond | 1.00 | 0.175 | 0.41 | 1.08 | 0.00 | 0.284 |
# | 0.2 | rotFit | 0.03 | 0.001 | 0.02 | 1.08 | 0.00 | 0.291 |
# | 0.2 | rotEst | 0.03 | 0.001 | 0.06 | 1.08 | 0.00 | 0.306 |
# | 0.5 | cond | 1.00 | -0.041 | 0.80 | 1.13 | 0.50 | 0.221 |
# | 0.5 | uncond | 1.00 | 0.141 | 0.30 | 1.07 | 0.00 | 0.286 |
# | 0.5 | rotFit | 0.02 | 0.001 | 0.04 | 1.07 | 0.00 | 0.291 |
# | 0.5 | rotEst | 0.02 | 0.001 | 0.05 | 1.07 | 0.00 | 0.306 |
# | 1 | cond | 0.83 | -0.027 | 0.12 | 1.18 | 0.48 | 0.257 |
# | 1 | uncond | 0.99 | 0.085 | 0.17 | 1.04 | 0.00 | 0.288 |
# | 1 | rotFit | 0.01 | 0.000 | 0.01 | 1.04 | 0.00 | 0.291 |
# | 1 | rotEst | 0.01 | 0.000 | 0.04 | 1.04 | 0.00 | 0.306 |
#
# Model without correlation structure (noCor), all settings: autocorrelation test 0.99-1.00, KS 0.00, dispersion 0.00.
# Mean estimates: temporal phi 0.66-0.70 (true 0.7), residual sd 0.14 / 0.43 / 0.91 (true 0.2 / 0.5 / 1); spatial rho 6.2 / 6.8 / 8.1 (true 5), residual sd 0.17 / 0.47 / 0.95. One glmmTMB fit (temporal, nugget 1) gave a convergence warning; no fallback messages, no failed data sets.
#
# ## Conclusions
#
# 1. With the default conditional simulations, correct AR1 and spatial models are flagged as autocorrelated in 62-100% of data sets, also with a large residual variance (nugget sd 1). The residuals are **negatively** autocorrelated (DW > 2, Moran's I below its expectation). Mechanism: with known parameters, y minus the conditional fit has covariance σ⁴V⁻¹ (V = field covariance + σ²I) instead of σ²I, i.e. a smaller variance and negative correlation between neighbours (the fitted field absorbs the smooth part of the residual noise). In a check with 20 data sets (nugget 0.5), the theoretical lag-1 correlation of -0.36 matched the empirical one of y minus fitted (-0.36) and of the probit-transformed DHARMa residuals (-0.32). The smaller variance gives the KS rejections (12-100%, sd 0.10-0.26), as in the 2026-11-11 comment in #527 (10 series x 20 time steps there). The dispersion test additionally reports overdispersion (up to 71%) through a second mechanism, the comparison with population-level fitted values (testDispersion issue, being drafted). This contradicts the statement in #489 (comment of 2026-11-15) that conditional residuals do not contain the fitted autocorrelation and need no rotation; it also explains why the user in #527 (2026-06-13) found the DW statistic "further from significance" after conditioning (DW moves above 2).
# 2. Unconditional residuals without rotation keep the modelled autocorrelation: the autocorrelation tests reject (99-100%) as often as for the model without correlation structure, so they cannot distinguish a correct from a misspecified model; in the spatial case the KS test also rejects (17-41%).
# 3. Unconditional simulations with rotation by the fitted covariance give autocorrelation and KS rejection rates of 0-4%, despite biased parameter estimates (spatial rho). `rotation = "estimated"` with n = 5 N gives 0-6%, but the residuals are slightly too wide (sd 0.306, the same value as in the #489 study), consistent with the bias of the estimated rotation described there. The dispersion test never rejected (conservative; it is not affected by the rotation).
# 4. Not checked: non-Gaussian models (rotation is only approximate there), glmmTMB `ou()` / spatial structures, phylogenetic models, smaller n for rotEst.
