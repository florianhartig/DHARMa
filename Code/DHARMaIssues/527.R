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
