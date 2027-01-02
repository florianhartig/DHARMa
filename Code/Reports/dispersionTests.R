# Simulations for dispersionTests.qmd: false positives and power of all dispersion tests in DHARMa, on the same data sets
# Rscript dispersionTests.R <data sets per setting> <workers> <library with DHARMa>; seeds 1 to <data sets> in each setting
# R 4.6.2, glmmTMB 1.1.15.2
# Writes dispersionTests_results.csv (one line per setting and test; read by the report) and dispersionTests.rds (one line per data set)
# Tests, two-sided unless stated. Based on Pearson residuals: PearsonChisq, PearsonGreater (one-sided, for overdispersion), refitUncond (full refits of simulations with new REs,
# 0.1.0-0.4.7), refit (of simulations conditional on the REs, since 0.5.0), partialRefit (0.6.0)
# Based on the variance of the raw residuals: iqr (interquartile range of the scaled residuals, 0.1.4-0.1.6), v020 (variance around the fitted values without REs, new REs in the
# simulations, 0.2.0-0.4.7), v020tmb (the same around the fitted values with REs, glmmTMB models in 0.2.0-0.2.6), v050 (as v020, but simulations conditional on the REs, 0.5.0),
# v051 (0.5.1), v051uncond (0.5.1 with simulateREs = "unconditional"), midpoint (development version: variance around the average of fitted values and means), default (0.6.0)
# For binomial models with several trials, v020 and v050 subtract the fitted proportion instead of the expected number of successes, as the package did before 0.5.1
# dispersionTests_oldVersions.R checks these formulas against the old versions of the package
a = commandArgs(TRUE); nData = as.integer(a[1]); workers = as.integer(a[2]); lib = normalizePath(a[3]); Sys.setenv(OMP_NUM_THREADS = "1")
models = data.frame(model = c("linear", "Poisson", "Poisson, rare", "binomial, 10 trials", "binomial, 0/1", "negative binomial", "Gamma"),
                    fam = c("gaussian", "poisson", "poisson", "binomial", "binomial", "nbinom2", "Gamma"), b0 = c(1, 1, -2.5, 0, 0, 1, 1), K = c(1, 1, 1, 10, 1, 1, 1),
                    noise = c(NA, 0.4, 1.2, 0.6, NA, 0.8, 0.8)) # SD of the additional noise per observation (link scale) in overdispersed data
design = data.frame(design = c("no REs, 100 obs.", "20 groups x 5", "100 groups x 3", "100 groups x 10"), G = c(0, 20, 100, 100), m = c(100, 5, 3, 10))
set = merge(merge(models, design), data.frame(data = c("correct", "overdispersed", "underdispersed")))
set = set[!(set$data == "overdispersed" & is.na(set$noise)) & !(set$data == "underdispersed" & !set$model %in% c("Poisson", "binomial, 10 trials")), ]; rownames(set) = NULL

run = function(i, s, lib, nSim = 100) tryCatch({
  suppressMessages({library(DHARMa, lib.loc = lib); library(glmmTMB)}); quiet = function(e) suppressMessages(suppressWarnings(e)); start = proc.time()[[3]]
  set.seed(i); glmm = s$G > 0; n = max(s$G, 1) * s$m; K = s$K; g = rep(seq_len(max(s$G, 1)), s$m); x = runif(n, -1, 1)
  eta = s$b0 + x + (if(glmm) rnorm(s$G, sd = 0.7)[g] else 0) + (if(s$data == "overdispersed") rnorm(n, sd = s$noise) else 0); mu = exp(eta)
  y = if(s$data == "underdispersed") { u = runif(n, 0.1, 0.9); if(s$fam == "poisson") qpois(u, mu) else qbinom(u, K, plogis(eta)) } else
    switch(s$fam, gaussian = rnorm(n, eta), poisson = rpois(n, mu), binomial = rbinom(n, K, plogis(eta)), nbinom2 = rnbinom(n, mu = mu, size = 2), Gamma = rgamma(n, shape = 2, rate = 2 / mu))
  d = data.frame(x, g = factor(g), y, f = K - y); form = as.formula(paste(if(K > 1) "cbind(y, f)" else "y", "~ x", if(glmm) "+ (1 | g)"))
  M = quiet(glmmTMB(form, d, switch(s$fam, gaussian = gaussian(), poisson = poisson(), binomial = binomial(), nbinom2 = glmmTMB::nbinom2(), Gamma = Gamma("log"))))
  old = function(r, w, fitted = r$fittedPredictedResponse){ all = cbind(r$observedResponse, r$simulatedResponse); v = apply(all - (1 - w) * fitted - w * rowMeans(all), 2, var); c(v[1] / mean(v[-1]), min(1, 2 * (min(sum(v[-1] >= v[1]), sum(v[-1] <= v[1])) + 1) / length(v))) }
  test = function(r, ...) tryCatch({ t = quiet(testDispersion(r, plot = FALSE, ...)); unname(c(t$statistic, t$p.value)) }, error = function(e) c(NA, NA)); time = function(e){ t = proc.time()[[3]]; c(e, proc.time()[[3]] - t) }
  iqr = function(r){ v = c(IQR(r$scaledResiduals), apply(matrix(runif(n * 1000), nrow = n), 2, IQR)); c(v[1] / mean(v[-1]), min(1, 2 * (min(sum(v[-1] >= v[1]), sum(v[-1] <= v[1])) + 1) / length(v))) }
  refits = function(...) tryCatch(test(quiet(simulateResiduals(M, n = nSim, refit = TRUE, ...))), error = function(e) c(NA, NA))
  r = quiet(simulateResiduals(M, n = 250)); new = if(glmm) quiet(simulateResiduals(M, n = 250, simulateREs = "unconditional")) else r; proportion = r$fittedPredictedResponse / K
  refit = time(refits())
  c(PearsonChisq = time(test(r, type = "PearsonChisq")), PearsonGreater = time(test(r, type = "PearsonChisq", alternative = "greater")), refitUncond = if(glmm) time(refits(simulateREs = "unconditional")) else refit, refit = refit,
    partialRefit = if(glmm) time(test(quiet(simulateResiduals(M, n = nSim)), type = "partialRefit")) else rep(NA, 3), iqr = time(iqr(new)), v020 = time(old(new, 0, proportion)), v020tmb = time(old(new, 0, predict(M, type = "response"))),
    v050 = time(old(r, 0, proportion)), v051 = time(old(r, 0)), v051uncond = time(old(new, 0)), midpoint = time(old(r, 1/2)), default = time(test(r)))
}, error = function(e) conditionMessage(e))

cl = parallel::makePSOCKcluster(workers); jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(set))); set.seed(1); jobs = jobs[sample(nrow(jobs)), ]; start = Sys.time()
res = parallel::clusterApplyLB(cl, seq_len(nrow(jobs)), function(k, run, jobs, set, lib) run(jobs$i[k], set[jobs$j[k], ], lib), run = run, jobs = jobs, set = set, lib = lib); parallel::stopCluster(cl); print(Sys.time() - start)
ok = vapply(res, is.numeric, TRUE); if(any(!ok)) print(table(substr(unlist(res[!ok]), 1, 100)))
tests = c("PearsonChisq", "PearsonGreater", "refitUncond", "refit", "partialRefit", "iqr", "v020", "v020tmb", "v050", "v051", "v051uncond", "midpoint", "default"); z = array(t(do.call(rbind, res[ok])), c(3, length(tests), sum(ok))); jobs = jobs[ok, ]; saveRDS(list(set = set, jobs = jobs, tests = tests, z = z), "dispersionTests.rds")
out = do.call(rbind, lapply(seq_len(nrow(set)), function(k) do.call(rbind, lapply(seq_along(tests), function(v){ q = z[, v, jobs$j == k, drop = FALSE]; ratio = q[1, 1, ]; p = q[2, 1, ]
  data.frame(set[k, c("model", "design", "data")], test = tests[v], fits = sum(!is.na(p)), ratio = round(median(ratio, na.rm = TRUE), 3), over = round(100 * mean(p <= 0.05 & ratio > 1, na.rm = TRUE), 1), under = round(100 * mean(p <= 0.05 & ratio < 1, na.rm = TRUE), 1), seconds = round(mean(q[3, 1, ], na.rm = TRUE), 2)) }))))
write.csv(out, "dispersionTests_results.csv", row.names = FALSE); print(R.version.string); for(p in c("DHARMa", "glmmTMB")) cat(p, as.character(packageVersion(p, lib.loc = if(p == "DHARMa") lib)), "\n")
