# ISSUE 663: prototype of correction A for the dispersion test, across model classes
#
# A: simulate data sets unconditionally from the fitted model (new random effects); refit the
# observed and every simulated data set with fixed effects and variance parameters held at the
# fitted values, so that only the random effects are re-estimated; statistic = sum of squared
# Pearson residuals around the conditional means of these refits (variance function with the
# dispersion parameter of the original fit); two-sided p-value from the simulated statistics.
# Compared with the current default test (conditional simulations, population-level fitted values).
#
# Fixed-parameter refits: lme4 (start + optimizer that does not move, lmer profiles beta and
# sigma), glmmTMB (start + map of all non-RE parameters), spaMM (fixed lambda, etaFix beta),
# mgcv (smoothing parameters fixed; coefficients of fixed effects re-estimated, unconditional
# simulations written here because DHARMa has none for gam).
#
# Mode B (4th argument "B"): only the current test and candidate B (conditional simulations,
# spread around (f0 + mean of the conditional simulations) / 2), no refits.
#
# Usage: Rscript 663_A.R <reps> <workers> <nSim> [smoke | B]  (working directory: Code/DHARMaIssues)
# Output: 663_A.rds or 663_B.rds (ignored by git). Seed 663 (parallel L'Ecuyer streams).
# Versions: R 4.6.2, DHARMa master (cde6790), lme4 2.1.0, glmmTMB 1.1.15.2, spaMM 4.7.17, mgcv 1.9.4.

args = commandArgs(TRUE)
reps = as.integer(args[1]); workers = as.integer(args[2]); nSim = as.integer(args[3])
smoke = isTRUE(args[4] == "smoke"); modeB = isTRUE(args[4] == "B")
Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)

noOpt = function(par, fn, lower, upper, control = list(), ...)
  list(par = par, fval = fn(par), conv = 0, message = "no optimization")

# --- data generators: y ~ x + REs, x ~ U(-1, 1), slope 1 -------------------------------------
mkBase = function(G, m){
  n = G * m; data.frame(x = runif(n, -1, 1), g = factor(rep(seq_len(G), each = m)),
                        h = factor(sample(rep_len(seq_len(20), n))), obs = factor(seq_len(n)),
                        times = factor(rep(seq_len(m), G)))
}
ar1RE = function(G, m, phi, sd){ # stationary AR(1) per group, marginal SD sd
  as.vector(replicate(G, { e = numeric(m); e[1] = rnorm(1, 0, sd)
    for(t in 2:m) e[t] = phi * e[t-1] + rnorm(1, 0, sd * sqrt(1 - phi^2)); e }))
}

# each scenario: gen() -> data; fit(d, fix = NULL) -> model (fix = original fit -> fixed-parameter
# refit); mu(fit) conditional mean on the response scale; V(mu, fit0) variance function;
# usim(fit0, d, nSim) -> matrix of unconditional simulations (default via DHARMa)
glmerFix = function(form, fam) function(d, fix = NULL){
  if(is.null(fix)) glmer(form, data = d, family = fam)
  else glmer(form, data = d, family = fam, control = glmerControl(optimizer = noOpt, calc.derivs = FALSE),
             start = list(theta = getME(fix, "theta"), fixef = fixef(fix)))
}
lmerFix = function(form) function(d, fix = NULL){
  if(is.null(fix)) lmer(form, data = d)
  else lmer(form, data = d, control = lmerControl(optimizer = noOpt, calc.derivs = FALSE),
            start = list(theta = getME(fix, "theta")))
}
tmbFix = function(form, fam) function(d, fix = NULL){
  if(is.null(fix)) return(glmmTMB(form, data = d, family = fam))
  pl = fix$obj$env$parList(fix$fit$par, fix$obj$env$last.par.best)
  pl = pl[setdiff(names(pl), "b")]; pl = pl[lengths(pl) > 0]
  glmmTMB(form, data = d, family = fam, start = pl,
          map = lapply(pl, function(p) factor(rep(NA, length(p)))))
}
spammFix = function(form, fam) function(d, fix = NULL){
  if(is.null(fix)) fitme(form, data = d, family = fam)
  else fitme(form, data = d, family = fam, fixed = list(lambda = fix$lambda), etaFix = list(beta = fixef(fix)))
}
gamFix = function(form, fam) function(d, fix = NULL){
  if(is.null(fix)) gam(form, data = d, family = fam, method = "REML") else gam(form, data = d, family = fam, sp = fix$sp)
}
gamUsim = function(fit0, d, nSim){ # Poisson, one random intercept s(g, bs = "re")
  sdb = sqrt(fit0$sig2 / fit0$sp[1]); eta0 = predict(fit0, exclude = "s(g)")
  G = nlevels(d$g); sapply(seq_len(nSim), function(i) rpois(nrow(d), exp(eta0 + rnorm(G, 0, sdb)[d$g])))
}
Vpois = function(mu, fit0) mu
Vgauss = function(mu, fit0) rep(1, length(mu))
Vbin = function(k) function(mu, fit0) mu * (1 - mu / k)
Vnb2 = function(mu, fit0) mu + mu^2 / sigma(fit0)

S = list(
  lmm_lmer = list(cls = "lme4", gen = function(G = 100, m = 2){ d = mkBase(G, m); d$y = d$x + rnorm(G)[d$g] + rnorm(nrow(d)); d },
    fit = lmerFix(y ~ x + (1|g)), V = Vgauss),
  pois_slope = list(cls = "lme4", gen = function(G = 100, m = 5, olre = 0){ d = mkBase(G, m)
      d$y = rpois(nrow(d), exp(d$x + rnorm(G, 0, 0.5)[d$g] + rnorm(G, 0, 0.5)[d$g] * d$x + rnorm(nrow(d), 0, olre))); d },
    fit = glmerFix(y ~ x + (x|g), poisson), V = Vpois),
  pois_crossed = list(cls = "lme4", gen = function(G = 100, m = 5, olre = 0){ d = mkBase(G, m)
      d$y = rpois(nrow(d), exp(d$x + rnorm(G, 0, 0.5)[d$g] + rnorm(20, 0, 0.5)[d$h] + rnorm(nrow(d), 0, olre))); d },
    fit = glmerFix(y ~ x + (1|g) + (1|h), poisson), V = Vpois),
  pois_olre = list(cls = "lme4", gen = function(G = 400, m = 1, olre = 0){ d = mkBase(G, m)
      d$y = rpois(nrow(d), exp(0.5 + d$x + rnorm(G, 0, 0.5)[d$g])); d },
    fit = glmerFix(y ~ x + (1|g), poisson), V = Vpois),
  pois_under = list(cls = "lme4", gen = function(G = 100, m = 5, olre = 0){ d = mkBase(G, m) # binomial(2) data fitted as Poisson
      d$y = rbinom(nrow(d), 2, plogis(d$x + rnorm(G, 0, 0.5)[d$g])); d },
    fit = glmerFix(y ~ x + (1|g), poisson), V = Vpois),
  bern_2 = list(cls = "lme4", gen = function(G = 100, m = 2, olre = 0){ d = mkBase(G, m)
      d$y = rbinom(nrow(d), 1, plogis(qlogis(0.05) + d$x + rnorm(G, 0, 1)[d$g])); d },
    fit = glmerFix(y ~ x + (1|g), binomial), V = Vbin(1)),
  pois_tmb = list(cls = "glmmTMB", gen = function(G = 100, m = 2, olre = 0){ d = mkBase(G, m)
      d$y = rpois(nrow(d), exp(0.5 + d$x + rnorm(G, 0, 1)[d$g] + rnorm(nrow(d), 0, olre))); d },
    fit = tmbFix(y ~ x + (1|g), poisson), V = Vpois),
  nb2_tmb = list(cls = "glmmTMB", gen = function(G = 100, m = 5, olre = 0){ d = mkBase(G, m)
      d$y = rnbinom(nrow(d), size = 2, mu = exp(0.5 + d$x + rnorm(G, 0, 0.5)[d$g] + rnorm(nrow(d), 0, olre))); d },
    fit = tmbFix(y ~ x + (1|g), nbinom2), V = Vnb2),
  ar1_tmb = list(cls = "glmmTMB", gen = function(G = 4, m = 50, olre = 0){ d = mkBase(G, m)
      d$y = d$x + ar1RE(G, m, 0.7, 1) + rnorm(nrow(d), 0, 0.5); d },
    fit = tmbFix(y ~ x + ar1(times + 0 | g), gaussian), V = Vgauss),
  pois_spamm = list(cls = "spaMM", gen = function(G = 100, m = 5, olre = 0){ d = mkBase(G, m)
      d$y = rpois(nrow(d), exp(0.5 + d$x + rnorm(G, 0, 0.5)[d$g] + rnorm(nrow(d), 0, olre))); d },
    fit = spammFix(y ~ x + (1|g), poisson()), V = Vpois),
  pois_gam = list(cls = "mgcv", gen = function(G = 100, m = 5, olre = 0){ d = mkBase(G, m)
      d$y = rpois(nrow(d), exp(0.5 + d$x + rnorm(G, 0, 0.5)[d$g] + rnorm(nrow(d), 0, olre))); d },
    fit = gamFix(y ~ x + s(g, bs = "re"), poisson), V = Vpois, usim = gamUsim)
)

cells = rbind(
  data.frame(s = "lmm_lmer", G = c(100, 1000), m = 2, olre = 0),
  data.frame(s = "pois_slope", G = 100, m = 5, olre = c(0, 0.5)),
  data.frame(s = "pois_slope", G = 1000, m = 5, olre = 0),
  data.frame(s = "pois_crossed", G = 100, m = 5, olre = c(0, 0.5)),
  data.frame(s = "pois_olre", G = 400, m = 1, olre = 0),
  data.frame(s = "pois_under", G = 100, m = 5, olre = 0),
  data.frame(s = "bern_2", G = c(100, 1000), m = 2, olre = 0),
  data.frame(s = "pois_tmb", G = 100, m = 2, olre = c(0, 0.5)),
  data.frame(s = "nb2_tmb", G = 100, m = 5, olre = c(0, 0.5)),
  data.frame(s = "ar1_tmb", G = 4, m = 50, olre = 0),
  data.frame(s = "pois_spamm", G = 100, m = 5, olre = c(0, 0.5)),
  data.frame(s = "pois_gam", G = 100, m = 5, olre = c(0, 0.5)),
  stringsAsFactors = FALSE)
if(smoke) cells = cells[!duplicated(cells$s), ]

one = function(cell){
  sc = S[[cell$s]]
  d = if(cell$s %in% c("lmm_lmer")) sc$gen(cell$G, cell$m) else sc$gen(cell$G, cell$m, cell$olre)
  fit0 = sc$fit(d)
  t0 = proc.time()[3]
  so = simulateResiduals(fit0, n = nSim, seed = FALSE)
  tCur = testDispersion(so, plot = FALSE)
  timeCur = proc.time()[3] - t0
  fh = (so$fittedPredictedResponse + rowMeans(so$simulatedResponse)) / 2
  tB = testGeneric(so, summary = function(z) var(z - fh), alternative = "two.sided", plot = FALSE)
  singular = tryCatch(isSingular(fit0), error = function(e) NA)
  if(modeB) return(c(statCur = unname(tCur$statistic), pCur = tCur$p.value, statB = unname(tB$statistic),
                     pB = tB$p.value, singular = singular, timeCur = timeCur))
  t0 = proc.time()[3]
  Ysim = if(is.null(sc$usim)) simulateResiduals(fit0, n = nSim, seed = FALSE, simulateREs = "unconditional")$simulatedResponse
         else sc$usim(fit0, d, nSim)
  k = if(cell$s == "bern_2") 1 else NA
  stat = function(y){
    dd = d; dd$y = y; r = sc$fit(dd, fix = fit0)
    mu = as.vector(fitted(r)); sum((y - mu)^2 / pmax(sc$V(mu, fit0), 1e-12))
  }
  obs = stat(d$y)
  sim = apply(Ysim, 2, function(y) tryCatch(stat(y), error = function(e) NA))
  timeA = proc.time()[3] - t0
  # check: refit of the observed data with fixed parameters reproduces the original fit
  dd = d; check = max(abs(as.vector(fitted(sc$fit(dd, fix = fit0))) - as.vector(fitted(fit0))))
  c(statCur = unname(tCur$statistic), pCur = tCur$p.value,
    statA = obs / mean(sim, na.rm = TRUE), pA = getP(sim[!is.na(sim)], obs, alternative = "two.sided"),
    failA = mean(is.na(sim)), check = check, singular = singular, timeCur = timeCur, timeA = timeA)
}

library(parallel)
pkgPath = normalizePath("../../DHARMa")
jobs = expand.grid(rep = seq_len(reps), cell = seq_len(nrow(cells)))
jobs = jobs[cells$G[jobs$cell] < 1000 | jobs$rep <= ceiling(reps / 2), ] # half the data sets for 1000 groups
jobs = jobs[order(-cells$G[jobs$cell]), ] # large cells first (load balancing)
cl = makeCluster(workers)
clusterExport(cl, c("one", "modeB", "nSim", "cells", "pkgPath", "jobs", "S", "noOpt", "mkBase", "ar1RE", "glmerFix", "lmerFix",
                    "tmbFix", "spammFix", "gamFix", "gamUsim", "Vpois", "Vgauss", "Vbin", "Vnb2"))
invisible(clusterEvalQ(cl, {
  Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
  suppressMessages({pkgload::load_all(pkgPath, quiet = TRUE, export_all = FALSE)
    library(lme4); library(glmmTMB); library(spaMM); library(mgcv)})
  spaMM.options(nb_cores = 1)
  getP <<- DHARMa:::getP
  NULL
}))
clusterSetRNGStream(cl, 663)
res = parLapplyLB(cl, seq_len(nrow(jobs)), function(j){
  r = tryCatch(suppressWarnings(suppressMessages(one(cells[jobs$cell[j], ]))), error = function(e) conditionMessage(e))
  if(is.character(r)) paste(cells$s[jobs$cell[j]], r) else c(cell = jobs$cell[j], r)
})
stopCluster(cl)
err = sapply(res, is.character)
cat(sum(err), "failed data sets\n"); if(any(err)) print(table(unlist(res[err])))
res = as.data.frame(do.call(rbind, res[!err]))
if(!smoke) saveRDS(list(cells = cells, res = res, nSim = nSim), if(modeB) "663_B.rds" else "663_A.rds")
if(modeB){
  fmt = function(s, p) sprintf("%.3f %3.0f/%2.0f", mean(s), 100 * mean(p < .05 & s > 1), 100 * mean(p < .05 & s < 1))
  out = do.call(rbind, lapply(split(res, res$cell), function(r) cbind(cells[r$cell[1], ], nData = nrow(r),
    singular = round(mean(r$singular), 2), cur = fmt(r$statCur, r$pCur), B = fmt(r$statB, r$pB))))
  options(width = 250); print(out, row.names = FALSE); quit(save = "no")
}

# mean statistic, % flagged as overdispersed / % flagged as underdispersed
fmt = function(s, p) sprintf("%.3f %3.0f/%2.0f", mean(s), 100 * mean(p < .05 & s > 1), 100 * mean(p < .05 & s < 1))
out = do.call(rbind, lapply(split(res, res$cell), function(r){
  cbind(cells[r$cell[1], ], nData = nrow(r), singular = round(mean(r$singular), 2),
        cur = fmt(r$statCur, r$pCur), A = fmt(r$statA, r$pA), failA = round(mean(r$failA), 3),
        maxCheck = signif(max(r$check), 2), secCur = round(mean(r$timeCur), 1), secA = round(mean(r$timeA), 1))
}))
options(width = 250); print(out, row.names = FALSE)
if(any(res$singular == 1, na.rm = TRUE)) { cat("\nA by singular fit (bern_2):\n")
  b = res[cells$s[res$cell] == "bern_2", ]; print(aggregate(cbind(statA, overA = pA < .05 & statA > 1) ~ cell + singular, b, mean)) }
