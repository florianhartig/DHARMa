# ISSUE 341: DHARMa residuals for INLA / inlabru models, check of the simulations
#
# Question: are simulations from INLA (inla.posterior.sample) and inlabru (generate)
# correct, and why does the dispersion test flag correct Poisson GLMMs fitted with
# INLA as underdispersed? Notes and results: 341_inlaSimulation.md.
#
# Parts (one part per R process; results go to 341_<part>.rds, ignored by git):
#   check    one data set: INLA vs glmer estimates, posterior draws vs INLA summaries,
#            Predictor rows vs sum of latent components, inlabru generate() vs INLA,
#            inla.posterior.sample() defaults
#   main     NREP data sets, correct Poisson GLMM, several simulation variants and
#            reference points from the same fits (INLA, inlabru, glmer, true parameters);
#            argument: number of groups (default 10)
#   brms     NREP data sets, brms (default priors) through simulateResiduals(); argument as for main
#   createDHARMa  NREP data sets (default 300), INLA joint draws read in with createDHARMa():
#            fittedPredictedResponse omitted (default: mean of the simulations), median
#            posterior prediction (as recommended in ?createDHARMa), population level;
#            argument as for main. Environment DHARMA_LIB: library with another DHARMa
#            version (e.g. 0.5.1 installed from the git tag v0.5.1), else this repository
#   summary  rejection rates with 95% Wilson intervals
#
# Usage: Rscript 341_inlaSimulation.R <part> [groups]   (working directory: Code/DHARMaIssues)
# Environment: NREP (data sets, default 500 for main, 300 for brms and createDHARMa), NCORES (default 6)
# Run time on the 2026 desktop PC (6 workers): main about 20 min per number of groups, brms and createDHARMa
# about 4 min each.
#
# Versions: R 4.6.2, DHARMa from this repository at c0e84f7 (master), INLA 26.08.07, inlabru 2.15.0, lme4 (see sessionInfo in the rds files),
# brms 2.24.1 / rstan 2.39.1. Seeds: data set r uses seed r (+ 1e5 for 50 groups) for set.seed() and
# for the seed argument of inla.posterior.sample() / generate(); their draws are reproducible
# only with both (see part check).

args = commandArgs(TRUE)
part = args[1]
nGroups = if (length(args) > 1) as.integer(args[2]) else 10
nRep = as.integer(Sys.getenv("NREP", if (identical(part, "brms")) "300" else "500"))
nCores = as.integer(Sys.getenv("NCORES", "6"))
n = 200; sdRE = 0.5; b = c(0.5, 1); nSim = 250

seedOf = function(r, nGroups) r + if (nGroups == 10) 0 else 1e5
mkData = function(r, nGroups) {
  set.seed(seedOf(r, nGroups))
  x = runif(n, -1.5, 1.5)
  group = rep(1:nGroups, length.out = n)
  re = rnorm(nGroups, sd = sdRE)
  muTrue = exp(b[1] + b[2] * x + re[group])
  data.frame(y = rpois(n, muTrue), x, group, muTrue)
}

setup = function() {
  Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
  suppressMessages({
    pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE)
    library(INLA); library(inlabru); library(lme4)
  })
  inla.setOption(num.threads = "1:1")
  invisible(NULL)
}

# dispersion statistic and p-values for simulations sim (n x nSim) and reference fitted
tests = function(sim, y, fitted) {
  res = createDHARMa(simulatedResponse = sim, observedResponse = y,
                     fittedPredictedResponse = fitted, integerResponse = TRUE)
  d = testDispersion(res, plot = FALSE)
  c(stat = unname(d$statistic), p = d$p.value,
    pUnif = testUniformity(res, plot = FALSE)$p.value)
}

oneRep = function(r, nGroups) {
  d = mkData(r, nGroups)
  out = list()
  # INLA, default prior (loggamma(1, 5e-5) on the precision)
  fit = inla(y ~ x + f(group, model = "iid"), family = "poisson", data = d,
             control.compute = list(config = TRUE))
  rows = paste0("Predictor:", 1:n)
  draws = inla.posterior.sample(nSim, fit, seed = seedOf(r, nGroups))
  eta = sapply(draws, function(s) s$latent[rows, 1])
  muJoint = exp(eta)
  simJoint = matrix(rpois(length(muJoint), muJoint), n)
  fe = fit$summary.fixed$mean
  popFit = exp(fe[1] + fe[2] * d$x)                 # population level, as getFitted() for glmer
  condFit = apply(muJoint, 1, median)               # conditional, as in the recipe
  muPlug = exp(fit$summary.linear.predictor$mean)   # posterior mean of eta, no parameter uncertainty
  simPlug = matrix(rpois(n * nSim, muPlug), n)
  out$inlaJoint_cond = tests(simJoint, d$y, condFit)
  out$inlaJoint_pop = tests(simJoint, d$y, popFit)
  out$inlaPlug_cond = tests(simPlug, d$y, muPlug)
  out$inlaPlug_pop = tests(simPlug, d$y, popFit)
  # INLA, PC prior on the precision (P(sd > 1) = 0.01)
  fitPC = inla(y ~ x + f(group, model = "iid",
                         hyper = list(prec = list(prior = "pc.prec", param = c(1, 0.01)))),
               family = "poisson", data = d, control.compute = list(config = TRUE))
  drawsPC = inla.posterior.sample(nSim, fitPC, seed = seedOf(r, nGroups))
  muPC = exp(sapply(drawsPC, function(s) s$latent[rows, 1]))
  simPC = matrix(rpois(length(muPC), muPC), n)
  fePC = fitPC$summary.fixed$mean
  out$inlaPC_cond = tests(simPC, d$y, apply(muPC, 1, median))
  out$inlaPC_pop = tests(simPC, d$y, exp(fePC[1] + fePC[2] * d$x))
  # inlabru, default prior, generate()
  fitBru = bru(~ Intercept(1) + bx(x) + re(group, model = "iid"),
               bru_obs(y ~ ., family = "poisson", data = d))
  muBru = generate(fitBru, newdata = d, formula = ~ exp(Intercept + bx + re), n.samples = nSim,
                    seed = seedOf(r, nGroups))
  simBru = matrix(rpois(length(muBru), muBru), n)
  feBru = fitBru$summary.fixed$mean
  out$bru_cond = tests(simBru, d$y, apply(muBru, 1, median))
  out$bru_pop = tests(simBru, d$y, exp(feBru[1] + feBru[2] * d$x))
  # glmer (ML plug-in): DHARMa default = conditional simulations, population-level fitted
  m = glmer(y ~ x + (1 | group), family = poisson, data = d)
  res = simulateResiduals(m, n = nSim)
  out$glmer_default = tests(res$simulatedResponse, d$y, res$fittedPredictedResponse)
  out$glmer_cond = tests(res$simulatedResponse, d$y, fitted(m))
  resU = simulateResiduals(m, n = nSim, simulateREs = "unconditional")
  out$glmer_uncond = tests(resU$simulatedResponse, d$y, resU$fittedPredictedResponse)
  # true parameters and true random effects: checks the test itself
  simTrue = matrix(rpois(n * nSim, d$muTrue), n)
  out$true = tests(simTrue, d$y, d$muTrue)
  z = do.call(rbind, out)
  c(setNames(as.vector(z), outer(rownames(z), colnames(z), paste, sep = ".")),
    sdInla = 1 / sqrt(fit$summary.hyperpar$mean), sdPC = 1 / sqrt(fitPC$summary.hyperpar$mean),
    sdGlmer = sqrt(VarCorr(m)$group[1]))
}

if (identical(part, "check")) {
  setup()
  d = mkData(1, 10)
  fit = inla(y ~ x + f(group, model = "iid"), family = "poisson", data = d,
             control.compute = list(config = TRUE))
  m = glmer(y ~ x + (1 | group), family = poisson, data = d)
  cat("Fixed effects INLA (mean):", round(fit$summary.fixed$mean, 3),
      " glmer:", round(fixef(m), 3), "\n")
  cat("RE sd INLA (1/sqrt(mean prec)):", round(1 / sqrt(fit$summary.hyperpar$mean), 3),
      " posterior median of sd:", round(1 / sqrt(fit$summary.hyperpar$`0.5quant`), 3),
      " glmer:", round(sqrt(VarCorr(m)$group[1]), 3), "\n")
  cat("RE estimates INLA:", round(fit$summary.random$group$mean, 3), "\n")
  cat("RE estimates glmer:", round(ranef(m)$group[, 1], 3), "\n")
  cat("cor(INLA eta mean, glmer conditional eta):",
      round(cor(fit$summary.linear.predictor$mean, predict(m)), 5),
      " max abs diff:", round(max(abs(fit$summary.linear.predictor$mean - predict(m))), 4), "\n")
  cat(deparse(args(inla.posterior.sample)), sep = "\n")
  set.seed(2)
  s = inla.posterior.sample(4000, fit, seed = 2L)
  rows = paste0("Predictor:", 1:n)
  eta = sapply(s, function(z) z$latent[rows, 1])
  # Predictor rows = Intercept + beta * x + u[group]? (no double counting of the RE)
  lat = rownames(s[[1]]$latent)
  rebuilt = sapply(s, function(z) {
    l = z$latent[, 1]
    l[grep("^\\(Intercept\\)", lat)] + l[grep("^x", lat)] * d$x + l[grep("^group:", lat)][d$group]
  })
  cat("max |Predictor - (Intercept + x + group)| over draws:", signif(max(abs(eta - rebuilt)), 3), "\n")
  cat("draws vs summary.linear.predictor: mean diff (max abs)",
      round(max(abs(rowMeans(eta) - fit$summary.linear.predictor$mean)), 4),
      " sd ratio (range)", round(range(apply(eta, 1, sd) / fit$summary.linear.predictor$sd), 3), "\n")
  hyp = sapply(s, function(z) z$hyperpar[1])
  cat("hyperparameter draws: mean prec", round(mean(hyp), 2), " INLA summary", round(fit$summary.hyperpar$mean, 2), "\n")
  u = sapply(s, function(z) z$latent[grep("^group:", lat), 1])
  cat("sd(u) within draw vs RE sd of the same draw: cor",
      round(cor(apply(u, 2, sd), 1 / sqrt(hyp)), 3), "\n")
  fitBru = bru(~ Intercept(1) + bx(x) + re(group, model = "iid"),
               bru_obs(y ~ ., family = "poisson", data = d))
  set.seed(3)
  etaBru = generate(fitBru, newdata = d, formula = ~ Intercept + bx + re, n.samples = 4000, seed = 3L)
  cat("inlabru generate vs INLA draws: max abs diff of means", round(max(abs(rowMeans(etaBru) - rowMeans(eta))), 4),
      " sd ratio (range)", round(range(apply(etaBru, 1, sd) / apply(eta, 1, sd)), 3), "\n")
  # reproducibility of the draws: seed argument alone, set.seed() alone, both
  ps = function(sd) sapply(inla.posterior.sample(100, fit, seed = sd), function(z) z$latent[rows, 1])
  a1 = ps(5L); a2 = ps(5L)
  set.seed(5); b1 = ps(0L); set.seed(5); b2 = ps(0L)
  set.seed(5); c1 = ps(5L); set.seed(5); c2 = ps(5L)
  cat("INLA, max diff of two calls: seed only", signif(max(abs(a1 - a2)), 3), " set.seed only", signif(max(abs(b1 - b2)), 3),
      " both", signif(max(abs(c1 - c2)), 3), "\n")
  gs = function(sd) generate(fitBru, newdata = d, formula = ~ Intercept + bx + re, n.samples = 100, seed = sd)
  a1 = gs(5L); a2 = gs(5L)
  set.seed(5); b1 = gs(0L); set.seed(5); b2 = gs(0L)
  set.seed(5); c1 = gs(5L); set.seed(5); c2 = gs(5L)
  cat("inlabru, max diff of two calls: seed only", signif(max(abs(a1 - a2)), 3), " set.seed only", signif(max(abs(b1 - b2)), 3),
      " both", signif(max(abs(c1 - c2)), 3), "\n")
  # posterior predictive variance vs plug-in variance (Poisson): extra variance from parameters
  mu = exp(eta)
  cat("mean posterior predictive var / mean plug-in Poisson var:",
      round(mean(rowMeans(mu) + apply(mu, 1, var)) / mean(exp(fit$summary.linear.predictor$mean)), 4), "\n")
  print(sessionInfo())
}

if (identical(part, "main")) {
  library(parallel)
  cl = makeCluster(nCores)
  clusterExport(cl, c("n", "sdRE", "b", "nSim", "nGroups", "seedOf", "mkData", "setup", "tests", "oneRep"))
  clusterEvalQ(cl, setup())
  t0 = Sys.time()
  r = parLapply(cl, seq_len(nRep), function(i) tryCatch(oneRep(i, nGroups), error = function(e) conditionMessage(e)))
  info = clusterEvalQ(cl, sessionInfo())[[1]]
  stopCluster(cl)
  ok = sapply(r, is.numeric)
  cat("failed:", sum(!ok), "\n"); if (any(!ok)) print(unique(unlist(r[!ok])))
  res = do.call(rbind, r[ok])
  saveRDS(list(res = res, info = info), sprintf("341_main_G%d.rds", nGroups))
  cat("time:", format(Sys.time() - t0), "\n")
}

if (identical(part, "brms")) {
  suppressMessages({
    pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE)
    library(brms); library(parallel)
  })
  d0 = mkData(1, nGroups)
  base = brm(y ~ x + (1 | group), family = poisson, data = d0, chains = 0, refresh = 0)
  cl = makeCluster(nCores)
  clusterExport(cl, c("n", "sdRE", "b", "nSim", "seedOf", "mkData", "tests", "base", "nGroups"))
  clusterEvalQ(cl, suppressMessages({
    pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE); library(brms)}))
  t0 = Sys.time()
  r = parLapply(cl, seq_len(nRep), function(i) tryCatch({
    d = mkData(i, nGroups)
    fit = update(base, newdata = d, chains = 2, iter = 2000, warmup = 1000,
                 thin = 8, refresh = 0, seed = seedOf(i, nGroups), recompile = FALSE)   # 250 draws
    res = simulateResiduals(fit, n = nSim)   # DHARMa brms path: posterior_predict, fitted = population level
    condFit = apply(posterior_epred(fit, ndraws = nSim), 2, median)
    sdPost = summary(fit)$random$group[1, "Estimate"]
    z = rbind(brms_pop = tests(res$simulatedResponse, d$y, res$fittedPredictedResponse),
              brms_cond = tests(res$simulatedResponse, d$y, condFit))
    c(setNames(as.vector(z), outer(rownames(z), colnames(z), paste, sep = ".")), sdBrms = sdPost,
      maxRhat = max(rhat(fit), na.rm = TRUE), minEssRatio = min(neff_ratio(fit), na.rm = TRUE))
  }, error = function(e) conditionMessage(e)))
  stopCluster(cl)
  ok = sapply(r, is.numeric)
  cat("failed:", sum(!ok), "\n"); if (any(!ok)) print(unique(unlist(r[!ok])))
  saveRDS(list(res = do.call(rbind, r[ok]), info = sessionInfo()), sprintf("341_brms_G%d.rds", nGroups))
  cat("time:", format(Sys.time() - t0), "\n")
}

if (identical(part, "createDHARMa")) {
  if (!nzchar(Sys.getenv("NREP"))) nRep = 300
  library(parallel)
  dharmaLib = Sys.getenv("DHARMA_LIB")
  cl = makeCluster(nCores)
  clusterExport(cl, c("n", "sdRE", "b", "nSim", "nGroups", "seedOf", "mkData", "dharmaLib"))
  clusterEvalQ(cl, {
    Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
    suppressMessages({
      if (nzchar(dharmaLib)) library(DHARMa, lib.loc = dharmaLib)
      else pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE)
      library(INLA)})
    inla.setOption(num.threads = "1:1")
  })
  t0 = Sys.time()
  r = parLapply(cl, seq_len(nRep), function(i) tryCatch({
    d = mkData(i, nGroups)
    fit = inla(y ~ x + f(group, model = "iid"), family = "poisson", data = d,
               control.compute = list(config = TRUE))
    draws = inla.posterior.sample(nSim, fit, seed = seedOf(i, nGroups))
    mu = exp(sapply(draws, function(s) s$latent[paste0("Predictor:", 1:n), 1]))
    sim = matrix(rpois(length(mu), mu), n)
    fe = fit$summary.fixed$mean
    refs = list(default = NULL, median = apply(mu, 1, median), pop = exp(fe[1] + fe[2] * d$x))
    z = t(sapply(refs, function(f) {
      res = suppressMessages(createDHARMa(simulatedResponse = sim, observedResponse = d$y,
                                          fittedPredictedResponse = f, integerResponse = TRUE))
      t = testDispersion(res, plot = FALSE)
      c(stat = unname(t$statistic), p = t$p.value)
    }))
    setNames(as.vector(z), outer(paste0("cd_", rownames(z)), colnames(z), paste, sep = "."))
  }, error = function(e) conditionMessage(e)))
  version = clusterEvalQ(cl, format(packageVersion("DHARMa")))[[1]]
  stopCluster(cl)
  ok = sapply(r, is.numeric)
  cat("DHARMa", version, "failed:", sum(!ok), "\n"); if (any(!ok)) print(unique(unlist(r[!ok])))
  saveRDS(list(res = do.call(rbind, r[ok]), version = version),
          sprintf("341_createDHARMa_G%d_v%s.rds", nGroups, version))
  cat("time:", format(Sys.time() - t0), "\n")
}

if (identical(part, "summary")) {
  wilson = function(k, N) {
    z = 1.96; p = k / N; c0 = (p + z^2 / (2 * N)) / (1 + z^2 / N)
    h = z * sqrt(p * (1 - p) / N + z^2 / (4 * N^2)) / (1 + z^2 / N)
    sprintf("%4.1f (%4.1f-%4.1f)", 100 * p, 100 * (c0 - h), 100 * (c0 + h))
  }
  for (f in list.files(pattern = "^341_(main|brms|createDHARMa)_G[0-9]+.*\\.rds$")) {
    res = readRDS(f)$res
    v = unique(sub("\\..*", "", grep("\\.stat$", colnames(res), value = TRUE)))
    N = nrow(res)
    tab = data.frame(variant = v,
      meanStat = sapply(v, function(s) round(mean(res[, paste0(s, ".stat")]), 3)),
      rejDisp = sapply(v, function(s) wilson(sum(res[, paste0(s, ".p")] < 0.05), N)),
      rejOver = sapply(v, function(s) wilson(sum(res[, paste0(s, ".p")] < 0.05 & res[, paste0(s, ".stat")] > 1), N)),
      rejUnder = sapply(v, function(s) wilson(sum(res[, paste0(s, ".p")] < 0.05 & res[, paste0(s, ".stat")] < 1), N)),
      meanP = sapply(v, function(s) round(mean(res[, paste0(s, ".p")]), 2)),
      rejUnif = sapply(v, function(s) if (paste0(s, ".pUnif") %in% colnames(res))
        wilson(sum(res[, paste0(s, ".pUnif")] < 0.05), N) else "-"))
    cat("\n", f, " (", N, " data sets)\n", sep = "")
    print(tab, row.names = FALSE)
    sds = grep("^sd", colnames(res), value = TRUE)
    if (length(sds)) cat("mean estimated RE sd (true 0.5):", paste(sds, round(colMeans(res[, sds, drop = FALSE]), 3)), "\n")
    if ("maxRhat" %in% colnames(res)) cat("brms convergence: share max Rhat > 1.01:", round(mean(res[, "maxRhat"] > 1.01), 3),
      " median of min ESS ratio:", round(median(res[, "minEssRatio"]), 2), "\n")
  }
}
