# ISSUE 43: which predictions to plot and test residuals of mixed models against
#
# Question: for correctly specified GLMMs, against which values of fittedPredictedResponse
# (x-axis of plotResiduals(), predictor of testQuantiles(), reference of testDispersion())
# are DHARMa residuals free of spurious patterns? Compared for ML fits (glmer, plug-in
# simulations) and Bayesian fits (INLA joint posterior draws), each with conditional and
# unconditional simulations. Notes and results: 43_predictorScale.md.
#
# x-axis values (all on the response scale):
#   pop         population level, random effects set to 0 (getFitted() default; for a monotone
#               link equal to the median over the random effects); Bayes: posterior median
#   margMedian  Bayes only: median of the posterior draws of the mean with re-simulated random
#               effects (marginal median including parameter uncertainty)
#   margMean    mean over the random-effect distribution, E[g^-1(X b + Z u)]; Bayes: mean of
#               the posterior draws of the mean with re-simulated random effects
#   cond        conditional on the fitted random effects (glmer: BLUPs; Bayes: posterior median)
#   simMean     mean of the simulations (createDHARMa() default)
#
# Usage: Rscript 43_predictorScale.R <scenario> | spread | summary   (working directory: Code/DHARMaIssues)
# spread: spread of the residuals along the predicted value (mechanism, see notes)
# Scenarios (n = 200 unless stated; slope 1, x ~ U(-1.5, 1.5)):
#   poisRI10   Poisson, random intercept sd 0.5, 10 groups x 20, intercept 0.5
#   poisRI50   same, 50 groups x 4
#   poisRS     Poisson, random intercept and slope sd 0.5 each (uncorrelated), 20 groups x 10
#   binomRI50  binomial with 10 trials, random intercept sd 1, 50 groups x 4, intercept 0
#   poisSmall  Poisson, random intercept sd 0.8, 5 groups x 6 (n = 30), intercept -0.5
#              (few data: skewed posteriors)
# Results go to 43_<scenario>.rds (ignored by git).
# Environment: NREP (data sets, default 200), NCORES (default 6).
# Versions: R 4.6.2, DHARMa from this repository at c0e84f7 (master), lme4 2.1-0,
# INLA 26.08.07. Seeds: data set r uses set.seed(r) and seed r for inla.posterior.sample()
# (its draws are reproducible only with both, see 341_inlaSimulation.md).

args = commandArgs(TRUE)
scenario = args[1]
nRep = as.integer(Sys.getenv("NREP", "200"))
nCores = as.integer(Sys.getenv("NCORES", "6"))
nSim = 250

mkData = function(r, scenario) {
  set.seed(r)
  G = switch(scenario, poisRI10 = 10, poisRI50 = 50, poisRS = 20, binomRI50 = 50, poisSmall = 5)
  n = if (scenario == "poisSmall") 30 else 200
  group = rep(1:G, length.out = n)
  x = runif(n, -1.5, 1.5)
  sd0 = switch(scenario, binomRI50 = 1, poisSmall = 0.8, 0.5)
  u0 = rnorm(G, sd = sd0)
  u1 = if (scenario == "poisRS") rnorm(G, sd = 0.5) else 0 * u0
  b0 = switch(scenario, binomRI50 = 0, poisSmall = -0.5, 0.5)
  eta = b0 + x + u0[group] + u1[group] * x
  binom = scenario == "binomRI50"
  y = if (binom) rbinom(n, 10, plogis(eta)) else rpois(n, exp(eta))
  data.frame(y, fail = if (binom) 10 - y else NA, x, group = factor(group), group2 = group)
}

# dispersion and quantile test for simulations sim against each x-axis in refs
testAll = function(sim, y, refs, prefix) {
  out = list(); pq = list()
  rk = sapply(refs, rank)
  for (f in names(refs)) {
    r2 = createDHARMa(simulatedResponse = sim, observedResponse = y,
                      fittedPredictedResponse = refs[[f]], integerResponse = TRUE)
    dsp = testDispersion(r2, plot = FALSE)
    # testQuantiles uses the ranks of the predictor: reuse the result for identical ranks
    same = names(pq)[vapply(names(pq), function(g) identical(rk[, f], rk[, g]), logical(1))]
    pq[[f]] = if (length(same)) pq[[same[1]]] else testQuantiles(r2, plot = FALSE)$p.value
    out[[paste(prefix, f, sep = "_")]] = c(dispStat = unname(dsp$statistic), pDisp = dsp$p.value,
                                           pQuant = unname(pq[[f]]))
  }
  out
}

oneRep = function(r, scenario) {
  d = mkData(r, scenario)
  n = nrow(d)
  binom = scenario == "binomRI50"
  slope = scenario == "poisRS"
  trials = if (binom) 10 else 1
  invlink = if (binom) plogis else exp
  rsim = function(mu) matrix(if (binom) rbinom(length(mu), 10, mu) else rpois(length(mu), mu), n)
  zq = qnorm(ppoints(201))                        # quadrature points for the marginal mean
  out = list()

  # ML: glmer, simulateResiduals()
  m = if (binom) glmer(cbind(y, fail) ~ x + (1 | group), family = binomial, data = d)
      else glmer(if (slope) y ~ x + (x || group) else y ~ x + (1 | group), family = poisson, data = d)
  vc = VarCorr(m)
  v = vc[[1]][1, 1] + (if (slope) vc[[2]][1, 1] * d$x^2 else rep(0, n))   # Var(Z u) per observation
  margMean = rowMeans(invlink(predict(m, re.form = ~0) + outer(sqrt(v), zq))) * trials
  for (simType in c("conditional", "unconditional")) {
    res = simulateResiduals(m, n = nSim, simulateREs = simType)
    sim = res$simulatedResponse
    out = c(out, testAll(sim, d$y, list(pop = res$fittedPredictedResponse, margMean = margMean,
                                        cond = fitted(m) * trials, simMean = rowMeans(sim)),
                         paste0("ML", simType)))
  }

  # Bayes: INLA joint posterior draws (default priors)
  d$idx = d$group2
  form = if (slope) y ~ x + f(group2, model = "iid") + f(idx, x, model = "iid")
         else y ~ x + f(group2, model = "iid")
  fit = inla(form, family = if (binom) "binomial" else "poisson", data = d,
             Ntrials = if (binom) rep(10, n) else NULL, control.compute = list(config = TRUE))
  draws = inla.posterior.sample(nSim, fit, seed = r)
  lat = rownames(draws[[1]]$latent)
  G = nlevels(d$group)
  get = function(s, pat) s$latent[grep(pat, lat), 1]
  etaPopD = sapply(draws, function(s) get(s, "^\\(Intercept\\)") + get(s, "^x:") * d$x)
  muCond = invlink(sapply(draws, function(s) s$latent[paste0("Predictor:", 1:n), 1]))
  muUncond = invlink(sapply(seq_along(draws), function(k) {   # new random effects per draw
    hp = draws[[k]]$hyperpar
    etaPopD[, k] + rnorm(G, sd = 1 / sqrt(hp[1]))[d$group2] +
      if (slope) rnorm(G, sd = 1 / sqrt(hp[2]))[d$group2] * d$x else 0
  }))
  refsB = list(pop = apply(invlink(etaPopD), 1, median) * trials,
               margMedian = apply(muUncond, 1, median) * trials,
               margMean = rowMeans(muUncond) * trials,
               cond = apply(muCond, 1, median) * trials)
  for (simType in c("conditional", "unconditional")) {
    sim = rsim(if (simType == "conditional") muCond else muUncond)
    out = c(out, testAll(sim, d$y, c(refsB, list(simMean = rowMeans(sim))), paste0("Bayes", simType)))
  }
  z = do.call(rbind, out)
  setNames(as.vector(z), outer(rownames(z), colnames(z), paste, sep = "."))
}

if (identical(scenario, "spread")) {
  # mechanism: share of residuals outside 0.25-0.75 per third of the predicted value
  # (poisRI50, glmer, 60 data sets; 0.5 expected for uniform residuals)
  suppressMessages({pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE); library(lme4)})
  out = t(sapply(1:60, function(r) {
    d = mkData(r, "poisRI50")
    m = glmer(y ~ x + (1 | group), family = poisson, data = d)
    unlist(lapply(c(conditional = "conditional", unconditional = "unconditional"), function(st) {
      res = simulateResiduals(m, n = nSim, simulateREs = st)
      q = cut(rank(res$fittedPredictedResponse), 3, labels = FALSE)
      c(sapply(1:3, function(k) mean(abs(res$scaledResiduals[q == k] - 0.5) > 0.25)),
        KSrej = testUniformity(res, plot = FALSE)$p.value < 0.05)
    }))
  }))
  print(round(colMeans(out), 3))
} else if (!identical(scenario, "summary")) {
  library(parallel)
  cl = makeCluster(nCores)
  clusterExport(cl, c("nSim", "mkData", "testAll", "oneRep", "scenario"))
  clusterEvalQ(cl, {
    Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
    suppressMessages({pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE)
                      library(lme4); library(INLA)})
    inla.setOption(num.threads = "1:1")
  })
  t0 = Sys.time()
  r = parLapply(cl, seq_len(nRep), function(i) tryCatch(suppressWarnings(suppressMessages(oneRep(i, scenario))),
                                                         error = function(e) conditionMessage(e)))
  info = clusterEvalQ(cl, sessionInfo())[[1]]
  stopCluster(cl)
  ok = sapply(r, is.numeric)
  cat("failed:", sum(!ok), "\n"); if (any(!ok)) print(unique(unlist(r[!ok])))
  saveRDS(list(res = do.call(rbind, r[ok]), info = info), sprintf("43_%s.rds", scenario))
  cat("time:", format(Sys.time() - t0), "\n")
} else {
  wilson = function(k, N) {
    z = 1.96; p = k / N; c0 = (p + z^2 / (2 * N)) / (1 + z^2 / N)
    h = z * sqrt(p * (1 - p) / N + z^2 / (4 * N^2)) / (1 + z^2 / N)
    sprintf("%4.1f (%4.1f-%4.1f)", 100 * p, 100 * (c0 - h), 100 * (c0 + h))
  }
  options(width = 200)
  for (f in list.files(pattern = "^43_.*\\.rds$")) {
    res = readRDS(f)$res; N = nrow(res)
    v = unique(sub("\\..*", "", colnames(res)))
    tab = data.frame(variant = v,
      dispStat = sapply(v, function(s) round(mean(res[, paste0(s, ".dispStat")]), 3)),
      dispUnder = sapply(v, function(s) wilson(sum(res[, paste0(s, ".pDisp")] < 0.05 & res[, paste0(s, ".dispStat")] < 1), N)),
      dispOver = sapply(v, function(s) wilson(sum(res[, paste0(s, ".pDisp")] < 0.05 & res[, paste0(s, ".dispStat")] > 1), N)),
      meanPDisp = sapply(v, function(s) round(mean(res[, paste0(s, ".pDisp")]), 2)),
      quant = sapply(v, function(s) wilson(sum(res[, paste0(s, ".pQuant")] < 0.05), N)),
      meanPQuant = sapply(v, function(s) round(mean(res[, paste0(s, ".pQuant")]), 2)))
    cat("\n", f, " (", N, " data sets)\n", sep = ""); print(tab, row.names = FALSE)
  }
}
