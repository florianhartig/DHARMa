# ISSUE 341: calibration of DHARMa's INLA / inlabru support (simulateResiduals() on inla and bru fits)
#
# For each supported likelihood, correctly specified GLMMs (random intercept, 20 groups of 10,
# n = 200; E, Ntrials or scale varying between observations) are fitted with INLA, and with
# inlabru for Poisson; the share of p < 0.05 of the default tests is recorded. Variant
# "overdispersed": negative binomial data (size 2) fitted as Poisson, for power. Notes:
# 341_inlaImplementation.md (section "DHARMa support").
#
# Usage: Rscript 341_inlaSupport.R   (working directory: Code/DHARMaIssues; about 30 min with 7 cores)
# Environment: NREP (data sets per family, default 100), NCORES (default 6), FAMS (variants,
# comma-separated; default all).
# Versions: R 4.6.2, INLA 26.08.07, inlabru 2.15.0, DHARMa from this repository.
# Seeds: data set r uses set.seed(r); simulateResiduals() with its default seed.

nRep = as.integer(Sys.getenv("NREP", "100"))
nCores = as.integer(Sys.getenv("NCORES", "6"))

oneRep = function(r, fam) {
  set.seed(r)
  n = 200; G = 20
  d = data.frame(x = runif(n, -1, 1), g = rep(1:G, length.out = n))
  eta = (if (fam %in% c("binomial", "beta")) 0 else 0.5) + d$x + rnorm(G, sd = 0.5)[d$g]
  E = runif(n, 0.5, 2); N = sample(1:10, n, TRUE); sc = runif(n, 0.5, 2)
  d$y = switch(fam,
    poisson = , bru = rpois(n, E * exp(eta)),
    overdispersed = rnbinom(n, mu = E * exp(eta), size = 2),
    binomial = rbinom(n, N, plogis(eta)),
    nbinomial = rnbinom(n, mu = E * exp(eta), size = 2),
    gaussian = rnorm(n, eta, 1 / sqrt(4 * sc)),
    zeroinflatedpoisson1 = rpois(n, E * exp(eta)) * rbinom(n, 1, 0.7),
    gamma = rgamma(n, shape = 3 * sc, rate = 3 * sc / exp(eta)),
    beta = rbeta(n, plogis(eta) * 10 * sc, (1 - plogis(eta)) * 10 * sc))
  cc = list(config = TRUE)
  fit = switch(fam,
    bru = bru(~ Intercept(1) + x + re(g, model = "iid"), bru_obs(y ~ ., family = "poisson", data = d, E = E)),
    overdispersed = inla(y ~ x + f(g, model = "iid"), family = "poisson", data = d, E = E, control.compute = cc),
    poisson = , nbinomial = , zeroinflatedpoisson1 = inla(y ~ x + f(g, model = "iid"), family = fam, data = d, E = E, control.compute = cc),
    binomial = inla(y ~ x + f(g, model = "iid"), family = fam, data = d, Ntrials = N, control.compute = cc),
    inla(y ~ x + f(g, model = "iid"), family = fam, data = d, scale = sc, control.compute = cc))
  res = simulateResiduals(fit)
  c(uniformity = testUniformity(res, plot = FALSE)$p.value,
    dispersion = testDispersion(res, plot = FALSE)$p.value,
    dispersionStat = unname(testDispersion(res, plot = FALSE)$statistic),
    quantiles = testQuantiles(res, plot = FALSE)$p.value,
    outliers = testOutliers(res, plot = FALSE)$p.value)
}

library(parallel)
cl = makeCluster(nCores)
clusterExport(cl, "oneRep")
invisible(clusterEvalQ(cl, {
  Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
  suppressMessages({pkgload::load_all("../../DHARMa", quiet = TRUE); library(INLA); library(inlabru)})
  inla.setOption(num.threads = "1:1")
}))
fams = strsplit(Sys.getenv("FAMS", "poisson,bru,binomial,nbinomial,gaussian,zeroinflatedpoisson1,gamma,beta,overdispersed"), ",")[[1]]
t0 = Sys.time()
out = lapply(fams, function(fam) {
  r = parLapply(cl, seq_len(nRep), function(i, fam) tryCatch(suppressWarnings(suppressMessages(oneRep(i, fam))),
                error = function(e) conditionMessage(e)), fam = fam)
  ok = sapply(r, is.numeric)
  if (any(!ok)) print(unique(unlist(r[!ok])))
  m = do.call(rbind, r[ok])
  data.frame(family = fam, n = sum(ok),
             uniformity = mean(m[, "uniformity"] < 0.05), dispersion = mean(m[, "dispersion"] < 0.05),
             dispersionRatio = round(mean(m[, "dispersionStat"]), 3), quantiles = mean(m[, "quantiles"] < 0.05),
             outliers = mean(m[, "outliers"] < 0.05))
})
stopCluster(cl)
print(do.call(rbind, out), row.names = FALSE)
cat("time:", format(Sys.time() - t0), "\n")
