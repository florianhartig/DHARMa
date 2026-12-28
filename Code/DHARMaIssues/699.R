# Calibration of testDispersion() (default) and testOutliers(type = "bootstrap"): options for comparing
# observed and simulated data in an exchangeable way. Results and decision: see the .md file of the same name.
#
# Run from the repository root, with the number of worker processes (default 6):
#   Rscript Code/DHARMaIssues/<this file> [cores] [package]
# With "package", only the rejection rates of the installed DHARMa are calculated (part "installed package"; also for the
# seed of createDHARMa() and recalculateResiduals()), to be run with the version before (8be81c0) and after the correction.
# Versions of the reported runs: R 4.6.2 on macOS (arm64), DHARMa 0.6.0 (8be81c0).
# Prints the tables and writes them to <this file>_dispersion.csv, _outliers.csv and _fitted.csv (not committed).
# The statistics are vectorised copies; part "check" compares them with the installed DHARMa.
# Seeds are set per setting and replicate. Rates are the share of p-values < 0.05 (in %), with the p-value
# (b + 1) / (nSim + 1) (#691) and, with suffix "_old", b / nSim (before #691).

library(parallel)
options(width = 200)
cores = as.numeric(c(grep("^[0-9]+$", commandArgs(TRUE), value = TRUE), 6)[1])
file = sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
out = sub("\\.R$", "", normalizePath(file, winslash = "/"))

helpers = function(){

  pValues = function(sim, obs){ # Monte Carlo p-value and old p-value; two.sided, greater, less
    g = sum(sim >= obs); l = sum(sim <= obs); N = length(sim)
    c(two = min(1, 2 * (min(g, l) + 1) / (N + 1)), greater = (g + 1) / (N + 1), less = (l + 1) / (N + 1), two_old = min(1, 2 * min(g, l) / N))
  }
  colVar = function(x) colSums((x - rep(colMeans(x), each = nrow(x)))^2) / (nrow(x) - 1)

  # f: fittedPredictedResponse; residuals relative to the mean of f and a mean m of simulated values
  dispersion = function(y, sim, f){
    N = ncol(sim); m = rowMeans(sim)
    all = rowMeans(cbind(y, sim))
    # the same function for observed and simulated data, because rounding differences would break exact ties
    p = function(ySim, centre){v = colVar(cbind(y, ySim) - centre); pValues(v[-1], v[1])}
    list(
      fittedOnly = p(sim, f),                                          # DHARMa 0.5.1
      master     = p(sim + (sim - m) / (2 * (N - 1)), (f + m) / 2),    # mean of the other simulations
      others     = p(sim + (sim - y) / (2 * N), (f + m) / 2),          # mean of the other nSim values, incl. y
      allValues  = p(sim, (f + all) / 2))                              # mean of all nSim + 1 values
  }

  # outlier flags of each column of x against the other columns; ties: PIT randomizes, traditional (non-integer) has no outliers
  flags = function(x, pit){
    n = nrow(x); k = ncol(x)
    side = function(x){
      ext = x[cbind(1:n, max.col(x, "first"))]
      isExt = x == ext
      t = rowSums(isExt)
      if(pit) isExt & matrix(runif(n * k), n) < 1 / t else isExt & t == 1
    }
    side(x) | side(-x)
  }
  outliers = function(y, sim, nBoot, pit){
    n = length(y); N = ncol(sim); i = 1:nBoot
    all = flags(cbind(y, sim), pit)
    obs = sum(all[, 1])
    loo = colSums(flags(sim, pit))[i]
    p0 = 2 / (N + 1)
    list(
      master   = pValues(loo * N / (N + 1), obs), # against the other nSim - 1 simulations, rescaled
      noScale  = pValues(loo, obs),               # not rescaled
      withObs  = pValues(colSums(all[, -1])[i], obs), # against the other nSim - 1 simulations and the observed data
      binomial = {b = binom.test(obs, n, p0)$p.value; c(two = b, greater = NA, less = NA, two_old = b)})
  }
  # rejection rates over replicates (list of lists of p-values)
  rates = function(reps) do.call(rbind, lapply(names(reps[[1]]), function(o){
    p = sapply(reps, `[[`, o); data.frame(option = o, t(round(100 * rowMeans(p < 0.05), 1)))}))
}
helpers2 = body(helpers) # evaluated in the global environment of each worker

#### settings ####

r = list(
  bern.01 = list(function(n) rbinom(n, 1, .01), .01), bern.02 = list(function(n) rbinom(n, 1, .02), .02),
  bern.05 = list(function(n) rbinom(n, 1, .05), .05), bern.1 = list(function(n) rbinom(n, 1, .1), .1),
  bern.5 = list(function(n) rbinom(n, 1, .5), .5), bern.99 = list(function(n) rbinom(n, 1, .99), .99),
  pois.02 = list(function(n) rpois(n, .02), .02), pois1 = list(function(n) rpois(n, 1), 1), pois5 = list(function(n) rpois(n, 5), 5),
  binom10_.005 = list(function(n) rbinom(n, 10, .005), .05), normal = list(function(n) rnorm(n), 0),
  half = list(function(n) rpois(n, 3) / 2, 1.5),
  # deviations from the model
  pois1_over = list(function(n) rpois(n, exp(rnorm(n, -.5^2 / 2, .5))), 1), pois1_under = list(function(n) rbinom(n, 3, 1 / 3), 1),
  pois.05_over = list(function(n) rnbinom(n, mu = .05, size = .05), .05), pois.05 = list(function(n) rpois(n, .05), .05),
  normal_over = list(function(n) rnorm(n, sd = 1.15), 0), normal_under = list(function(n) rnorm(n, sd = .85), 0),
  normal_wide = list(function(n) rnorm(n, sd = 1.5), 0), normal_narrow = list(function(n) rnorm(n, sd = .7), 0),
  normal_out = list(function(n) rnorm(n) + c(rep(6, 3), rep(0, n - 3)), 0),
  half_out = list(function(n) rpois(n, 3) / 2 + c(rep(6, 3), rep(0, n - 3)), 1.5))

set = function(sim, obs = sim, n, nSim, f = "true", nBoot = NA, pit = TRUE) data.frame(sim, obs, n, nSim, f, nBoot, pit)
disp = rbind(
  do.call(rbind, lapply(names(r)[1:11], function(x) set(x, n = 100, nSim = 250))),
  do.call(rbind, lapply(c("bern.01", "bern.1", "pois1", "normal"), function(x) rbind(set(x, n = 20, nSim = 250), set(x, n = 1000, nSim = 250),
    set(x, n = 100, nSim = 50), set(x, n = 100, nSim = 1000), set(x, n = 100, nSim = 250, f = "omitted")))),
  set("normal", n = 5000, nSim = 100), set("normal", n = 5000, nSim = 100, f = "omitted"),
  set("pois1", "pois1_over", 100, 250), set("pois1", "pois1_under", 100, 250), set("pois.05", "pois.05_over", 200, 250),
  set("normal", "normal_over", 100, 250), set("normal", "normal_under", 100, 250))
outl = rbind(
  do.call(rbind, lapply(c("normal", "pois1", "bern.1"), function(x) rbind(set(x, n = 20, nSim = 250, nBoot = 100), set(x, n = 100, nSim = 250, nBoot = 100),
    set(x, n = 500, nSim = 250, nBoot = 100), set(x, n = 500, nSim = 50, nBoot = 50), set(x, n = 5000, nSim = 50, nBoot = 50)))),
  set("normal", n = 100, nSim = 1000, nBoot = 1000), set("normal", n = 500, nSim = 1000, nBoot = 1000),
  set("half", n = 50, nSim = 250, nBoot = 100, pit = FALSE), set("half", n = 200, nSim = 250, nBoot = 100, pit = FALSE), set("half", n = 500, nSim = 50, nBoot = 50, pit = FALSE),
  set("half", n = 200, nSim = 1000, nBoot = 1000, pit = FALSE),
  set("normal", "normal_wide", 100, 250, nBoot = 100), set("normal", "normal_wide", 500, 250, nBoot = 100), set("normal", "normal_narrow", 5000, 250, nBoot = 100),
  set("normal", "normal_out", 100, 250, nBoot = 100), set("half", "half_out", 100, 250, nBoot = 100, pit = FALSE))

run = function(cl, settings, nRep, type){
  tasks = expand.grid(rep = 1:nRep, s = seq_len(nrow(settings)))
  reps = parLapplyLB(cl, seq_len(nrow(tasks)), function(k, tasks, settings, type){
    s = settings[tasks$s[k], ]
    set.seed(10000 * tasks$s[k] + tasks$rep[k])
    y = r[[s$obs]][[1]](s$n); sim = matrix(r[[s$sim]][[1]](s$n * s$nSim), s$n)
    if(type == "outliers") return(outliers(y, sim, s$nBoot, s$pit))
    f = if(s$f == "true") rep(r[[s$sim]][[2]], s$n) else rowMeans(sim)
    dispersion(y, sim, f)
  }, tasks = tasks, settings = settings, type = type, chunk.size = 50)
  do.call(rbind, lapply(seq_len(nrow(settings)), function(i) cbind(settings[i, ], nRep = nRep, rates(reps[tasks$s == i]), row.names = NULL)))
}

# fitted models: simulateResiduals() objects, same statistics
fittedModels = function(k, model, simulateREs){
  library(DHARMa); library(lme4)
  set.seed(k)
  n = 200; x = runif(n, -1, 1); g = factor(rep(1:100, 2)); g20 = factor(rep(1:20, 10)); u = rnorm(100)
  d = data.frame(x, g, g20)
  d$y = switch(model,
    glmPois = rpois(n, exp(x)), glmPoisRare = rpois(n, exp(-3 + x)), glmBernRare = rbinom(n, 1, plogis(-4 + x)), lm = rnorm(n, x),
    glmPoisOver = rpois(n, exp(x + rnorm(n, sd = .5))),
    glmerPois = rpois(n, exp(x + u[g] * .7)), glmerPois20 = rpois(n, exp(x + u[g20] * .7)), glmerPois20Over = rpois(n, exp(x + u[g20] * .7 + rnorm(n, sd = .5))),
    glmerBern20 = rbinom(n, 1, plogis(-2 + x + u[g20])))
  m = try(suppressWarnings(suppressMessages(switch(sub("20Over|Over|20|Rare", "", model),
    glmPois = glm(y ~ x, poisson, d), glmBern = glm(y ~ x, binomial, d), lm = lm(y ~ x, d),
    glmerPois = if(grepl("20", model)) glmer(y ~ x + (1 | g20), d, poisson) else glmer(y ~ x + (1 | g), d, poisson),
    glmerBern = glmer(y ~ x + (1 | g20), d, binomial)))), silent = TRUE)
  if(inherits(m, "try-error")) return(NULL)
  s = suppressWarnings(suppressMessages(simulateResiduals(m, simulateREs = simulateREs, seed = k)))
  dispersion(s$observedResponse, s$simulatedResponse, s$fittedPredictedResponse)
}
fits = rbind(expand.grid(model = c("lm", "glmPois", "glmPoisRare", "glmBernRare", "glmPoisOver"), simulateREs = "conditional"),
  expand.grid(model = c("glmerPois", "glmerPois20", "glmerPois20Over", "glmerBern20"), simulateREs = c("conditional", "unconditional")))

#### installed package: rejection rates (%, p < 0.05) ####

packageRates = function(cl){
  clusterEvalQ(cl, suppressMessages(library(DHARMa)))
  rate = function(f, nRep, ...) round(100 * mean(parSapplyLB(cl, 1:nRep, function(k, f, ...) suppressWarnings(suppressMessages(f(k, ...))), f = f, ...) < 0.05), 1)
  # predictor and data simulated after the seed that DHARMa uses; correlation test of residuals and predictor
  seed = function(k, x, grouped){
    set.seed(k); n = 100; pred = runif(n); m = if(grouped) 3 * n else n; nSim = if(grouped) 20 else 100
    y = r[[x]][[1]](m); sim = matrix(r[[x]][[1]](m * nSim), m)
    d = createDHARMa(sim, y, rep(1, m), integerResponse = TRUE, seed = k)
    if(grouped) d = recalculateResiduals(d, group = rep(1:n, 3), seed = k)
    cor.test(residuals(d), pred)$p.value
  }
  test = function(k, x, n, type){
    set.seed(k)
    d = createDHARMa(matrix(r[[x]][[1]](n * 250), n), r[[x]][[1]](n), rep(r[[x]][[2]], n), seed = FALSE)
    if(type == "dispersion") testDispersion(d, plot = FALSE)$p.value else testOutliers(d, type = "bootstrap", plot = FALSE)$p.value
  }
  for(x in c("pois1", "bern.5", "pois5")) cat("seed", x, ": createDHARMa", rate(seed, 1000, x, FALSE), " recalculateResiduals", rate(seed, 1000, x, TRUE), "\n")
  for(x in c("bern.01", "bern.02", "bern.1")) cat("testDispersion", x, "n = 100:", rate(test, 1000, x, 100, "dispersion"), "\n")
  for(n in c(20, 100)) cat("testOutliers bootstrap, normal, n =", n, ":", rate(test, 1000, "normal", n, "outliers"), "\n")
}

#### run ####

t0 = Sys.time()
eval(helpers2)
cl = makeCluster(cores)
invisible(clusterCall(cl, function(p) .libPaths(p), .libPaths()))
clusterExport(cl, c("helpers2", "r"))
invisible(clusterEvalQ(cl, eval(helpers2, globalenv())))
if("package" %in% commandArgs(TRUE)){packageRates(cl); stopCluster(cl); quit()}

a = run(cl, disp, 2000, "dispersion"); write.csv(a, paste0(out, "_dispersion.csv"), row.names = FALSE); print(a[, -(6:7)], row.names = FALSE)
b = run(cl, outl, 1000, "outliers"); write.csv(b, paste0(out, "_outliers.csv"), row.names = FALSE); print(b[, -5], row.names = FALSE)
f = do.call(rbind, lapply(seq_len(nrow(fits)), function(i){
  reps = Filter(Negate(is.null), parLapplyLB(cl, 1:400, fittedModels, model = as.character(fits$model[i]), simulateREs = as.character(fits$simulateREs[i]), chunk.size = 10))
  cbind(fits[i, ], nRep = length(reps), rates(reps), row.names = NULL)}))
write.csv(f, paste0(out, "_fitted.csv"), row.names = FALSE); print(f, row.names = FALSE)
stopCluster(cl)

# check of the vectorised copies against the installed package: difference to the closest option (0 = identical)
suppressMessages(library(DHARMa)); set.seed(1)
d = lapply(1:20, function(i){
  y = rnorm(50); sim = matrix(rnorm(50 * 100), 50); s = createDHARMa(sim, y, rep(0, 50), seed = FALSE)
  c(testDispersion(s, plot = FALSE)$p.value, testOutliers(s, type = "bootstrap", plot = FALSE)$p.value,
    sapply(dispersion(y, sim, 0), `[`, c("two", "two_old")), sapply(outliers(y, sim, 100, TRUE)[1:3], `[`, c("two", "two_old")))})
d = do.call(rbind, d)
nm = function(x) paste(rep(x, each = 2), c("two", "two_old"))
cat("check: largest difference to testDispersion() of", as.character(packageVersion("DHARMa")), "\n")
print(setNames(apply(abs(d[, 3:10] - d[, 1]), 2, max), nm(c("fittedOnly", "master", "others", "allValues"))))
cat("... to testOutliers(type = 'bootstrap')\n")
print(setNames(apply(abs(d[, 11:16] - d[, 2]), 2, max), nm(c("master", "noScale", "withObs"))))
print(Sys.time() - t0); print(sessionInfo()$R.version$version.string)
