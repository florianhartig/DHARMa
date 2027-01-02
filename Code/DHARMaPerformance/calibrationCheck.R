# Calibration check: compares how often correct and misspecified models are flagged, and mean statistics, between versions of the package
#
# Run it after changes of tests, simulations or the calculation of residuals, and before a release (see MAINTAINING.md and
# Code/DHARMaCRAN/Checklist.md), from the main folder of the repository and after git fetch:
#   Rscript Code/DHARMaPerformance/calibrationCheck.R [versions] [data sets] [workers] [output folder] [tests] [settings]
#   versions: at least two, separated by commas: cran, a git reference (e.g. origin/master) or . for the working copy;
#     default cran,origin/master,. ; the last one is compared with the others, on the same data sets and fits
#   data sets per setting: default 1000; slow settings and tests use at most 100 to 500 (maxData, maxDataTest), except with [settings];
#     runs with a few data sets only test whether the script works
#   workers: default 4; output folder: default Code/DHARMaPerformance
#   tests: all (default) or dispersion (only testDispersion(), much faster)
#   settings: regular expression for the names of the settings, e.g. "b0=-3" or "\\[noise\\]"; default all. Use another output folder,
#     otherwise the results of the full run are overwritten
# Run time: 46 core hours for two versions and 1000 data sets on a Mac M5 Pro (4 hours with 11 workers), several times longer on slower computers.
# 200 data sets need 80 % of this time because of the slow tests; 200 data sets only for testDispersion() and three versions need 8 core hours.
# Needs git, lme4, glmmTMB, mgcv, mgcViz, spaMM, GLMMadaptive, phylolm, ape, mmrm and the packages in Imports of all compared versions (0.5.1 also needs gap).
#
# Output (ignored by git): calibrationCheck.csv with one row per setting, test and direction, calibrationCheck.pdf with a heat map
# of all rates, calibrationCheck.rds with the raw results, and printed overviews of the settings in which correct models are flagged too often per
# test and of the power per problem and test. In addition, it prints lists of the settings in which the last version
#   - flags correct models more often than another version (and above the nominal level) or has less power, by more than 3 standard
#     errors of the paired difference and more than 2 percentage points; the slow tests (maxDataTest:
#     200 or 100 data sets) only show changes of at least about 4.5 or 9 points
#   - has a mean ratio (dispersion, zeros) further from 1 in a correct model, by more than 3 standard errors and 0.02
#   - flags correct models more often than the nominal level in other settings (by more than 3 standard errors and 2 points)
#   - has more missing results than another version
# Significant results in the wrong direction (e.g. underdispersion because of a missing predictor) are listed with the correct models
# (column noPower in the csv file).
#
# Interpretation: the models are fitted, so that a flagged correct model is not necessarily a false positive (see
# STATISTICAL_PRINCIPLES.md). It is an error of the test only if it also occurs with the true values of all parameters, including
# the random effects (to be checked separately; for the exception with unconditional simulations, see principle 2 there). Otherwise,
# the cause is the fitted model: either its estimates deviate from the true values, e.g. shrunk random effects (a real deviation,
# so a higher rate is no disadvantage), or the fitted model is simulated or processed incorrectly (an error).
#
# Settings: correct and misspecified models of stats, MASS, lme4, glmmTMB, mgcv, spaMM, GLMMadaptive, phylolm and mmrm, and
# createDHARMa(); not a complete grid, but chosen to include extreme cases. Some correct models are flagged in all versions,
# mainly mixed models with many groups, because the fitted random effects are shrunk, and spatial fields fitted without residual
# variance. With rotation = "fitted" (not in 0.5.1), correct Poisson models with AR1 or compound symmetry structure are flagged, too.
#
# Not covered: brms, INLA, phyloglm, missing values, weights other than numbers of trials; with more than 100 observations
# testPhylogeneticAutocorrelation, 500 testSpatialAutocorrelation, testOutliers with type = "bootstrap" and method = "traditional",
# 1500 testDispersion with type = "partialRefit", 2000 testQuantiles with a predictor.
# Please add new tests, options and model classes to this script.

args = commandArgs(TRUE)
arg = function(i, default) if(length(args) >= i) args[i] else default
versions = strsplit(arg(1, "cran,origin/master,."), ",")[[1]]
nData = as.integer(arg(2, 1000))
workers = as.integer(arg(3, 4))
outDir = arg(4, "Code/DHARMaPerformance")
tests = arg(5, "all")
pattern = arg(6, "")
if(!tests %in% c("all", "dispersion")) stop("tests must be all or dispersion")
if(length(versions) < 2) stop("at least two versions are needed")
dir.create(outDir, showWarnings = FALSE, recursive = TRUE)

# ---- versions: each is installed under its own name (DHARMa1, DHARMa2, ...), so that all can be loaded in one R process ----

installVersion = function(i, lib){
  dir = tempfile("source"); dir.create(dir)
  if(versions[i] == "cran") untar(download.packages("DHARMa", dir, repos = "https://cloud.r-project.org", type = "source", quiet = TRUE)[1, 2], exdir = dir)
  else if(versions[i] == ".") file.copy("DHARMa", dir, recursive = TRUE)
  else {
    tar = file.path(dir, "source.tar")
    if(system2("git", c("archive", "-o", shQuote(tar), versions[i], "DHARMa")) != 0) stop("git reference not found: ", versions[i])
    untar(tar, exdir = dir)
  }
  pkg = file.path(dir, "DHARMa"); name = paste0("DHARMa", i)
  unlink(file.path(pkg, c("vignettes", "tests", "build")), recursive = TRUE)
  for(f in c(file.path(pkg, "DESCRIPTION"), list.files(file.path(pkg, "R"), "[.]R$", full.names = TRUE))){
    text = readLines(f, warn = FALSE, encoding = "UTF-8")
    text = sub("^Package: DHARMa$", paste("Package:", name), text)
    text = gsub("packageVersion\\((['\"])DHARMa\\1\\)", paste0("packageVersion(\"", name, "\")"), text)
    writeLines(text, f, useBytes = TRUE)
  }
  install.packages(pkg, lib = lib, repos = NULL, type = "source", INSTALL_opts = c("--no-docs", "--no-test-load"), quiet = TRUE)
  if(!dir.exists(file.path(lib, name))) stop("installation failed: ", versions[i])
}
lib = tempfile("lib"); dir.create(lib)
for(i in seq_along(versions)) installVersion(i, lib)

# ---- settings: G groups with m observations each, random intercepts with SD sd, slope of x = 1, intercept b0 ----

# maxData: largest number of data sets for slow settings; package: "" = chosen in fitModel() (stats, MASS, lme4, glmmTMB or mgcv)
setting = function(family, G, m, wrong = "none", type = "glmm", b0 = 0, sd = 1, simulateREs = "conditional", package = "", maxData = Inf)
  expand.grid(type = type, family = family, G = G, m = m, wrong = wrong, b0 = b0, sd = sd, simulateREs = simulateREs, package = package, maxData = maxData, stringsAsFactors = FALSE)
main = c("gaussian", "poisson", "binary", "binomial10")
counts = c("poisson", "binomial10")
settings = rbind(
  # --- correct models: grid of families and group sizes
  setting(main, c(20, 100, 300), c(3, 10)),
  setting(c("nbinom2", "Gamma", "beta"), c(20, 300), 3),
  setting(c("nbinom2", "Gamma", "beta"), 100, 10),
  # few or many groups, few or many observations per group, observation-level random effects
  setting(main, 5, c(10, 100)),
  setting(main, 300, 2),
  setting(main, 1000, c(2, 5), maxData = 500),
  setting(main, 2000, 3, maxData = 200),
  setting(counts, c(50, 300), 1),
  # rare events and high counts
  setting(c("poisson", "binary"), c(20, 100, 300), 5, b0 = -3),
  setting("poisson", 300, 5, b0 = -5),
  setting(c("nbinom2", "binomial10"), c(100, 300), 5, b0 = -3),
  setting("poisson", c(20, 100), 5, b0 = 4),
  # random effects: no, small and large variance; unequal group sizes, crossed and nested groups, random slopes
  setting(main, 100, 5, sd = c(0, 3)),
  setting(c("gaussian", counts), 100, 5, type = c("unbalanced", "crossed", "nested")),
  setting(main, 100, 5, type = "slope"),
  # unconditional simulations
  setting(main, 100, 5, simulateREs = "unconditional"),
  setting("poisson", 300, 5, b0 = -3, simulateREs = "unconditional"),
  # further families: zero-inflated, overdispersed, different numbers of trials, offset
  setting(c("zip", "zinb"), c(20, 100, 300), 5),
  setting(c("zip", "zinb"), 100, 5, type = "glm"),
  setting(c("nbinom1", "nbinom2strong", "betabinomial", "tweedie", "binomialMixed"), c(20, 100), 5),
  setting("poisson", 100, 5, type = "offset"),
  setting(c("t", "lognormal", "genpois"), 100, 5),
  # other structures: many predictors, factor interaction, group-level predictor, observation-level and group effects, uncorrelated slopes
  setting(main, 20, 5, type = "manyPredictors"),
  setting(main, 100, 5, type = c("interaction", "groupPredictor")),
  setting(counts, 100, 5, type = c("groupAndObservation", "uncorrelatedSlope")),
  # variance or zero inflation depends on x, hurdle model, other links, log-transformed response, MASS::glm.nb
  setting(c("gaussian", "nbinom2"), 100, 5, type = "dispersionModel"),
  setting(c("zip", "hurdle"), 100, 5, type = "zeroModel"),
  setting("zip", 100, 5, type = "zeroGroups"),
  setting("binary", 100, 5, type = c("cloglog", "probit")),
  setting("binomial10", 100, 5, type = "cloglog"),
  setting("gaussian", 100, 5, type = "logResponse"),
  setting("nbinom2", 100, 5, type = "glm.nb"),
  # models without random effects, from 10 to 2000 observations
  setting(main, c(2, 20, 400), 5, type = "glm"),
  setting(c("Gamma", "beta", "nbinom2", "binomialMixed"), c(4, 100), 5, type = "glm"),
  setting(c("poisson", "binary"), c(20, 100), 5, type = "glm", b0 = -3),
  # gam, refits, createDHARMa() with exact posterior draws and with data simulated with the same seed
  setting(c("poisson", "binary", "binomial49"), 100, 5, type = "gam"),
  setting(c("poisson", "binary"), 50, 5, type = "gamRE"),
  setting(c("gaussian", "poisson", "nbinom2"), 100, 5, type = c("gamBy", "gamTensor")),
  setting(c("gaussian", "poisson"), 20, 10, type = "gamFactorSmooth"),
  setting(counts, 20, 5, type = "refit"),
  setting("poisson", 20, 5, type = "refitGlmm", maxData = 200),
  setting(c("gaussian", "poisson", "binary"), 100, 5, type = "posterior", maxData = 300),
  setting(c("poisson", "binary"), 20, 5, type = "sameSeed"),
  # covariance structures, with rotated residuals: AR1, compound symmetry and unstructured (with different variances), spatial, phylogenetic
  setting(c("gaussian", "poisson"), 20, 10, type = "ar1", simulateREs = "unconditional", maxData = 300),
  setting("poisson", 20, 10, type = "ar1", simulateREs = "unconditional", b0 = -1, maxData = 300), # many equal counts
  setting("poisson", 2, 100, type = "ar1", simulateREs = "unconditional", sd = 0.3, maxData = 300),
  setting(c("gaussian", "poisson"), 50, 4, type = "cs", simulateREs = "unconditional", maxData = 300),
  setting("gaussian", 50, 4, type = "us", simulateREs = "unconditional", maxData = 300),
  setting(c("gaussian", "poisson"), 20, 5, type = "exp", simulateREs = "unconditional", maxData = 200),
  setting("gaussian", 50, 4, type = c("ar1", "cs", "us"), package = "mmrm", maxData = 300),
  setting("gaussian", 40, 5, type = "bamAR1", maxData = 300),
  setting("gaussian", 20, 5, type = "phylo", package = "phylolm", maxData = 300),
  # covariance structures without rotation: reduced rank, spatial random field
  setting("poisson", 100, 5, type = "rr", maxData = 300),
  setting(c("gaussian", "poisson"), 40, 5, type = "spatialField", package = "spaMM", maxData = 100),
  # other packages
  setting(counts, 50, 5, package = "spaMM", maxData = 300),
  setting(c("poisson", "binary"), 50, 5, package = "GLMMadaptive", maxData = 300),

  # --- misspecified models: overdispersion (observation-level noise, negative binomial data) and underdispersion
  setting(c(counts, "nbinom2"), c(20, 100), 5, wrong = "noise"),
  setting(counts, c(5, 300), c(3, 20), wrong = "noise")[1:6, ], # without 300 x 20
  setting("poisson", c(20, 100, 300), 5, wrong = "noise", b0 = -3),
  setting(counts, c(4, 20, 100), 5, wrong = "noise", type = "glm"),
  setting("poisson", c(20, 100), 5, wrong = "nbinomData", type = c("glm", "glmm")),
  setting(counts, c(20, 100), 5, wrong = "underdispersion", type = c("glm", "glmm")),
  # zero inflation, also with rare events, high counts, and in negative binomial models
  setting("poisson", c(20, 100), 5, wrong = c("zeros10", "zeros25"), type = c("glm", "glmm")),
  setting("poisson", 100, 5, wrong = "zeros25", b0 = c(-3, 2)),
  setting(c("nbinom2", "binomial10"), c(20, 100), 5, wrong = "zeros25"),
  # wrong mean: missing x^2, wrong link
  setting(main, c(20, 100), 5, wrong = "quadratic", type = c("glm", "glmm")),
  setting(c("nbinom2", "Gamma", "beta"), 100, 5, wrong = "quadratic"),
  setting(c("binary", "binomial10"), 100, 5, wrong = "link", type = "glm"),
  # wrong distribution: heavy tails, single outliers, variance depends on x, Gamma data in a Gaussian model
  setting("gaussian", c(20, 100), 5, wrong = c("heavyTails", "outliers", "variance", "gammaData"), type = c("glm", "glmm")),
  setting("poisson", c(20, 100), 5, wrong = "outliers"),
  # wrong random effects: missing, missing random slope, skewed or bimodal distribution
  setting(counts, c(20, 100), 5, wrong = "noRE", type = "glm"),
  setting(c("gaussian", "poisson"), 100, 5, wrong = "noSlope"),
  setting(c("gaussian", "poisson", "binary"), 100, 5, wrong = c("skewedRE", "bimodalRE")),
  # temporal, spatial and phylogenetic autocorrelation
  setting(main, c(20, 60), 5, wrong = c("temporal", "spatial"), type = "glm"),
  setting(c("gaussian", "poisson"), c(20, 60), 5, wrong = c("temporal", "spatial")),
  setting(main, 20, 5, wrong = "phylo", type = "glm"))
settings$rotation = settings$type %in% c("ar1", "cs", "us", "exp", "bamAR1", "phylo")
settings$nSim = ifelse(settings$type %in% c("refit", "refitGlmm"), 100, 250)
label = with(settings, paste0(package, ifelse(package == "", "", " "), type, " ", family, " ", G, "x", m, ifelse(b0 == 0, "", paste0(" b0=", b0)), ifelse(sd == 1, "", paste0(" sd=", sd)),
  ifelse(simulateREs == "conditional", "", " uncond."), ifelse(wrong == "none", "", paste0(" [", wrong, "]"))))
stopifnot(!anyDuplicated(label))
selected = grep(pattern, label)
if(!length(selected)) stop("no setting matches: ", pattern)

# ---- one data set: simulate, fit once, apply all versions ----

# random intercepts drawn from their exact posterior (all other parameters known), one row per group, one column per simulation
drawPosterior = function(y, x, group, s) t(sapply(seq_len(s$G), function(k){
  b = seq(-5, 5, 0.02)
  i = which(group == k)
  eta = outer(s$b0 + x[i], b, "+")
  logLik = switch(s$family, gaussian = dnorm(y[i], eta, log = TRUE), poisson = dpois(y[i], exp(eta), log = TRUE), binary = dbinom(y[i], 1, plogis(eta), log = TRUE))
  logPost = dnorm(b, log = TRUE) + colSums(matrix(logLik, length(i)))
  sample(b, s$nSim, replace = TRUE, prob = exp(logPost - max(logPost)))
}))

# generalised Poisson distribution with variance phi * mu, as in glmmTMB
rgenpois = function(n, mu, phi) sapply(mu, function(m){
  y = 0:(20 + ceiling(30 * m))
  theta = m / sqrt(phi); lambda = 1 - 1 / sqrt(phi)
  logP = log(theta) + (y - 1) * log(theta + lambda * y) - theta - lambda * y - lfactorial(y)
  sample(y, 1, prob = exp(logP))
})

spatialField = function(d) drop(rnorm(nrow(d)) %*% chol(exp(-as.matrix(dist(d[c("longitude", "latitude")])) / 0.2)))

simulateData = function(s, seed){
  set.seed(seed)
  n = s$G * s$m
  sorted = s$type %in% c("ar1", "cs", "us") || s$package == "GLMMadaptive" # time series and blocks in order; GLMMadaptive sorts the residuals by group
  d = data.frame(group = factor(if(sorted) rep(seq_len(s$G), each = s$m) else rep(seq_len(s$G), s$m)),
    time = factor(if(sorted) rep(seq_len(s$m), s$G) else rep(seq_len(s$m), each = s$G)), x = runif(n, -1, 1), longitude = runif(n), latitude = runif(n))
  if(s$type == "unbalanced") d$group = factor(sample(s$G, n, replace = TRUE, prob = rlnorm(s$G)))
  d$position = glmmTMB::numFactor(d$longitude, d$latitude)
  d$all = factor(rep(1, n))
  d$group2 = factor(sample(20, n, replace = TRUE))
  d$subgroup = factor(ifelse(as.integer(d$time) <= s$m / 2, 1, 2))
  if(s$type == "groupPredictor") d$x = runif(s$G, -1, 1)[d$group]
  d$treatment = factor(sample(c("a", "b", "c"), n, replace = TRUE))
  d$z = runif(n, -1, 1)
  d$observation = factor(seq_len(n))
  if(s$type == "manyPredictors") d$Z = matrix(rnorm(15 * n), n)
  d$logExposure = if(s$type == "offset") rnorm(n) else 0
  tree = if(n <= 100) ape::rtree(n) # for the phylo settings and testPhylogeneticAutocorrelation

  eta = s$b0 + d$x + d$logExposure
  treatmentEffect = c(a = 0, b = 1, c = -1)[as.character(d$treatment)]
  if(s$type %in% c("interaction", "gamBy")) eta = eta + treatmentEffect * (0.5 + d$x)
  if(s$type == "gamTensor") eta = eta + d$x * d$z
  hasGroups = s$type %in% c("glmm", "slope", "uncorrelatedSlope", "crossed", "nested", "unbalanced", "groupPredictor", "groupAndObservation", "interaction", "dispersionModel", "zeroModel", "zeroGroups", "gamRE", "gamFactorSmooth", "refitGlmm", "posterior") || s$wrong == "noRE"
  if(hasGroups) eta = eta + s$sd * switch(s$wrong, skewedRE = rexp(s$G) - 1, bimodalRE = sample(c(-0.95, 0.95), s$G, replace = TRUE) + rnorm(s$G, sd = 0.3), rnorm(s$G))[as.integer(as.character(d$group))]
  if(s$type == "groupAndObservation") eta = eta + rnorm(n, sd = 0.5)
  if(s$type %in% c("slope", "uncorrelatedSlope", "gamFactorSmooth")) eta = eta + rnorm(s$G, sd = 0.5)[d$group] * d$x
  if(s$type == "crossed") eta = eta + rnorm(20)[d$group2]
  if(s$type == "nested") eta = eta + rnorm(2 * s$G)[interaction(d$group, d$subgroup)]
  if(s$type == "ar1") for(k in seq_len(s$G)){ i = which(d$group == k); eta[i] = eta[i] + s$sd * arima.sim(list(ar = 0.7), s$m, sd = sqrt(1 - 0.7^2)) }
  if(s$type %in% c("cs", "us")) eta = eta + (rnorm(s$G, sd = sqrt(0.5))[d$group] + rnorm(n, sd = sqrt(0.5))) * c(0.7, 0.9, 1.1, 1.3)[d$time]
  if(s$type == "rr") eta = eta + rnorm(s$G)[d$group] * c(1, 0.5, -0.5, 1, -1)[d$time]
  if(s$type == "phylo") rownames(d) = tree$tip.label
  if(s$type == "phylo" || s$wrong == "phylo") eta = eta + ape::rTraitCont(tree, sigma = 0.5)[tree$tip.label]
  eta = eta + switch(s$wrong, noise = rnorm(n, sd = 0.5), quadratic = 2 * d$x^2, noSlope = rnorm(s$G)[d$group] * d$x, temporal = as.numeric(arima.sim(list(ar = 0.4), n)),
    spatial = spatialField(d), 0)
  if(s$type %in% c("spatialField", "exp")) eta = eta + spatialField(d)

  d$trials = switch(s$family, binomial10 = 10, betabinomial = 10, binomial49 = 49, binomialMixed = sample(30, n, replace = TRUE), 1)
  u = if(s$wrong == "underdispersion") runif(n, 0.2, 0.8) else runif(n) # quantiles between 0.2 and 0.8 give underdispersion
  mu = exp(eta)
  p = if(s$wrong == "link" || s$type == "cloglog") 1 - exp(-mu) else if(s$type == "probit") pnorm(eta) else plogis(eta)
  if(s$family == "betabinomial") p = rbeta(n, 5 * p, 5 * (1 - p))
  noise = switch(s$wrong, heavyTails = rt(n, 3), variance = qnorm(u) * exp(d$x), gammaData = qgamma(u, 2, 2 / mu) - eta, qnorm(u))
  if(s$type == "ar1") noise = if(s$package == "mmrm") 0 else noise / 2
  if(s$type %in% c("phylo", "cs", "us")) noise = 0
  if(s$type == "bamAR1") noise = as.numeric(arima.sim(list(ar = 0.7), n))
  if(s$type == "dispersionModel") noise = noise * exp(d$x / 2)
  size = if(s$type == "dispersionModel") 2 * exp(d$x) else 2
  zeroProbability = if(s$type == "zeroModel") plogis(-1 + d$x) else if(s$type == "zeroGroups") plogis(-1 + rnorm(s$G))[d$group] else 0.25
  d$y = switch(s$family, gaussian = eta + noise, poisson = if(s$wrong == "nbinomData") qnbinom(u, mu = mu, size = 2) else qpois(u, mu),
    nbinom1 = qnbinom(u, mu = mu, size = mu / 2), nbinom2 = qnbinom(u, mu = mu, size = size), nbinom2strong = qnbinom(u, mu = mu, size = 0.5),
    zip = qpois(u, mu) * rbinom(n, 1, 1 - zeroProbability), hurdle = qpois(exp(-mu) + u * (1 - exp(-mu)), mu) * rbinom(n, 1, 1 - zeroProbability),
    t = eta + rt(n, 4), lognormal = rlnorm(n, eta - log(1 + 1 / mu^2) / 2, sqrt(log(1 + 1 / mu^2))), genpois = rgenpois(n, mu, 2), zinb = qnbinom(u, mu = mu, size = 2) * rbinom(n, 1, 1 - zeroProbability),
    tweedie = rgamma(n, rpois(n, sqrt(mu)), scale = sqrt(mu)), # variance 2 * mu^1.5
    Gamma = qgamma(u, 2, 2 / mu), beta = pmin(pmax(qbeta(u, 5 * p, 5 * (1 - p)), 1e-6), 1 - 1e-6), qbinom(u, d$trials, p))
  if(s$type == "logResponse") d$y = exp(d$y)
  if(s$wrong %in% c("zeros10", "zeros25")) d$y = d$y * rbinom(n, 1, if(s$wrong == "zeros10") 0.9 else 0.75) # 10 or 25 % of the values set to zero
  if(s$wrong == "outliers"){ i = sample(n, ceiling(n / 50)); d$y[i] = if(s$family == "gaussian") d$y[i] + 5 else 5 * d$y[i] + 5 } # 2 % of the values
  d$failures = d$trials - d$y
  d$proportion = d$y / d$trials
  list(data = d, eta = eta, tree = tree)
}

fitModel = function(sim, s){
  response = if(s$family %in% c("binomial10", "betabinomial", "binomialMixed")) "cbind(y, failures)" else if(s$family == "binomial49") "proportion" else if(s$type == "logResponse") "log(y)" else "y"
  terms = switch(s$type, gam = "s(x)", gamRE = "x + s(group, bs = 're')", slope = "x + (x | group)", crossed = "x + (1 | group) + (1 | group2)", nested = "x + (1 | group / subgroup)",
    uncorrelatedSlope = "x + (x || group)", interaction = "x * treatment + (1 | group)", manyPredictors = "x + Z", groupAndObservation = "x + (1 | group) + (1 | observation)",
    gamBy = "treatment + s(x, by = treatment)", gamTensor = "te(x, z)", gamFactorSmooth = "x + s(x, group, bs = 'fs', k = 5)", spatialField = "x + Matern(1 | longitude + latitude)",
    ar1 = , cs = , us = paste0("x + ", s$type, if(s$package == "mmrm") "h"[s$type == "cs"], "(time ", if(s$package != "mmrm") "+ 0 ", "| group)"), exp = "x + exp(position + 0 | all)", rr = "x + rr(time + 0 | group, d = 1)", bamAR1 = "x", offset = "x + offset(logExposure)", glm = , refit = , phylo = , cloglog = , probit = , logResponse = , glm.nb = "x", "x + (1 | group)")
  formula = as.formula(paste(response, "~", terms), globalenv())
  # data and family are global, because refits evaluate the call of the model
  modelData <<- sim$data
  modelTree <<- sim$tree
  modelFamily <<- switch(s$family, gaussian = gaussian(), poisson = poisson(), zip = poisson(), hurdle = glmmTMB::truncated_poisson(), t = glmmTMB::t_family(), lognormal = glmmTMB::lognormal(), genpois = glmmTMB::genpois(), nbinom1 = glmmTMB::nbinom1(), nbinom2 = if(startsWith(s$type, "gam")) mgcv::nb() else glmmTMB::nbinom2(), nbinom2strong = glmmTMB::nbinom2(),
    zinb = glmmTMB::nbinom2(), tweedie = glmmTMB::tweedie(), Gamma = Gamma("log"), beta = glmmTMB::beta_family(), betabinomial = glmmTMB::betabinomial(), binomial(if(s$type %in% c("cloglog", "probit")) s$type else "logit"))
  package = s$package
  if(package == "") package = if(s$type == "bamAR1") "bam" else if(startsWith(s$type, "gam")) "mgcv" else if(s$type == "glm.nb") "MASS" else
    if(s$type %in% c("ar1", "cs", "us", "exp", "rr", "dispersionModel") || !s$family %in% c("gaussian", "poisson", "binary", "binomial10", "binomialMixed", "Gamma") || s$family == "Gamma" && s$type != "glm") "glmmTMB" else
    if(grepl("|", terms, fixed = TRUE)) "lme4" else "stats"
  switch(package,
    stats = glm(formula, modelFamily, modelData),
    lme4 = if(s$family == "gaussian") lme4::lmer(formula, modelData) else lme4::glmer(formula, modelData, modelFamily),
    glmmTMB = glmmTMB::glmmTMB(formula, modelData, modelFamily, ziformula = if(s$type == "zeroModel") ~x else if(s$type == "zeroGroups") ~(1 | group) else if(s$family %in% c("zip", "zinb")) ~1 else ~0, dispformula = if(s$type == "dispersionModel") ~x else if(s$type %in% c("cs", "us") && s$family == "gaussian") ~0 else ~1),
    MASS = MASS::glm.nb(formula, modelData),
    mgcv = mgcv::gam(formula, modelFamily, modelData, weights = trials, method = "REML"),
    bam = mgcv::bam(formula, modelFamily, modelData, rho = 0.7),
    spaMM = spaMM::fitme(formula, modelData, modelFamily),
    GLMMadaptive = GLMMadaptive::mixed_model(y ~ x, ~ 1 | group, modelData, modelFamily),
    mmrm = mmrm::mmrm(formula, modelData),
    phylolm = phylolm::phylolm(y ~ x, modelData, modelTree, model = "BM"))
}

simulateKnown = function(sim, s){ # simulations for createDHARMa()
  d = sim$data; n = nrow(d); nSim = s$nSim
  eta = if(s$type == "posterior") s$b0 + d$x + drawPosterior(d$y, d$x, d$group, s)[d$group, ] else matrix(sim$eta, n, nSim)
  matrix(switch(s$family, gaussian = rnorm(n * nSim, eta), poisson = rpois(n * nSim, exp(eta)), binary = rbinom(n * nSim, 1, plogis(eta))), n)
}

statistics = c("dispersion", "p.dispersion", "partialRefit", "p.partialRefit", "p.pearson", "zeros", "p.zeros", "p.uniformity", "p.grouped", "outliers", "p.outliers", "p.outliersBootstrap",
  "p.quantiles", "p.quantilesX", "p.categorical", "p.levene", "p.temporal", "p.rotationFitted", "p.spatial", "p.phylogenetic", "p.generic", "p.traditional", "p.LRTgroup", "p.LRTquadratic")
maxDataTest = c(p.grouped = 200, p.quantiles = 200, p.quantilesX = 100, p.outliersBootstrap = 200, p.partialRefit = 100, p.traditional = 200, p.LRTgroup = 100, p.LRTquadratic = 100) # slow tests: only the first data sets
if(pattern != ""){ settings$maxData = Inf; maxDataTest[] = Inf } # all data sets for selected settings

runOne = function(job){
  s = settings[job$setting, ]
  out = matrix(NA_real_, length(versions), length(statistics), dimnames = list(versions, statistics))
  errors = character()
  quiet = function(x) suppressMessages(suppressWarnings(x))
  attempt = function(x, step) tryCatch(quiet(x), error = function(e){ errors <<- c(errors, paste0(step, ": ", conditionMessage(e))); NULL })
  start = proc.time()[["elapsed"]]
  known = s$type %in% c("posterior", "sameSeed")
  seed = 1e5 * job$setting + job$data
  sim = simulateData(s, seed)
  d = sim$data
  n = nrow(d)
  if(s$type != "sameSeed") seed = seed + 1e9 # residuals with another seed than the data
  if(known){
    simulations = simulateKnown(sim, s)
    fitted = switch(s$family, gaussian = identity, poisson = exp, plogis)(s$b0 + d$x)
  } else model = attempt(fitModel(sim, s), "fit")
  if(known || !is.null(model)) for(v in seq_along(versions)){
    D = quiet(asNamespace(paste0("DHARMa", v)))
    try1 = function(x, step) attempt(x, paste(versions[v], step))
    arguments = if(!known) list(model, n = s$nSim, refit = s$type %in% c("refit", "refitGlmm"), seed = seed, simulateREs = s$simulateREs)
    if(s$rotation) arguments$rotation = "estimated"
    res = try1(if(known) D$createDHARMa(simulations, d$y, fitted, integerResponse = s$family != "gaussian", seed = seed) else do.call(D$simulateResiduals, arguments), "residuals")
    if(is.null(res)) next
    set.seed(seed)
    # random order, except for models with temporal correlation: in the original order, the same groups are neighbours several times
    order = if(s$wrong == "temporal" || s$type %in% c("ar1", "cs", "us", "bamAR1")) seq_len(n) else sample(n)
    add = function(names, call, elements = c("statistic", "p.value")){
      p = names[length(names)]
      if(p %in% names(maxDataTest) && job$data > maxDataTest[p]) return()
      test = try1(call, p)
      if(!is.null(test)) out[v, names] <<- as.numeric(unlist(test[elements]))
    }
    add(c("dispersion", "p.dispersion"), D$testDispersion(res, plot = FALSE))
    if(!known && s$wrong %in% c("none", "noise", "nbinomData", "underdispersion")){
      if(s$type %in% c("glmm", "slope", "uncorrelatedSlope", "unbalanced", "crossed", "nested", "groupPredictor", "groupAndObservation", "interaction") && s$package %in% c("", "spaMM") && s$simulateREs == "conditional" && n <= 1500 && "partialRefit" %in% eval(formals(D$testDispersion)$type))
        add(c("partialRefit", "p.partialRefit"), D$testDispersion(D$simulateResiduals(model, n = 50, seed = seed), plot = FALSE, type = "partialRefit")) # slow, so only 50 simulations
      if(s$type %in% c("glm", "glmm") && s$package == "" && s$family %in% c("poisson", "binomial10", "nbinom2") && s$wrong != "underdispersion") add("p.pearson", D$testDispersion(res, plot = FALSE, type = "PearsonChisq", alternative = "greater"), "p.value")
    }
    if(tests == "dispersion") next
    if(!s$family %in% c("gaussian", "Gamma", "beta", "t", "lognormal")) add(c("zeros", "p.zeros"), D$testZeroInflation(res, plot = FALSE))
    add("p.uniformity", D$testUniformity(res, plot = FALSE), "p.value")
    # grouped residuals: random effect groups if simulations are unconditional or random effects are missing, otherwise random groups of 5 observations; not with the default seed 123, which gives the same random numbers in all data sets
    if(n >= 50 && !s$rotation) add("p.grouped", D$testUniformity(D$recalculateResiduals(res, group = if(s$simulateREs == "unconditional" || s$wrong == "noRE") d$group else factor((order - 1) %/% 5), seed = seed), plot = FALSE), "p.value")
    if(!known && !s$type %in% c("refit", "refitGlmm") && !s$rotation && n <= 500) add("p.traditional", D$testUniformity(D$simulateResiduals(model, seed = seed, simulateREs = s$simulateREs, method = "traditional"), plot = FALSE), "p.value")
    add(c("outliers", "p.outliers"), D$testOutliers(res, plot = FALSE, type = "binomial"), c("estimate", "p.value"))
    if(n <= 500) add("p.outliersBootstrap", D$testOutliers(res, plot = FALSE, type = "bootstrap"), "p.value")
    if(n <= 2000 || job$data <= 100 || pattern != "") add("p.quantiles", D$testQuantiles(res, plot = FALSE), "p.value")
    if(n <= 2000) add("p.quantilesX", D$testQuantiles(res, predictor = d$x, plot = FALSE), "p.value")
    categorical = try1(D$testCategorical(res, factor(d$x > 0), plot = FALSE), "testCategorical")
    if(!is.null(categorical)) out[v, c("p.categorical", "p.levene")] = c(min(categorical$uniformity$p.value.cor), c(categorical$homogeneity[["Pr(>F)"]], NA)[1]) # NA: only one category
    add("p.temporal", D$testTemporalAutocorrelation(res, time = order, plot = FALSE), "p.value")
    # rotation with the fitted instead of the estimated covariance; not in 0.5.1
    if(s$type %in% c("ar1", "cs", "us", "bamAR1") && s$family %in% c("gaussian", "poisson") && exists("getResponseCovariance", D)) add("p.rotationFitted", D$testTemporalAutocorrelation(D$simulateResiduals(model, n = s$nSim, seed = seed, simulateREs = s$simulateREs, rotation = "fitted"), time = order, plot = FALSE), "p.value")
    if(n <= 500) add("p.spatial", D$testSpatialAutocorrelation(res, d$longitude, d$latitude, plot = FALSE), "p.value")
    if(n <= 100) add("p.phylogenetic", D$testPhylogeneticAutocorrelation(res, sim$tree), "p.value")
    add("p.generic", D$testGeneric(res, summary = max, plot = FALSE), "p.value")
    # likelihood ratio tests of a glm against models with random intercepts and with x^2
    if(s$type == "glm" && n == 100 && s$b0 == 0 && s$family %in% c("gaussian", "poisson", "binary", "binomial10")){
      if(s$family != "gaussian") add("p.LRTgroup", D$simulateLRT(model, fitModel(sim, replace(s, "type", "glmm")), n = 100, seed = seed, plot = FALSE), "p.value")
      add("p.LRTquadratic", D$simulateLRT(model, update(model, . ~ . + I(x^2)), n = 100, seed = seed, plot = FALSE), "p.value")
    }
  }
  list(setting = job$setting, data = job$data, out = out, errors = errors, time = proc.time()[["elapsed"]] - start)
}

jobs = expand.grid(data = seq_len(nData), setting = selected)
jobs = jobs[jobs$data <= settings$maxData[jobs$setting], ]
set.seed(1)
jobs = jobs[sample(nrow(jobs)), ] # random order, so that all workers finish at about the same time
cl = parallel::makePSOCKcluster(workers)
parallel::clusterExport(cl, c("settings", "versions", "tests", "statistics", "maxDataTest", "lib", "simulateData", "fitModel", "drawPosterior", "rgenpois", "spatialField", "simulateKnown", "runOne"))
invisible(parallel::clusterEvalQ(cl, .libPaths(c(lib, .libPaths()))))
save = function() saveRDS(list(settings = settings, versions = versions, results = results, session = sessionInfo()), file.path(outDir, "calibrationCheck.rds"))
results = list()
for(part in split(seq_len(nrow(jobs)), ceiling(seq_len(nrow(jobs)) / nrow(jobs) * 20))){ # 20 parts, saved one after the other, so that an aborted run is not lost
  results = c(results, parallel::clusterApplyLB(cl, split(jobs[part, ], seq_along(part)), function(job) tryCatch(runOne(job), error = function(e) # keep the run if a job fails
    list(setting = job$setting, data = job$data, out = matrix(NA_real_, length(versions), length(statistics), dimnames = list(versions, statistics)), errors = paste("run:", conditionMessage(e)), time = NA))))
  save()
  message(Sys.time(), ": ", length(results), " of ", nrow(jobs), " data sets")
}
parallel::stopCluster(cl)

# ---- summary: % significant at 0.05 per setting, test and version; for tests with a direction separately for too low and too high ----

index = sapply(results, `[[`, "setting")
values = simplify2array(lapply(results, `[[`, "out")) # version x statistic x job
dataSet = sapply(results, `[[`, "data")
center = c(p.dispersion = "dispersion", p.partialRefit = "partialRefit", p.zeros = "zeros", p.outliers = "outliers")
last = length(versions)
# last version minus each other version: standard errors of the paired differences
pairedSE = function(x) sapply(seq_len(last - 1), function(v) sd(x[last, ] - x[v, ]) / sqrt(ncol(x)))
columns = function(x, name) as.data.frame(t(setNames(x, paste0(name, seq_along(versions)))))

summarise = function(k, test){
  p = matrix(values[, test, index == k], last)
  used = if(test %in% names(maxDataTest)) dataSet[index == k] <= maxDataTest[test] else TRUE
  p = p[, used, drop = FALSE]
  missing = rowSums(is.na(p))
  if(all(missing == ncol(p))) return(NULL) # test not used in this setting
  complete = colSums(is.na(p[missing < ncol(p), , drop = FALSE])) == 0 # compare the versions on the same data sets, except versions without this test or model type
  row = function(direction){
    significant = p[, complete, drop = FALSE] < 0.05
    correct = settings$wrong[k] == "none"
    noPower = correct || direction == (if(settings$wrong[k] == "underdispersion") "high" else "low")
    mean = rep(NA_real_, last)
    biased = FALSE
    if(direction != "both"){
      x = matrix(values[, center[[test]], index == k], last)[, used, drop = FALSE][, complete, drop = FALSE]
      expected = if(test == "p.outliers") 2 / (settings$nSim[k] + 1) else 1
      significant = significant & (if(direction == "low") x < expected else x > expected)
      mean = rowMeans(x)
      # at least 0.02, because with many data sets even a negligible difference exceeds 3 standard errors
      if(correct && test != "p.outliers") biased = any(abs(mean[last] - 1) - abs(mean[-last] - 1) > 0.02 & abs(mean[last] - mean[-last]) > 3 * pairedSE(x)) %in% TRUE
    }
    rate = rowMeans(significant) * 100
    level = if(direction == "both") 5 else 2.5
    change = (rate[last] - rate[-last]) * (if(noPower) 1 else -1)
    data.frame(setting = label[k], test = sub("p.", "", test, fixed = TRUE), direction = direction, columns(rate, "rate"), columns(mean, "mean"), columns(missing, "missing"), n = sum(complete),
      noPower = noPower, biased = biased, changed = any(change > pmax(300 * pairedSE(significant), 2) & (!noPower | rate[last] > level)) %in% TRUE,
      aboveLevel = (noPower & rate[last] > level + max(100 * 3 * sqrt(level / 100 * (1 - level / 100) / sum(complete)), 2)) %in% TRUE)
  }
  do.call(rbind, lapply(if(test %in% names(center)) c("low", "high") else "both", row))
}
summary = do.call(rbind, lapply(selected, function(k) do.call(rbind, lapply(grep("^p[.]", statistics, value = TRUE), function(test) summarise(k, test)))))

rateCols = paste0("rate", seq_along(versions)); meanCols = paste0("mean", seq_along(versions)); missingCols = paste0("missing", seq_along(versions))
summary[rateCols] = round(summary[rateCols], 1); summary[meanCols] = signif(summary[meanCols], 4)
write.csv(summary, file.path(outDir, "calibrationCheck.csv"), row.names = FALSE)
options(width = 200, max.print = 1e5)
cat("Versions:", paste0(seq_along(versions), " = ", versions, collapse = ", "), "; data sets per setting:", nData, "\n")
errors = unlist(lapply(results, function(r) if(length(r$errors)) paste(label[r$setting], "|", substr(r$errors, 1, 150))))
if(length(errors)){ cat("\nErrors (number of data sets):\n"); print(sort(table(errors), decreasing = TRUE)) }
printRows = function(title, rows, cols){ cat("\n", title, ":\n", sep = ""); if(any(rows)) print(summary[rows, c("setting", "test", cols)], row.names = FALSE) else cat("none\n") }
show = c("direction", rateCols, meanCols, "n")
printRows("Correct models or wrong direction: flagged more often than by another version (% significant; for the cause, see Interpretation in the header)", summary$changed & summary$noPower, show)
printRows("Misspecified models: less power than another version (% significant)", summary$changed & !summary$noPower, show)
printRows("Mean ratio of the last version further from 1 than in another version, correct models", summary$biased & summary$direction == "low", c(meanCols, "n"))
printRows("Correct models or wrong direction: other rates of the last version above the nominal level (5 %, or 2.5 % per direction)", summary$aboveLevel & !summary$changed, show)

# overview: settings in which correct models are flagged too often per test, and mean power per problem and test (of the last version)
both = aggregate(summary[c(rateCols, "n")], summary[c("test", "setting", "noPower")], sum) # both directions together
both$n = both$n / ifelse(both$test %in% c("dispersion", "partialRefit", "zeros", "outliers") & !grepl("[", both$setting, fixed = TRUE), 2, 1)
both$problem = settings$wrong[match(both$setting, label)]
correct = both[both$problem == "none", ]
if(nrow(correct)) cat("\nCorrect models: number of settings with more than 5 % significant results (by more than 3 standard errors and 2 points)\n")
if(nrow(correct)) print(t(sapply(split(correct, correct$test), function(x) c(settings = nrow(x), sapply(x[rateCols], function(rate) if(all(is.na(rate))) NA else sum(rate > 5 + pmax(300 * sqrt(0.05 * 0.95 / x$n), 2), na.rm = TRUE))))))
power = both[both$problem != "none" & !both$noPower, ]
if(nrow(power)) cat("\nMisspecified models: mean % significant per problem and test, last version (also for tests that are not meant to find the problem)\n")
if(nrow(power)) print(round(tapply(power[[rateCols[last]]], power[c("problem", "test")], mean, na.rm = TRUE)), na.print = "")

# figure: rates (%) of all settings (rows) and tests (columns, one per version), for correct and misspecified models
pdf(file.path(outDir, "calibrationCheck.pdf"), width = 20, height = 13)
par(mar = c(1, 18, 9, 1))
for(correct in c(TRUE, FALSE)){
  rows = intersect(label[(settings$wrong == "none") == correct], summary$setting)
  tests = unique(summary$test)
  for(page in split(rows, (seq_along(rows) - 1) %/% 50)){
    plot(NA, xlim = c(0, length(tests)), ylim = c(50, 0), axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
    for(i in seq_along(page)) for(j in seq_along(tests)){
      x = summary[summary$setting == page[i] & summary$test == tests[j] & summary$noPower == correct, rateCols]
      if(!nrow(x)) next
      rate = pmin(colSums(x), 100) # both directions together
      left = j - 1 + (seq_along(rate) - 1) / last * 0.95
      strength = if(correct) pmin(pmax(rate - 5, 0) / 45, 1) else rate / 100
      strength[is.na(strength)] = 0
      rect(left, i - 1, left + 0.95 / last, i, border = NA, col = if(correct) rgb(1, 1 - strength, 1 - strength) else rgb(1 - strength, 1 - strength / 2, 1))
      text(left + 0.475 / last, i - 0.5, ifelse(is.na(rate), "", round(rate)), cex = 0.6)
    }
    abline(v = seq_along(tests) - 0.025, col = "grey")
    axis(2, seq_along(page) - 0.5, page, las = 1, tick = FALSE, cex.axis = 0.7, line = -0.8)
    axis(3, seq_along(tests) - 0.5, tests, las = 2, tick = FALSE, cex.axis = 0.9, line = -0.8)
    title(paste0(if(correct) "Correct models: significant results (%), red above 5" else "Misspecified models: significant results (%) in the expected direction", "; versions from left to right: ", paste(versions, collapse = ", ")), line = 7.5, cex.main = 1)
  }
}
invisible(dev.off())

printRows("More missing results in the last version than in another version", summary$direction != "high" & summary[[missingCols[last]]] > do.call(pmin, summary[missingCols]), missingCols)
cat("\nAll results:", file.path(outDir, "calibrationCheck.csv"), "and .pdf\n")
