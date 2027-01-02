# Default dispersion test (#663): false positives and power of testDispersion() in the installed version, compared on the same fits and simulations with
# 0.5.1 (variance around the fitted values without random effects) and 0.6.0 before the fix (c65accd: variance around the midpoint of fitted values and mean of the data)
#
# Rscript 663_dispersionStudy.R <data sets> <workers> <output folder> <library with DHARMa> <parts, e.g. size,glm or all>; seeds 1 to <data sets> in each setting
# Optional sixth argument: output folder of a first stage; then only the critical settings of it are repeated, with seeds from 100001
# Writes <part>.csv (one line per setting) and <part>.rds (one line per data set) after each part. Part "random": one data set from each of 100 * <data sets> random settings
# noise: SD of unmodelled noise per observation (link scale), i.e. overdispersion; -1: underdispersed data. Designs starting with "wrong" are misspecified in another way
# z: difference of the observed spread to the mean of the simulations, in standard deviations of the simulations. Results in 663.md: 200 data sets, critical settings 1000 (more can block: glmmTMB does not finish the simulation of single Tweedie models)
# R 4.6.2, glmmTMB 1.1.15.2, lme4 2.1.0, mgcv 1.9-4
# par: dispersion parameter (nbinom2: theta, Gamma: shape, beta: phi)
a = commandArgs(TRUE); nData = as.integer(a[1]); workers = as.integer(a[2]); folder = a[3]; lib = normalizePath(a[4]); Sys.setenv(OMP_NUM_THREADS = "1"); dir.create(folder, showWarnings = FALSE)

s = function(part, fam = "poisson", G = 100, m = 5, b0 = 1, sd = 0.7, K = 1, par = 2, slope = 1, noise = 0, design = "intercept", pkg = "glmmTMB", REs = "conditional", nSim = 250, group = "none")
  expand.grid(part = part, fam = fam, G = G, m = m, b0 = b0, sd = sd, K = K, par = par, slope = slope, noise = noise, design = design, pkg = pkg, REs = REs, nSim = nSim, group = group, stringsAsFactors = FALSE)
counts = c("poisson", "nbinom2"); most = c("poisson", "nbinom2", "Gamma", "gaussian", "beta")
settings = rbind(
  s("size", most, G = c(5, 20, 100, 500), m = c(2, 5, 20)), s("size", "binomial", G = c(5, 20, 100, 500), m = c(2, 5, 20), b0 = 0, K = c(1, 2, 10)),
  s("family", c("zip", "zinb", "tweedie", "nbinom1", "truncated", "hurdle"), G = c(20, 300)), s("family", "betabinomial", G = c(20, 300), b0 = 0, K = c(2, 10)),
  s("parameter", c("nbinom2", "Gamma", "beta"), G = c(100, 500), par = c(0.5, 1, 5, 20)),
  s("sd", most, G = 200, sd = c(0, 0.2, 1.5, 3)), s("sd", "binomial", G = 200, b0 = 0, sd = c(0, 0.2, 1.5, 3), K = c(1, 2, 10)),
  s("rare", c("poisson", "nbinom2", "zip"), G = c(50, 200, 1000), m = c(2, 5, 20), b0 = c(-3, -1.5)), s("rare", "binomial", G = c(50, 200, 1000), m = c(2, 5), b0 = -4, K = c(1, 2, 10)), s("rare", "binomial", G = 200, b0 = 4, K = c(1, 2, 10)),
  s("large", "poisson", G = 200, b0 = c(4, 8)), s("large", "nbinom2", G = 200, b0 = 6),
  s("glm", c(most, "poisson"), G = c(10, 30, 100, 1000), m = 1, design = c("glm", "glmIntercept", "glmRange")), s("glm", "poisson", G = c(30, 300), m = 1, b0 = -3, design = c("glm", "glmIntercept")),
  s("glm", "binomial", G = c(10, 30, 100, 1000), m = 1, b0 = c(0, -3), K = c(1, 2, 10), design = c("glm", "glmIntercept", "glmRange")),
  s("design", most, G = 200, design = c("crossed", "nested", "slope", "unbalanced", "groupEffect", "offset", "observationRE")), s("design", "binomial", G = 200, b0 = 0, K = c(1, 2, 10), design = c("crossed", "nested", "slope", "unbalanced", "groupEffect")),
  s("design", most, G = 200, slope = 3), s("design", "binomial", G = 200, b0 = 0, slope = 3, K = c(1, 2, 10)), s("design", "binomial", G = 200, b0 = 0, K = 100, design = "mixedTrials"),
  s("dispformula", c("gaussian", "nbinom2", "Gamma"), G = c(50, 300, 1000), slope = c(1, 2), design = c("dispX", "dispHabitat")),
  s("package", c("poisson", "gaussian", "Gamma"), G = c(20, 200), pkg = c("lme4", "mgcv")), s("package", "binomial", G = c(20, 200), b0 = 0, K = c(1, 10), pkg = c("lme4", "mgcv")),
  s("unconditional", most, G = 200, REs = "unconditional"), s("unconditional", "binomial", G = 200, b0 = 0, K = c(1, 10), REs = "unconditional"), s("unconditional", "poisson", G = 200, b0 = -3, REs = "unconditional"),
  s("nSim", c("poisson", "nbinom2", "gaussian"), G = 200, nSim = c(20, 50, 1000)), s("nSim", "binomial", G = 200, b0 = 0, K = c(1, 10), nSim = c(20, 50, 1000)),
  s("group", most, G = 300, group = c("across2", "across5", "across50", "bins")), s("group", "binomial", G = 300, b0 = c(0, -3), K = c(1, 10), group = c("across2", "across5", "across50", "bins")), s("group", c("poisson", "gaussian"), G = 300, m = 10, group = "within5"), s("group", "binomial", G = 300, m = 10, b0 = 0, group = "within5"),
  s("posterior", most, G = c(50, 500), design = "posterior"), s("posterior", "binomial", G = c(50, 500), b0 = c(0, -3), K = c(1, 2, 10), design = "posterior"), s("posterior", "poisson", G = c(50, 500), b0 = -3, design = "posterior"),
  s("many", c("poisson", "nbinom2", "Gamma", "gaussian", "beta"), G = 3000), s("many", "binomial", G = 3000, b0 = 0, K = c(1, 2, 10)),
  s("over", c("poisson", "nbinom2", "Gamma"), G = c(20, 100, 300), m = c(3, 10), noise = c(0.3, 0.6, 1)), s("over", "binomial", G = c(20, 100, 300), m = c(3, 10), b0 = 0, K = c(1, 2, 10), noise = c(0.3, 0.6, 1)),
  s("over", c("poisson", "binomial"), G = c(30, 100, 1000), m = 1, K = 10, noise = c(0.3, 1, 3), design = c("glm", "glmIntercept", "glmRange")), s("over", "poisson", G = 200, b0 = -2, noise = c(0.6, 1)),
  s("over", "binomial", G = 300, b0 = 0, noise = 1.5, group = c("across5", "across50")), s("over", "poisson", G = 200, noise = 0.6, REs = "unconditional"),
  s("wrong", c("poisson", "binomial"), G = c(20, 200), K = 10, design = c("wrongZeros", "wrongNoRE", "wrongNoSlope", "wrongOutlier")), s("wrong", "poisson", G = c(30, 300), m = 1, design = "wrongOutlierGlm"), s("wrong", "nbinom1as2", G = c(20, 200)), s("wrong", "nbinom2as1", G = c(20, 200)), s("wrong", "gaussian", G = 200, design = "wrongOutlier"),
  s("under", c("poisson", "binomial"), G = c(20, 100, 300), m = c(3, 5, 10), K = 10, noise = -1), s("under", c("poisson", "binomial"), G = c(30, 100, 1000), m = 1, K = 10, noise = -1, design = c("glm", "glmIntercept", "glmRange")))
settings = settings[!duplicated(settings), ]; firstSeed = 0
if(length(a) > 5){ # second stage with new seeds: correct models with at least 8 % flagged in the first stage, or at least 20 percentage points difference to the midpoint test
  first = do.call(rbind, lapply(list.files(a[6], "csv$", full.names = TRUE), read.csv)); flagged = function(v) first[[paste0(v, ".over")]] + first[[paste0(v, ".under")]]
  first = first[!first$part %in% c("over", "under", "wrong") & (flagged("new") >= 8 | abs(flagged("new") - flagged("midpoint")) >= 20), ]
  key = function(s) do.call(paste, lapply(s[names(settings)], function(x) if(is.numeric(x)) signif(x, 6) else x)); settings = settings[key(settings) %in% key(first), ]; firstSeed = 1e5 }
parts = if(a[5] == "all") c(unique(settings$part), "random") else strsplit(a[5], ",")[[1]]
randomSettings = function(n){ set.seed(663); pick = function(...) sample(c(...), n, TRUE) # correct models only
  o = data.frame(part = "random", fam = pick("poisson", "poisson", "nbinom2", "Gamma", "gaussian", "beta", "binomial", "binomial", "zip", "zinb", "tweedie", "nbinom1", "truncated", "betabinomial"), G = round(exp(runif(n, log(3), log(500)))), m = round(exp(runif(n, log(2), log(30)))), b0 = runif(n, -3, 3),
    sd = runif(n, 0, 2), K = pick(1, 1, 2, 3, 5, 10, 50), par = exp(runif(n, -1, 3)), slope = runif(n, 0, 3), noise = 0, design = pick("intercept", "intercept", "crossed", "nested", "slope", "unbalanced", "groupEffect", "offset", "glm", "glmIntercept"), pkg = "glmmTMB",
    REs = pick("conditional", "conditional", "conditional", "unconditional"), nSim = pick(100, 250, 500), group = pick("none", "none", "none", "across2", "across5", "bins"), stringsAsFactors = FALSE)
  o$K[o$fam == "betabinomial" & o$K == 1] = 5; o }

run = function(i, s, lib) tryCatch({
  suppressMessages({library(DHARMa, lib.loc = lib); library(glmmTMB)}); quiet = function(e) suppressMessages(suppressWarnings(e))
  set.seed(i); n = s$G * s$m; K = s$K; is = function(...) s$design %in% c(...)
  g = if(is("unbalanced")) sample(s$G, n, TRUE, prob = seq_len(s$G)) else rep(seq_len(s$G), s$m)
  x = if(is("groupEffect")) runif(s$G, -1, 1)[g] else if(is("glmRange")) rnorm(n) else if(is("dispHabitat")) rbinom(n, 1, 0.5) else runif(n, -1, 1)
  isGlm = is("glm", "glmIntercept", "glmRange", "wrongOutlierGlm")
  d = data.frame(x, g = factor(g), h = factor(sample(20, n, TRUE)), site = factor(ceiling(g / 10)), id = factor(seq_len(n)), o = if(is("offset")) rnorm(n) else 0)
  b = rnorm(s$G, sd = s$sd); eta = s$b0 + d$o + (if(is("glmIntercept")) 0 else if(is("glmRange")) 2 else s$slope) * x; fixed = eta
  if(!isGlm) eta = eta + b[g]
  if(is("slope", "wrongNoSlope")) eta = eta + rnorm(s$G, sd = s$sd)[g] * x
  if(is("crossed")) eta = eta + rnorm(20, sd = s$sd)[d$h]
  if(is("nested")) eta = eta + rnorm(nlevels(d$site), sd = s$sd)[d$site]
  if(is("observationRE")) eta = eta + rnorm(n, sd = 0.7)
  if(is("mixedTrials")) K = sample(s$K, n, TRUE)
  eta = eta + max(s$noise, 0) * rnorm(n); par = if(is("dispX", "dispHabitat")) s$par * exp(s$slope * x) else s$par; if(s$fam %in% c("Gamma", "nbinom2") && is("dispX", "dispHabitat")) par = s$par * exp(-s$slope * x)
  u = if(s$noise < 0) 0.1 + 0.8 * runif(n) else runif(n)
  draw = function(eta){ n = length(eta); p = plogis(eta); mu = exp(eta)
    switch(s$fam, binomial = rbinom(n, K, p), betabinomial = rbinom(n, K, rbeta(n, 5 * p, 5 * (1 - p))), gaussian = rnorm(n, eta, if(is("dispX", "dispHabitat")) par / s$par else 1), poisson = , zip = , hurdle = rpois(n, mu), nbinom1 = , nbinom1as2 = rnbinom(n, mu = mu, size = mu / 2), nbinom2 = , nbinom2as1 = , zinb = rnbinom(n, mu = mu, size = par),
      Gamma = pmax(rgamma(n, shape = par, rate = par / mu), 1e-100), beta = pmin(pmax(rbeta(n, 2 * par * p, 2 * par * (1 - p)), 1e-8), 1 - 1e-8), truncated = pmax(qpois(runif(n, exp(-mu), 1), mu), 1), tweedie = vapply(rpois(n, mu^0.4 / 0.4), function(k) sum(rgamma(k, 2/3)), 1) * 0.6 * mu^0.6) } # tweedie: power 1.6, dispersion 1
  y = if(s$noise < 0) switch(s$fam, poisson = qpois(u, exp(eta)), binomial = qbinom(u, K, plogis(eta))) else draw(eta)
  if(s$fam == "hurdle") y = pmax(qpois(runif(n, exp(-exp(eta)), 1), exp(eta)), 1)
  if(s$fam %in% c("zip", "zinb", "hurdle") || is("wrongZeros")) y = y * rbinom(n, 1, 0.7)
  if(is("wrongOutlier", "wrongOutlierGlm")) y[1] = if(s$fam == "gaussian") 20 else if(s$fam == "poisson") 100 else if(y[1] > K / 2) 0 else K

  if(is("posterior")){ # exact posterior of the random effects with known parameters; simulations from posterior draws, as in Bayesian models
    grid = seq(-6, 6, length.out = 601) * s$sd; e = outer(fixed, grid, "+"); p = plogis(e); mu = exp(e)
    logLik = matrix(switch(s$fam, binomial = dbinom(y, K, p, log = TRUE), gaussian = dnorm(y, e, log = TRUE), poisson = dpois(y, mu, log = TRUE), nbinom2 = dnbinom(y, mu = mu, size = par, log = TRUE), Gamma = dgamma(y, par, par / mu, log = TRUE), beta = dbeta(y, 2 * par * p, 2 * par * (1 - p), log = TRUE)), n)
    P = rowsum(logLik, g) + rep(dnorm(grid, sd = s$sd, log = TRUE), each = s$G); P = exp(P - apply(P, 1, max))
    draws = t(apply(P, 1, function(q) sample(grid, s$nSim, TRUE, q)))
    f = switch(s$fam, binomial = K * plogis(fixed), beta = plogis(fixed), gaussian = fixed, exp(fixed))
    r = quiet(createDHARMa(matrix(draw(fixed + draws[g, ]), n), y, f, integerResponse = s$fam %in% c("poisson", "nbinom2", "binomial")))
  } else {
    d$y = y; d$f = K - y; trials = s$fam %in% c("binomial", "betabinomial") && any(K > 1)
    random = if(isGlm || is("wrongNoRE")) "" else switch(s$design, slope = "+ (x | g)", crossed = "+ (1 | g) + (1 | h)", nested = "+ (1 | site) + (1 | g)", observationRE = "+ (1 | g) + (1 | id)", "+ (1 | g)")
    form = function(random) as.formula(paste(if(trials) "cbind(y, f)" else "y", "~", if(is("glmIntercept")) "1" else "x", random, if(is("offset")) "+ offset(o)"))
    family = switch(s$fam, binomial = binomial(), betabinomial = glmmTMB::betabinomial(), gaussian = gaussian(), poisson = , zip = poisson(), nbinom1 = , nbinom2as1 = glmmTMB::nbinom1(), nbinom2 = , nbinom1as2 = , zinb = glmmTMB::nbinom2(), Gamma = Gamma("log"),
      beta = glmmTMB::beta_family(), truncated = , hurdle = glmmTMB::truncated_poisson(), tweedie = glmmTMB::tweedie())
    M = quiet(if(isGlm && s$fam %in% c("poisson", "binomial", "gaussian", "Gamma")) glm(form(""), data = d, family = family) else switch(s$pkg,
      glmmTMB = glmmTMB(form(random), data = d, family = family, ziformula = if(s$fam %in% c("zip", "zinb", "hurdle")) ~ 1 else ~ 0, dispformula = if(is("dispX", "dispHabitat")) ~ x else ~ 1),
      lme4 = if(s$fam == "gaussian") lme4::lmer(form(random), data = d) else lme4::glmer(form(random), data = d, family = family), mgcv = mgcv::gam(form("+ s(g, bs = 're')"), data = d, family = family, method = "REML")))
    r = quiet(simulateResiduals(M, n = s$nSim, simulateREs = s$REs))
    if(s$group != "none") r = quiet(recalculateResiduals(r, group = if(s$group == "bins") cut(rank(x), min(30, n %/% 2)) else if(s$group == "within5") paste(g, rep(seq_len(s$m) %% 2, each = s$G)) else sample(rep(seq_len(ceiling(n / as.integer(sub("across", "", s$group)))), length.out = n))))
  }
  old = function(w){ all = cbind(r$observedResponse, r$simulatedResponse); f = r$fittedPredictedResponse; v = apply(all - (1 - w) * f - w * rowMeans(all), 2, var)
    c(ratio = v[1] / mean(v[-1]), p = min(1, 2 * (min(sum(v[-1] >= v[1]), sum(v[-1] <= v[1])) + 1) / length(v))) }
  t = quiet(testDispersion(r, plot = FALSE)); spread = DHARMa:::getSpread(r)
  c(old(0), old(1/2), t$statistic, t$p.value, z = (spread[1] - 1) / sd(spread[-1]))
}, error = function(e) conditionMessage(e))

cl = parallel::makePSOCKcluster(workers)
for(part in parts){ start = Sys.time()
  if(part == "random"){ set = randomSettings(100 * nData); jobs = data.frame(i = seq_len(nrow(set)), j = seq_len(nrow(set))) }
  else { set = settings[settings$part == part, ]; jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(set))) }
  set.seed(1); jobs = jobs[sample(nrow(jobs)), ]; chunks = split(jobs, ceiling(seq_len(nrow(jobs)) / 5))
  res = unlist(parallel::clusterApplyLB(cl, chunks, function(job, run, set, lib, firstSeed) lapply(seq_len(nrow(job)), function(k) run(job$i[k] + firstSeed, set[job$j[k], ], lib)), run = run, set = set, lib = lib, firstSeed = firstSeed), recursive = FALSE)
  ok = vapply(res, is.numeric, TRUE); z = matrix(NA, length(res), 7, dimnames = list(NULL, c("v051", "v051.p", "midpoint", "midpoint.p", "new", "new.p", "z"))); if(any(ok)) z[ok, ] = do.call(rbind, res[ok])
  errors = rep(NA_character_, length(res)); errors[!ok] = unlist(res[!ok])
  saveRDS(list(settings = set, jobs = jobs, z = z, errors = errors), file.path(folder, paste0(part, ".rds")))
  rate = function(q, v, over) round(100 * mean(q[, paste0(v, ".p")] <= 0.05 & (if(over) q[, v] > 1 else q[, v] < 1), na.rm = TRUE), 1)
  if(part != "random"){ out = do.call(rbind, lapply(seq_len(nrow(set)), function(k){ q = z[jobs$j == k, , drop = FALSE]; o = data.frame(set[k, ], fits = sum(!is.na(q[, "new.p"])))
    for(v in c("v051", "midpoint", "new")){ o[[v]] = round(mean(q[, v], na.rm = TRUE), 3); o[[paste0(v, ".over")]] = rate(q, v, TRUE); o[[paste0(v, ".under")]] = rate(q, v, FALSE) }
    o$new.min = round(min(q[, "new"], na.rm = TRUE), 3); o$z = round(mean(q[, "z"], na.rm = TRUE), 2); o }))
    write.csv(out, file.path(folder, paste0(part, ".csv")), row.names = FALSE) }
  cat(part, nrow(set), "settings, failed", sum(!ok), "of", length(ok), ",", round(as.numeric(difftime(Sys.time(), start, units = "mins")), 1), "min\n"); if(any(!ok)) print(head(sort(table(substr(errors[!ok], 1, 100)), decreasing = TRUE), 5))
}
parallel::stopCluster(cl); print(R.version.string); for(p in c("DHARMa", "glmmTMB", "lme4", "mgcv")) cat(p, as.character(packageVersion(p, lib.loc = if(p == "DHARMa") lib)), "\n")
