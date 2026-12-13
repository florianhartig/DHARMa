# ISSUE 663: testDispersion() flags correct mixed models as overdispersed
#
# Simulations behind issue #663 and the decision notes in 663.md.
# The default dispersion test compares var(observed - fitted) with
# var(simulated - fitted), where fitted is the population-level prediction,
# while simulations are conditional on the (shrunk) fitted random effects.
#
# Parts (run one part per R process; results go to 663_<part>.rds, ignored by git):
#   main     correct random-intercept models (LMM, Poisson, binomial k/n, NB2) on a grid
#            of group sizes, numbers of groups and RE SDs; conditional vs unconditional
#            simulations, spread around conditional fitted values (rejected fix),
#            simulations from the true REs, PearsonChisq
#   classes  LMM (lmer, glmmTMB, spaMM, mgcv) and Poisson GLMM (glmer, glmmTMB, GLMMadaptive), 100 x 2
#   largeG   400 groups (rejection rate grows with the number of groups)
#   refit    refit = TRUE, 50 groups, 100 refits (conditional; LMM also unconditional, 100 groups)
#   olre     Poisson GLMM with an observation-level random effect
#   ar1      Gaussian glmmTMB model with ar1(times + 0 | g)
#   summary  prints the tables used in #663
#
# Usage: Rscript 663.R <part>     (working directory: Code/DHARMaIssues)
# Run time (one thread per process, 2026 desktop PC): main several hours, the others
# 5-60 min each. Environment variable REPSCALE (default 1) scales the number of data sets.
#
# Versions used for #663: R 4.6.2, DHARMa master (cde6790), lme4 2.1.0,
# glmmTMB 1.1.15.2, spaMM 4.7.17, mgcv 1.9.4, GLMMadaptive 0.9.7.
# The numbers in #663 come from runs without fixed seeds; with the seeds below,
# results differ from them within Monte Carlo error.

part = commandArgs(TRUE)[1]
Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
suppressMessages({
  pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE)
  library(lme4); library(glmmTMB)
})
nSim = 250
b0 = c(gaussian = 0, poisson = 0.5, binomial10 = 0, nbinom2 = 0.5)

# data: y ~ x + (1|g), x ~ U(-1, 1), slope 1, m observations in each of G groups
mkData = function(fam, m, G, sdRE){
  n = m * G; g = factor(rep(seq_len(G), each = m)); x = runif(n, -1, 1)
  eta = unname(b0[fam]) + x + rnorm(G, 0, sdRE)[g]
  gen = function(eta) switch(fam, gaussian = eta + rnorm(n), poisson = rpois(n, exp(eta)),
                             binomial10 = rbinom(n, 10, plogis(eta)),
                             nbinom2 = rnbinom(n, size = 2, mu = exp(eta)))
  d = data.frame(y = gen(eta), x = x, g = g); d$f = 10 - d$y
  list(d = d, eta = eta, gen = gen)
}
fitModel = function(fam, d) switch(fam,
  gaussian = lmer(y ~ x + (1|g), data = d, REML = TRUE),
  poisson = glmer(y ~ x + (1|g), data = d, family = poisson),
  binomial10 = glmer(cbind(y, f) ~ x + (1|g), data = d, family = binomial),
  nbinom2 = glmmTMB(y ~ x + (1|g), data = d, family = nbinom2))
condFitted = function(fam, fit) as.vector(if(fam == "binomial10") 10 * fitted(fit) else fitted(fit))

# default test, and the same statistic around the conditional fitted values (rejected fix)
condStats = function(fit, condFit, ...){
  so = simulateResiduals(fit, n = nSim, seed = FALSE, ...)
  td = testDispersion(so, plot = FALSE)
  tc = testGeneric(so, summary = function(z) var(z - condFit), plot = FALSE)
  c(statC = unname(td$statistic), pC = td$p.value, statCc = unname(tc$statistic), pCc = tc$p.value)
}
run = function(name, nRep, f){
  nRep = max(2, round(nRep * as.numeric(Sys.getenv("REPSCALE", "1"))))
  res = do.call(rbind, lapply(seq_len(nRep), function(i)
    tryCatch(suppressWarnings(suppressMessages(f())), error = function(e) NULL)))
  cat(format(Sys.time()), name, nrow(res), "data sets\n")
  res
}
saveRes = function(x) saveRDS(x, paste0("663_", part, ".rds"))

if(part == "main"){
  set.seed(663)
  cells = rbind(
    expand.grid(family = c("gaussian", "poisson"), m = c(2, 5, 10, 50), G = c(20, 100), sdRE = c(0.5, 1), stringsAsFactors = FALSE),
    expand.grid(family = c("binomial10", "nbinom2"), m = c(2, 5, 10, 50), G = c(20, 100), sdRE = 1, stringsAsFactors = FALSE))
  res = lapply(seq_len(nrow(cells)), function(i){
    cell = cells[i, ]
    r = run(paste(cell, collapse = " "), if(cell$family == "nbinom2") 100 else 200, function(){
      s = mkData(cell$family, cell$m, cell$G, cell$sdRE)
      fit = fitModel(cell$family, s$d)
      cs = condStats(fit, condFitted(cell$family, fit))
      soU = simulateResiduals(fit, n = nSim, seed = FALSE, simulateREs = "unconditional")
      tdU = testDispersion(soU, plot = FALSE)
      # reference: simulations from the true parameters and true REs, same population-level fitted values
      pop = soU$fittedPredictedResponse
      simTrue = replicate(nSim, s$gen(s$eta))
      pTrue = DHARMa:::getP(apply(simTrue - pop, 2, var), var(s$d$y - pop), "two.sided")
      pG = tryCatch(testDispersion(fit, type = "PearsonChisq", alternative = "greater", plot = FALSE)$p.value, error = function(e) NA)
      c(cs, statU = unname(tdU$statistic), pU = tdU$p.value, pTrue = pTrue, pPearsonGreater = pG)
    })
    list(cell = cell, res = r)
  })
  saveRes(res)
}

if(part == "classes"){
  set.seed(6631)
  cs = function(fit) condStats(fit, as.vector(fitted(fit)))
  res = list(
    lmer = run("lmer", 100, function() cs(lmer(y ~ x + (1|g), data = mkData("gaussian", 2, 100, 1)$d))),
    glmmTMB = run("glmmTMB", 100, function() cs(glmmTMB(y ~ x + (1|g), data = mkData("gaussian", 2, 100, 1)$d, REML = TRUE))),
    spaMM = run("spaMM", 100, function() cs(spaMM::fitme(y ~ x + (1|g), data = mkData("gaussian", 2, 100, 1)$d, method = "REML"))),
    mgcv = run("mgcv", 100, function() cs(mgcv::gam(y ~ x + s(g, bs = "re"), data = mkData("gaussian", 2, 100, 1)$d, method = "REML"))),
    glmerPoisson = run("glmer Poisson", 100, function() cs(glmer(y ~ x + (1|g), data = mkData("poisson", 2, 100, 0.5)$d, family = poisson))),
    glmmTMBPoisson = run("glmmTMB Poisson", 100, function() cs(glmmTMB(y ~ x + (1|g), data = mkData("poisson", 2, 100, 0.5)$d, family = poisson))),
    GLMMadaptivePoisson = run("GLMMadaptive Poisson", 100, function(){
      fit = GLMMadaptive::mixed_model(y ~ x, random = ~ 1 | g, data = mkData("poisson", 2, 100, 0.5)$d, family = poisson())
      condStats(fit, as.vector(fitted(fit, type = "subject_specific")))
    }))
  saveRes(res)
}

if(part == "largeG"){
  set.seed(6632)
  res = list()
  for(m in c(5, 10)) for(fam in c("gaussian", "poisson", "binomial10")){
    res[[paste(fam, m)]] = run(paste("400 groups", fam, m), 100, function(){
      fit = fitModel(fam, mkData(fam, m, 400, if(fam == "poisson") 0.5 else 1)$d)
      condStats(fit, condFitted(fam, fit))
    })
  }
  saveRes(res)
}

if(part == "refit"){
  set.seed(6633)
  rf = function(fit, ...){
    td = testDispersion(simulateResiduals(fit, n = 100, refit = TRUE, seed = FALSE, ...), plot = FALSE)
    c(stat = unname(td$statistic), p = td$p.value)
  }
  res = list(
    LMM_m2 = run("refit LMM m2", 100, function() rf(lmer(y ~ x + (1|g), data = mkData("gaussian", 2, 50, 1)$d))),
    LMM_m5 = run("refit LMM m5", 100, function() rf(lmer(y ~ x + (1|g), data = mkData("gaussian", 5, 50, 1)$d))),
    Poisson_m2 = run("refit Poisson m2", 100, function() rf(glmer(y ~ x + (1|g), data = mkData("poisson", 2, 50, 0.5)$d, family = poisson))),
    Poisson_m5 = run("refit Poisson m5", 100, function() rf(glmer(y ~ x + (1|g), data = mkData("poisson", 5, 50, 0.5)$d, family = poisson))),
    LMM_m2_unconditional = run("refit LMM m2 unconditional", 15, function()
      rf(lmer(y ~ x + (1|g), data = mkData("gaussian", 2, 100, 1)$d), simulateREs = "unconditional")))
  saveRes(res)
}

if(part == "olre"){
  set.seed(6634)
  res = lapply(c(sd0.5 = 0.5, sd1 = 1), function(sdRE) run(paste("OLRE", sdRE), 100, function(){
    n = 400; d = data.frame(x = runif(n, -1, 1), obs = factor(1:n))
    d$y = rpois(n, exp(0.5 + d$x + rnorm(n, sd = sdRE)))
    td = testDispersion(simulateResiduals(glmer(y ~ x + (1|obs), data = d, family = poisson), n = nSim, seed = FALSE), plot = FALSE)
    c(stat = unname(td$statistic), p = td$p.value)
  }))
  saveRes(res)
}

if(part == "ar1"){
  set.seed(6635)
  res = lapply(c(nugget0.5 = 0.5, nugget1 = 1), function(nugget) run(paste("ar1 nugget", nugget), 100, function(){
    d = do.call(rbind, lapply(1:4, function(g) data.frame(g = factor(g), times = factor(1:50, levels = 1:50),
      z = runif(50, -1, 1), b = as.numeric(arima.sim(list(ar = 0.7), 50, sd = sqrt(1 - 0.7^2))))))
    d$y = d$z + d$b + rnorm(nrow(d), sd = nugget)
    fit = glmmTMB(y ~ z + ar1(times + 0 | g), data = d)
    unlist(lapply(c(conditional = "conditional", unconditional = "unconditional"), function(re){
      td = testDispersion(simulateResiduals(fit, n = nSim, seed = FALSE, simulateREs = re), plot = FALSE)
      c(stat = unname(td$statistic), p = td$p.value)
    }))
  }))
  saveRes(res)
}

if(part == "summary"){
  rate = function(p) { p = p[!is.na(p)]; r = mean(p < 0.05); sprintf("%.1f (%.1f)", 100 * r, 100 * sqrt(r * (1 - r) / length(p))) }
  mn = function(x) sprintf("%.3f", mean(x, na.rm = TRUE))
  expected = function(m, sdRE){ lam = m * sdRE^2 / (m * sdRE^2 + 1); (sdRE^2 + 1) / (lam * sdRE^2 + 1) }
  options(width = 200)
  if(file.exists("663_main.rds")) print(do.call(rbind, lapply(readRDS("663_main.rds"), function(x){
    cl = x$cell; r = as.data.frame(x$res)
    data.frame(cl, n = nrow(r), statC = mn(r$statC), expectedLMM = if(cl$family == "gaussian") round(expected(cl$m, cl$sdRE), 3) else NA,
               rejC = rate(r$pC), statCondFitted = mn(r$statCc), rejCondFitted = rate(r$pCc),
               statU = mn(r$statU), rejU = rate(r$pU), rejTrue = rate(r$pTrue), rejPearsonGreater = rate(r$pPearsonGreater))
  })), row.names = FALSE)
  for(p in c("classes", "largeG")) if(file.exists(f <- paste0("663_", p, ".rds"))) for(nm in names(x <- readRDS(f)))
    cat(p, nm, ": stat", mn(x[[nm]][, "statC"]), "rej", rate(x[[nm]][, "pC"]),
        "| around conditional fitted values:", mn(x[[nm]][, "statCc"]), rate(x[[nm]][, "pCc"]), "\n")
  for(p in c("refit", "olre")) if(file.exists(f <- paste0("663_", p, ".rds"))) for(nm in names(x <- readRDS(f)))
    cat(p, nm, ": stat", mn(x[[nm]][, "stat"]), "rej", rate(x[[nm]][, "p"]), "\n")
  if(file.exists("663_ar1.rds")) for(nm in names(x <- readRDS("663_ar1.rds"))) for(re in c("conditional", "unconditional"))
    cat("ar1", nm, re, ": stat", mn(x[[nm]][, paste0(re, ".stat")]), "rej", rate(x[[nm]][, paste0(re, ".p")]), "\n")
}
