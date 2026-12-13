# ISSUE 185: calibration of testQuantiles() and design of the quantile test in PR #654
#
# Simulations behind the design decisions described in the comments on #185 of
# November and December 2026. The sections are independent, except that
# section 7 needs the grid, helpers and results of section 6, and section 8
# the helpers of sections 2, 6 and 7:
#
#   0. degree of the polynomial basis: fixed vs. adaptive
#   1. power of the qgam p-values vs. the score test, size-adjusted
#   2. degree 0 of the score test, conditional and unconditional GLMM residuals
#   3. mechanism: conditional GLMM residuals are concentrated around 0.5
#   4. score test details: curve colours under H0, nRep, residuals on the grid k/nSim
#   5. test versions (degrees 0-10, degrees >= 1, permutation null) and colour rules
#   6. shapes of deviations: detection, attribution and comparison with other tests
#   7. level component (curve at height q) combined with the shape test of section 6
#   8. the combined test of sections 6 and 7 in GLMMs and under overdispersion
#
# Sections 1, 2, 5, 6, 7 and 8 save their results as 185_*.rds in the working directory
# (not committed); the other sections only print. Sections 0, 1, 2, 5, 6, 7 and 8 set a
# seed per scenario or replicate, so their results do not depend on the number
# of cores; sections 3 and 4 set seeds sequentially.
#
# Versions (set the library paths below; NULL = default library):
#   section 0:        DHARMa development version at commit 9ac0daa (libDev)
#   section 1:        DHARMa 0.5.1, qgam p-values in testQuantiles() (libOld)
#   sections 2, 3, 5: DHARMa with the residuals of PR #658 (libNew)
#   sections 6-8:     DHARMa with PR #658 as of 8 December 2026 (libNew)
# The score test functions are copies of quantileScoreTest() from the first
# version of PR #654 (commit 456daee), extended by the variants compared, so
# they do not need #654. Run times on 2-8 cores: about 15 minutes to 2.5 hours
# per section. Run in November 2026 with R 4.6.2, lme4 2.1.0 and qgam 2.0.0
# (Windows 11); sections 6-8 in December 2026 on 4 cores (23, 3 and 19 minutes).

library(parallel)
libDev = NULL   # DHARMa at 9ac0daa
libOld = NULL   # DHARMa 0.5.1
libNew = NULL   # DHARMa with PR #658
nCores = 4

# ---- Score test variants ----------------------------------------------------

# joint (PR #654, degrees 0..10), degree 0 only, degrees >= 1 only, and the
# per-quantile p-values of the joint version; null from uniform residuals
scoreVariants <- function(res, pred, quantiles = c(.25, .5, .75), maxDegree = 10, nRep = 1000, seed = 123){
  n = length(res); m = length(quantiles)
  degree = max(0, min(maxDegree, length(unique(pred)) - 1, n - 2))
  while(degree > 0 && inherits(try(stats::poly(pred, degree), silent = TRUE), "try-error")) degree = degree - 1
  basis = qr.Q(qr(cbind(rep(1, n), if(degree > 0) stats::poly(pred, degree))))
  k = ncol(basis)
  covariance = outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles)
  covInverse = solve(covariance)
  scores = function(u) crossprod(basis, outer(u, quantiles, "<=") - rep(quantiles, each = n))
  stat = function(S){
    q = rowSums((S %*% covInverse) * S) # per-degree joint chi2 contribution (m df each)
    joint = cumsum(q)
    single = matrix(apply(S^2, 2, cumsum), nrow = k) / rep(diag(covariance), each = k)
    hi = if(k > 1) min(stats::pchisq(cumsum(q[-1]), (1:(k - 1)) * m, lower.tail = FALSE)) else 1
    c(joint = min(stats::pchisq(joint, (1:k) * m, lower.tail = FALSE)),
      d0 = stats::pchisq(q[1], m, lower.tail = FALSE),
      d1plus = hi,
      apply(matrix(stats::pchisq(single, 1:k, lower.tail = FALSE), nrow = k), 2, min))
  }
  obs = stat(scores(res))
  set.seed(seed)
  sim = replicate(nRep, stat(scores(stats::runif(n))))
  (rowSums(sim <= obs) + 1) / (nRep + 1)
}

# joint and per-quantile p-values of three versions:
#   all = PR #654 (degrees 0..10, uniform null)
#   d1  = degrees 1..10, uniform null
#   pm  = degrees 1..10, permutation null with empirical covariance of the indicators
# restores the random state of the caller
scoreBoth <- function(res, pred, quantiles = c(.25, .5, .75), maxDegree = 10, nRep = 1000){
  old = .Random.seed; on.exit(assign(".Random.seed", old, envir = .GlobalEnv))
  n = length(res); m = length(quantiles)
  degree = max(0, min(maxDegree, length(unique(pred)) - 1, n - 2))
  while(degree > 0 && inherits(try(stats::poly(pred, degree), silent = TRUE), "try-error")) degree = degree - 1
  basis = qr.Q(qr(cbind(rep(1, n), if(degree > 0) stats::poly(pred, degree)))); k = ncol(basis)
  one = function(Sx, cv){ kk = nrow(Sx); ci = solve(cv)
    joint = cumsum(rowSums((Sx %*% ci) * Sx))
    single = matrix(apply(Sx^2, 2, cumsum), nrow = kk) / rep(diag(cv), each = kk)
    c(min(pchisq(joint, (1:kk) * m, lower.tail = FALSE)), apply(matrix(pchisq(single, 1:kk, lower.tail = FALSE), nrow = kk), 2, min)) }
  cvU = outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles)
  I = outer(res, quantiles, "<="); ph = colMeans(I); cvE = crossprod(I) / n - outer(ph, ph)
  sc = function(u, center) crossprod(basis, outer(u, quantiles, "<=") - rep(center, each = n))
  statU = function(u){ Sc = sc(u, quantiles); c(one(Sc, cvU), one(Sc[-1, , drop = FALSE], cvU)) }
  statP = function(u){ Sc = sc(u, ph); one(Sc[-1, , drop = FALSE], cvE) }
  obs = c(statU(res), statP(res))
  set.seed(123); simU = replicate(nRep, statU(runif(n)))
  set.seed(123); simP = replicate(nRep, statP(sample(res)))
  p = (rowSums(rbind(simU, simP) <= obs) + 1) / (nRep + 1)
  names(p) = c("allJ", "all25", "all50", "all75", "d1J", "d125", "d150", "d175", "pmJ", "pm25", "pm50", "pm75"); p
}

# run fun(i) for all rows of grid on nCores workers with the given DHARMa library
runGrid <- function(grid, fun, lib, export = character(0)){
  cl = makeCluster(nCores); on.exit(stopCluster(cl))
  clusterExport(cl, c("grid", "lib", "scoreVariants", "scoreBoth", export), envir = environment())
  invisible(clusterEvalQ(cl, {library(DHARMa, lib.loc = lib); NULL}))
  out = parLapplyLB(cl, seq_len(nrow(grid)), fun)
  cbind(grid, as.data.frame(do.call(rbind, out)))
}

# rejection rate at the 5 % quantile of the p-values under H0 (size-adjusted power)
sizeAdjusted <- function(pH0, pH1) mean(pH1 <= quantile(pH0, 0.05))

# ---- 0. Degree of the polynomial basis: fixed vs. adaptive --------------------
# Run with DHARMa at commit 9ac0daa (residuals before PR #658).
# fixed degree d (joint statistic over degrees 0..d, Monte Carlo null) vs.
# adaptive (min-p over the cumulative degrees 0..10)

qcand = function(res, pred, quantiles = c(0.25, 0.5, 0.75), degree = 3, nMC = 1000){
  n = length(res); r = rank(pred)
  d = min(degree, length(unique(r)) - 1, n - 2)
  Q = qr.Q(qr(if(d > 0) cbind(1, poly(r, d)) else matrix(1, n, 1)))
  Sig = outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles); SigInv = solve(Sig)
  m = length(quantiles); k = ncol(Q)
  stat = function(u){ S = crossprod(Q, outer(u, quantiles, "<=") - rep(quantiles, each = n))
    c(colSums(S^2) / diag(Sig), sum((S %*% SigInv) * S)) }
  obs = stat(res)
  if(nMC > 0 && n <= 5000){ sim = replicate(nMC, stat(runif(n))); p = (rowSums(sim >= obs) + 1)/(nMC + 1) }
  else p = pchisq(obs, c(rep(k, m), k*m), lower.tail = FALSE)
  c(p[m + 1], p[1:m])
}
qadapt = function(res, pred, quantiles = c(0.25, 0.5, 0.75), dmax = 10, nMC = 1000){
  n = length(res); r = rank(pred)
  d = max(0, min(dmax, length(unique(r)) - 1, n - 2))
  Q = qr.Q(qr(if(d > 0) cbind(1, poly(r, d)) else matrix(1, n, 1)))
  Sig = outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles); SigInv = solve(Sig)
  m = length(quantiles); k = ncol(Q)
  stat = function(u){ S = crossprod(Q, outer(u, quantiles, "<=") - rep(quantiles, each = n))
    joint = cumsum(rowSums((S %*% SigInv) * S))
    per = apply(S^2, 2, cumsum) / rep(diag(Sig), each = k); if(k == 1) per = matrix(per, 1)
    c(min(pchisq(joint, (1:k)*m, lower.tail = FALSE)), apply(pchisq(per, 1:k, lower.tail = FALSE), 2, min)) }
  obs = stat(res); sim = replicate(nMC, stat(runif(n)))
  (rowSums(sim <= obs) + 1)/(nMC + 1)
}
gen0 = function(scen){
  switch(scen,
   pois200 = { x = runif(200, -1, 1); y = rpois(200, exp(1 + x)); glm(y ~ x, family = poisson) },
   glmer = { g = gl(10, 20); x = runif(200, -1, 1); y = rpois(200, exp(0.5 + x + rnorm(10, 0, 0.5)[g])); lme4::glmer(y ~ x + (1|g), family = poisson) },
   H_quad50 = { x = runif(50, -1, 1); y = rpois(50, exp(1 + x + x^2)); glm(y ~ x, family = poisson) },
   H_het100 = { x = runif(100, -1, 1); y = x + rnorm(100, 0, exp(0.6*x)); lm(y ~ x) },
   H_sin100 = { x = runif(100, -1.5, 1.5); y = rpois(100, exp(1 + x + 0.5*sin(4*x))); glm(y ~ x, family = poisson) },
   H_sin500 = { x = runif(500, -1.5, 1.5); y = rpois(500, exp(1 + 0.5*x + 0.3*sin(6*x))); glm(y ~ x, family = poisson) })
}
scen0 = c(H_quad50 = 200, H_sin100 = 200, H_het100 = 200, H_sin500 = 200, pois200 = 500, glmer = 300)
cl = makeCluster(nCores); clusterExport(cl, c("qcand", "qadapt", "gen0", "libDev", "scen0"))
r0 = parLapply(cl, names(scen0), function(scen){
  library(DHARMa, lib.loc = libDev)
  set.seed(185)
  out = t(replicate(scen0[[scen]], {
    res = simulateResiduals(gen0(scen), n = 250, seed = FALSE)
    pr = res$fittedPredictedResponse
    c(d3 = qcand(res$scaledResiduals, pr, degree = 3)[1], d6 = qcand(res$scaledResiduals, pr, degree = 6)[1],
      adaptive = qadapt(res$scaledResiduals, pr)[1])
  }))
  colMeans(out < 0.05)
})
stopCluster(cl)
names(r0) = names(scen0)
print(round(setNames(as.data.frame(do.call(rbind, r0)), c("d3", "d6", "adaptive")), 3))

# ---- 1. Power of qgam p-values (DHARMa 0.5.1) vs. score test -----------------

makeData1 = function(scen, n){
  x = runif(n, -1, 1)
  if(scen == "lm") y = x + rnorm(n)
  if(scen == "lmQuad") y = x + 1.2 * x^2 + rnorm(n)
  if(scen == "lmHetero") y = x + rnorm(n, sd = exp(0.7 * x))
  if(scen == "pois") y = rpois(n, exp(0.5 + x))
  if(scen == "poisQuad") y = rpois(n, exp(0.5 + x + 0.8 * x^2))
  if(scen == "poisOD") y = rpois(n, exp(0.5 + x + rnorm(n, sd = 0.5)))
  fit = if(grepl("^pois", scen)) glm(y ~ x, family = poisson) else lm(y ~ x)
  simulateResiduals(fit, seed = FALSE)
}
grid = rbind(expand.grid(scen = c("lm", "lmQuad", "lmHetero", "pois", "poisQuad"), n = 100, rep = 1:300, stringsAsFactors = FALSE),
             expand.grid(scen = c("pois", "poisOD"), n = 200, rep = 1:300, stringsAsFactors = FALSE))
grid$seed = 8e5 + seq_len(nrow(grid))
r1 = runGrid(grid, function(i){
  stopifnot(packageVersion("DHARMa") == "0.5.1")
  set.seed(grid$seed[i]); sim = makeData1(grid$scen[i], grid$n[i])
  qg = suppressWarnings(suppressMessages(testQuantiles(sim, plot = FALSE)$p.value))
  pred = DHARMa:::ensurePredictor(sim, NULL); pred = rank(pred, ties.method = "average"); pred = pred / max(pred)
  c(qgam = qg, scoreBoth(sim$scaledResiduals, pred), dispersion = testDispersion(sim, plot = FALSE)$p.value)
}, libOld, "makeData1")
saveRDS(r1, "185_power.rds")

for(h in list(c("lm", "lmQuad", 100), c("lm", "lmHetero", 100), c("pois", "poisQuad", 100), c("pois", "poisOD", 200))){
  h0 = r1[r1$scen == h[1] & r1$n == h[3], ]; h1 = r1[r1$scen == h[2] & r1$n == h[3], ]
  v = c("qgam", "allJ", "pmJ", "dispersion")
  cat(h[2], "n =", h[3], "\n  raw:          ", round(100 * colMeans(h1[v] <= 0.05), 1),
      "\n  size-adjusted:", round(100 * sapply(v, function(x) sizeAdjusted(h0[[x]], h1[[x]])), 1),
      "\n  H0:           ", round(100 * colMeans(h0[v] <= 0.05), 1), "\n")
}

# ---- 2. Degree 0, conditional and unconditional GLMM residuals ---------------

makeData2 = function(scen, n, gs){
  x = runif(n, -1, 1)
  if(scen == "poisH0"){ y = rpois(n, exp(0.5 + x)); sim = simulateResiduals(glm(y ~ x, family = poisson), seed = FALSE)
  } else if(scen == "poisOD"){ y = rpois(n, exp(0.5 + x + rnorm(n, sd = 0.5))); sim = simulateResiduals(glm(y ~ x, family = poisson), seed = FALSE)
  } else if(scen == "lmH0"){ y = x + rnorm(n); sim = simulateResiduals(lm(y ~ x), seed = FALSE)
  } else if(scen == "lmQuad"){ y = x + 1.5 * x^2 + rnorm(n); sim = simulateResiduals(lm(y ~ x), seed = FALSE)
  } else if(scen == "lmHet"){ y = x + rnorm(n, sd = exp(0.5 * x)); sim = simulateResiduals(lm(y ~ x), seed = FALSE)
  } else { # glmmCond / glmmUncond, gs = observations per group
    g = factor(rep(1:(n %/% gs), length.out = n))
    y = rpois(n, exp(0.5 + x + rnorm(nlevels(g))[g]))
    fit = suppressMessages(suppressWarnings(lme4::glmer(y ~ x + (1|g), family = poisson)))
    sim = simulateResiduals(fit, simulateREs = if(scen == "glmmCond") "conditional" else "unconditional", seed = FALSE)
  }
  pred = DHARMa:::rankTransform(DHARMa:::ensurePredictor(sim, NULL))
  list(sim = sim, res = sim$scaledResiduals, pred = pred)
}
grid = rbind(
  expand.grid(scen = c("poisH0", "poisOD", "lmH0", "lmHet"), n = 200, gs = NA, rep = 1:400, stringsAsFactors = FALSE),
  expand.grid(scen = c("lmH0", "lmQuad"), n = 100, gs = NA, rep = 1:400, stringsAsFactors = FALSE),
  expand.grid(scen = "glmmCond", n = c(500, 2000), gs = c(5, 10, 50), rep = 1:200, stringsAsFactors = FALSE),
  expand.grid(scen = "glmmUncond", n = 1000, gs = c(10, 50), rep = 1:150, stringsAsFactors = FALSE))
grid$seed = 7e5 + seq_len(nrow(grid))
grid = grid[order(-grid$n), ]
r2 = runGrid(grid, function(i){
  t = grid[i, ]; set.seed(t$seed)
  d = makeData2(t$scen, t$n, t$gs)
  sv = scoreVariants(d$res, d$pred)
  ks = testUniformity(d$sim, plot = FALSE)$p.value
  disp = testDispersion(d$sim, plot = FALSE)$p.value
  c(sv, ks = ks, disp = disp, share25 = mean(d$res <= 0.25), share75 = mean(d$res > 0.75))
}, libNew, "makeData2")
saveRDS(r2, "185_degree0.rds")

r2$gs[is.na(r2$gs)] = 0
a = aggregate(cbind(joint = joint <= .05, d0 = d0 <= .05, d1plus = d1plus <= .05, ks = ks <= .05, disp = disp <= .05,
                    sh25 = share25, sh75 = share75) ~ scen + n + gs, data = r2, FUN = mean)
a$reps = aggregate(joint ~ scen + n + gs, r2, length)$joint
print(a, digits = 3)
for(h in list(c("poisH0", "poisOD", 200), c("lmH0", "lmHet", 200), c("lmH0", "lmQuad", 100))){
  h0 = r2[r2$scen == h[1] & r2$n == h[3], ]; h1 = r2[r2$scen == h[2], ]
  cat(h[2], "size-adjusted:", sapply(c("joint", "d0", "d1plus", "ks", "disp"), function(v) round(sizeAdjusted(h0[[v]], h1[[v]]), 3)), "\n")
}

# ---- 3. Mechanism: conditional GLMM residuals --------------------------------

library(DHARMa, lib.loc = libNew)
set.seed(3); n = 20000; gs = 5
x = runif(n, -1, 1); g = factor(rep(1:(n %/% gs), length.out = n)); b = rnorm(nlevels(g))[g]
y = rpois(n, exp(0.5 + x + b))
f = suppressMessages(lme4::glmer(y ~ x + (1|g), family = poisson))
s = simulateResiduals(f, seed = FALSE); r = s$scaledResiduals
cat("Poisson GLMM gs5: share<=.25", mean(r <= .25), " >.75", mean(r > .75), " sd(qnorm)", sd(qnorm(r)), "\n")
mu = fitted(f); bin = cut(mu, quantile(mu, 0:5/5), include.lowest = TRUE)
print(round(tapply(r <= .25, bin, mean), 3)); print(round(tapply(r > .75, bin, mean), 3))
gt = tapply(y, g, sum)[g]; cat("groups with all zeros: share<=.25", mean(r[gt == 0] <= .25), ">.75", mean(r[gt == 0] > .75), "n", sum(gt == 0), "\n")
cat("others: share<=.25", mean(r[gt > 0] <= .25), ">.75", mean(r[gt > 0] > .75), "\n")
# simulation with the true REs (no estimation)
lam = exp(0.5 + x + b); simT = matrix(rpois(n * 250, lam), n)
rT = createDHARMa(simT, y, integerResponse = TRUE, seed = FALSE)$scaledResiduals
cat("true REs: share<=.25", mean(rT <= .25), ">.75", mean(rT > .75), "\n")
# Gaussian LMM, same structure
yl = 0.5 + x + b + rnorm(n); fl = lme4::lmer(yl ~ x + (1|g))
rl = simulateResiduals(fl, seed = FALSE)$scaledResiduals
cat("LMM gs5: share<=.25", mean(rl <= .25), ">.75", mean(rl > .75), " sd(qnorm)", sd(qnorm(rl)), " sigma", sigma(fl), "\n")
# testDispersion() with conditional simulations
set.seed(4)
for(gs in c(5, 50)) {
  o = t(replicate(60, {
    x = runif(2000, -1, 1); g = factor(rep(1:(2000 %/% gs), length.out = 2000))
    y = rpois(2000, exp(0.5 + x + rnorm(nlevels(g))[g]))
    f = suppressMessages(lme4::glmer(y ~ x + (1|g), family = poisson))
    s = simulateResiduals(f, seed = FALSE)
    td = testDispersion(s, plot = FALSE)
    tl = testDispersion(s, plot = FALSE, alternative = "less")
    c(ratio = unname(td$statistic), p2 = td$p.value, pless = tl$p.value)
  }))
  cat("gs", gs, "mean ratio", mean(o[,1]), "range", range(o[,1]), "rej two-sided", mean(o[,2] <= .05), "rej less", mean(o[,3] <= .05), "\n")
}

# ---- 4. Score test details: colours under H0, nRep, grid residuals ------------

# statistic of the joint version (PR #654) for a fixed predictor
setup = function(pred, quantiles = c(.25,.5,.75), maxDegree = 10){
  n = length(pred); m = length(quantiles)
  degree = max(0, min(maxDegree, length(unique(pred)) - 1, n - 2))
  basis = qr.Q(qr(cbind(rep(1, n), if(degree > 0) stats::poly(pred, degree)))); k = ncol(basis)
  cv = outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles); ci = solve(cv)
  function(u){ S = crossprod(basis, outer(u, quantiles, "<=") - rep(quantiles, each = n))
    joint = cumsum(rowSums((S %*% ci) * S))
    single = matrix(apply(S^2, 2, cumsum), nrow = k) / rep(diag(cv), each = k)
    c(min(pchisq(joint, (1:k) * m, lower.tail = FALSE)), apply(matrix(pchisq(single, 1:k, lower.tail = FALSE), nrow = k), 2, min)) }
}
pv = function(obs, ref) (rowSums(ref <= obs) + 1) / (ncol(ref) + 1)
# curve colours vs joint test, iid uniform residuals, n = 200 (reference nRep 1000, seed 123 as in the PR)
set.seed(99); pr = runif(200); st = setup(pr); set.seed(123); ref = replicate(1000, st(runif(200)))
set.seed(11); C = t(replicate(5000, pv(st(runif(200)), ref)))
cat("n=200: joint sig", mean(C[,1] <= .05), " any single sig", mean(apply(C[,2:4] <= .05, 1, any)),
    " single sig & joint n.s.", mean(apply(C[,2:4] <= .05, 1, any) & C[,1] > .05),
    " any Holm sig", mean(apply(C[,2:4], 1, function(p) any(p.adjust(p, "holm") <= .05))), "\n")
# realized joint size for the fixed seed-123 reference, nRep 1000 vs 5000
for(n in c(30, 100, 200, 1000)){ set.seed(99); pr = runif(n); st = setup(pr)
  set.seed(7); fresh = replicate(20000, st(runif(n))[1])
  for(nRep in c(1000, 5000)){ set.seed(123); ref = replicate(nRep, st(runif(n))[1])
    cat("n", n, "nRep", nRep, "size", mean(sapply(fresh, function(o) (sum(ref <= o) + 1)/(nRep + 1)) <= .05), "\n") } }
# residuals on the grid k/nSim (before PR #658, true model), n = 2000
set.seed(99); pr = runif(2000); st = setup(pr); set.seed(123); ref = replicate(1000, st(runif(2000)))
for(nSim in c(50, 250)){ set.seed(13); E = replicate(500, pv(st(sample(0:nSim, 2000, TRUE)/nSim), ref)[1])
  cat("grid nSim", nSim, "rejection", mean(E <= .05), "\n") }

# ---- 5. Test versions and curve colour rules ----------------------------------

makeData5 = function(scen, n){
  x = runif(n, -1, 1)
  if(scen == "lm") y = x + rnorm(n)
  if(scen == "pois") y = rpois(n, exp(0.5 + x))
  if(scen == "bern") y = rbinom(n, 1, plogis(x))
  if(scen == "hetero") y = x + rnorm(n, sd = exp(0.7 * x))           # 0.25 and 0.75 move apart along x
  if(scen == "upperTail"){ z = rnorm(n); y = x + ifelse(z > 0, z * (1 + 1.5 * (x + 1)), z) }  # upper tail widens along x
  if(scen == "quad") y = x + 1.2 * x^2 + rnorm(n)                    # location shift along x (all quantiles)
  if(scen == "poisOD") y = rpois(n, exp(0.5 + x + rnorm(n, sd = 0.5)))
  if(scen == "glmm5"){ g = factor(rep(1:(n %/% 5), length.out = n)); y = rpois(n, exp(0.5 + x + rnorm(nlevels(g))[g]))
    sim = simulateResiduals(suppressMessages(lme4::glmer(y ~ x + (1|g), family = poisson)), seed = FALSE)
    return(list(res = sim$scaledResiduals, pred = DHARMa:::rankTransform(DHARMa:::ensurePredictor(sim, NULL)))) }
  fit = if(scen %in% c("pois", "poisOD")) glm(y ~ x, family = poisson) else if(scen == "bern") glm(y ~ x, family = binomial) else lm(y ~ x)
  sim = simulateResiduals(fit, seed = FALSE)
  list(res = sim$scaledResiduals, pred = DHARMa:::rankTransform(DHARMa:::ensurePredictor(sim, NULL)))
}
grid = rbind(expand.grid(scen = c("lm", "pois", "bern"), n = c(100, 500), rep = 1:400, stringsAsFactors = FALSE),
             expand.grid(scen = c("hetero", "upperTail", "quad", "poisOD"), n = c(100, 500), rep = 1:300, stringsAsFactors = FALSE),
             expand.grid(scen = "glmm5", n = 2000, rep = 1:150, stringsAsFactors = FALSE))
grid$seed = 9e5 + seq_len(nrow(grid))
r5 = runGrid(grid, function(i){
  set.seed(grid$seed[i]); d = makeData5(grid$scen[i], grid$n[i]); scoreBoth(d$res, d$pred)
}, libNew, "makeData5")
saveRDS(r5, "185_colours.rds")

# rejection rates (%) per version: joint test; any / q25 / q50 / q75 red and
# disagreement between title (joint test) and curves for the rules
# raw (per-curve p), gate (red only if the joint test is significant), holm
a = .05
tab = do.call(rbind, lapply(split(r5, list(r5$scen, r5$n), drop = TRUE), function(d){
  out = c(scen = d$scen[1], n = d$n[1], reps = nrow(d))
  for(v in c("all", "d1", "pm")){
    J = d[[paste0(v, "J")]]; P = as.matrix(d[, paste0(v, c("25", "50", "75"))])
    raw = P <= a; gate = raw & (J <= a); holm = t(apply(P, 1, p.adjust, "holm")) <= a
    f = function(M, lab) setNames(c(mean(apply(M, 1, any)), colMeans(M), mean(apply(M, 1, any) != (J <= a))),
                                  paste0(v, ".", lab, c(".any", ".q25", ".q50", ".q75", ".disagree")))
    out = c(out, setNames(mean(J <= a), paste0(v, ".joint")), f(raw, "raw"), f(gate, "gate"), f(holm, "holm"))
  }
  out }))
tab = as.data.frame(tab); num = setdiff(names(tab), "scen"); tab[num] = lapply(tab[num], as.numeric)
tab[grep("[.]", names(tab))] = round(100 * tab[grep("[.]", names(tab))], 1)
for(v in c("all", "d1", "pm")){ cat("\n==", v, "\n"); print(tab[, c("scen", "n", grep(paste0("^", v, "[.](joint|raw|gate|holm)"), names(tab), value = TRUE))], row.names = FALSE) }

# ---- 6. Shapes of deviations: detection, attribution, comparison tests -------
# Planned version of the test (degrees 1..10, permutation null) on residuals with
# known quantile curves, compared with fixed degrees 3 and 6, a Cramer-von Mises
# type test on the cumulated indicators along the predictor, and qgam; plus the
# size in difficult H0 cases with fitted models. Run with libNew (PR #658).
# Seeds per row (1e6 + row), so results do not depend on the number of cores.

# p-values (permutation null) of
#   pmJ, pm25, pm50, pm75: planned test, joint and per quantile (min-p over degrees 1..10)
#   d3, d6:                joint chi2 test over degrees 1..3 and 1..6
#   cvmJ, cvm25, ...:      Cramer-von Mises type statistic of the partial sums of the
#                          centred indicators, ordered by the predictor
shapeTests <- function(res, pred, quantiles = c(.25, .5, .75), maxDegree = 10, nRep = 1000, seed = 123){
  old = .Random.seed; on.exit(assign(".Random.seed", old, envir = .GlobalEnv))
  nm = c("pmJ", "pm25", "pm50", "pm75", "d3", "d6", "cvmJ", "cvm25", "cvm50", "cvm75")
  n = length(res); m = length(quantiles)
  degree = max(0, min(maxDegree, length(unique(pred)) - 1, n - 2))
  while(degree > 0 && inherits(try(stats::poly(pred, degree), silent = TRUE), "try-error")) degree = degree - 1
  I = outer(res, quantiles, "<="); ph = colMeans(I); cv = crossprod(I) / n - outer(ph, ph)
  if(degree == 0 || any(diag(cv) <= 0)) return(setNames(rep(NA, length(nm)), nm))
  basis = qr.Q(qr(cbind(1, stats::poly(pred, degree))))[, -1, drop = FALSE]; k = ncol(basis)
  ci = tryCatch(solve(cv), error = function(e) MASS::ginv(cv)) # singular if two indicators coincide (small n)
  o = order(pred); last = !duplicated(pred[o], fromLast = TRUE)
  stat = function(u){
    C = outer(u, quantiles, "<=") - rep(ph, each = n)
    S = crossprod(basis, C)
    joint = stats::pchisq(cumsum(rowSums((S %*% ci) * S)), (1:k) * m, lower.tail = FALSE)
    single = matrix(apply(S^2, 2, cumsum), nrow = k) / rep(diag(cv), each = k)
    W = apply(C[o, , drop = FALSE], 2, cumsum)[last, , drop = FALSE] / sqrt(n)
    cvm = colMeans(W^2) / diag(cv)
    c(min(joint), apply(matrix(stats::pchisq(single, 1:k, lower.tail = FALSE), nrow = k), 2, min),
      joint[min(3, k)], joint[min(6, k)], -sum(cvm), -cvm) # negative: smaller = more extreme
  }
  obs = stat(res)
  set.seed(seed); sim = replicate(nRep, stat(sample(res)))
  setNames((rowSums(sim <= obs) + 1) / (nRep + 1), nm)
}

# qgam as in testQuantiles() of PR #658: package p-value (intercept and smooth),
# smooth-only p-values, and whether the plotted band (fit +- 1.96 se) excludes q
qgamPart <- function(res, pred, quantiles = c(.25, .5, .75)){
  dat = data.frame(res = res, pred = pred); k = min(length(unique(pred)), 10)
  nd = data.frame(pred = seq(min(pred), max(pred), length.out = 50))
  p = s = vis = rep(NA, 3)
  for(i in seq_along(quantiles)){
    d = dat; d$res = d$res - quantiles[i]
    fit = try(suppressWarnings(suppressMessages({capture.output(f <- qgam::qgam(res ~ s(pred, k = k), data = d, qu = quantiles[i])); f})), silent = TRUE)
    if(inherits(fit, "try-error")) next
    x = summary(fit)
    p[i] = min(p.adjust(c(x$p.table[1, 4], x$s.table[1, 4]), method = "BH")); s[i] = x$s.table[1, 4]
    pr = predict(fit, newdata = nd, se = TRUE); vis[i] = any(abs(pr$fit) > 1.96 * pr$se.fit)
  }
  c(qgamJ = min(p.adjust(p, method = "BH")), qgamS = min(p.adjust(s, method = "BH")),
    setNames(s, c("qgamS25", "qgamS50", "qgamS75")), setNames(vis, c("vis25", "vis50", "vis75")))
}

# residuals with known quantile curves: u = pnorm(mu(x) + s(x) * z), z ~ N(0, 1),
# with scale sLo below and sHi above the median; the q-curve is pnorm(mu + s * qnorm(q))
shapes6 = list( # mu, sLo, sHi; which of the curves 0.25 / 0.5 / 0.75 change along x
  H0        = list(function(x) 0,                        function(x) 1,           function(x) 1,           c(0, 0, 0)),
  shift     = list(function(x) 0.3,                      function(x) 1,           function(x) 1,           c(0, 0, 0)), # parallel shift: not tested
  lin       = list(function(x) 0.4 * x,                  function(x) 1,           function(x) 1,           c(1, 1, 1)),
  quad      = list(function(x) 0.6 * (3 * x^2 - 1) / 2,  function(x) 1,           function(x) 1,           c(1, 1, 1)),
  step      = list(function(x) 0.3 * sign(x),            function(x) 1,           function(x) 1,           c(1, 1, 1)),
  bump      = list(function(x) 1.0 * exp(-(x / 0.1)^2),  function(x) 1,           function(x) 1,           c(1, 1, 1)), # narrow local bump
  sinHF     = list(function(x) 0.5 * sin(5 * pi * x),    function(x) 1,           function(x) 1,           c(1, 1, 1)), # 2.5 periods
  edge      = list(function(x) 0.8 * (x > 0.8),          function(x) 1,           function(x) 1,           c(1, 1, 1)), # only at one end
  spread    = list(function(x) 0,                        function(x) exp(0.5 * x), function(x) exp(0.5 * x), c(1, 0, 1)),
  upperOnly = list(function(x) 0,                        function(x) 1,           function(x) exp(0.8 * x), c(0, 0, 1)))
makeShape6 = function(shape, n, xType){
  x = if(xType == "disc5") sample(-2:2, n, TRUE) / 2 else runif(n, -1, 1)
  sh = shapes6[[shape]]; z = rnorm(n)
  list(res = pnorm(sh[[1]](x) + ifelse(z < 0, sh[[2]](x), sh[[3]](x)) * z), pred = DHARMa:::rankTransform(x))
}
# difficult H0 cases with fitted models
makeFit6 = function(scen, n){
  x = runif(n, -1, 1)
  if(scen == "lm") fit = lm(y ~ x, data = data.frame(x = x, y = x + rnorm(n)))
  if(scen == "pois") fit = glm(y ~ x, family = poisson, data = data.frame(x = x, y = rpois(n, exp(0.5 + x))))
  if(scen == "bern") fit = glm(y ~ x, family = binomial, data = data.frame(x = x, y = rbinom(n, 1, plogis(x))))
  if(scen == "poisDisc"){ x = sample(-2:2, n, TRUE) / 2; fit = glm(y ~ x, family = poisson, data = data.frame(x = x, y = rpois(n, exp(0.5 + x)))) }
  if(scen == "lmSkew"){ x = rexp(n); fit = lm(y ~ x, data = data.frame(x = x, y = x + rnorm(n))) }
  if(scen == "poisGroup"){ g = gl(n / 10, 10); fit = glm(y ~ x, family = poisson, data = data.frame(x = x, y = rpois(n, exp(0.5 + x)))) }
  sim = simulateResiduals(fit, seed = FALSE)
  if(scen == "poisGroup") sim = recalculateResiduals(sim, group = g, seed = FALSE)
  list(res = sim$scaledResiduals, pred = DHARMa:::rankTransform(DHARMa:::ensurePredictor(sim, NULL)))
}
if(!exists("deadline6")) deadline6 = Inf # set e.g. Sys.time() + 8 * 3600 to stop long runs; rows after the deadline are NA

grid = rbind(
  expand.grid(part = "shape", scen = "H0", xType = c("unif", "disc5"), n = c(100, 500), rep = 1:400, stringsAsFactors = FALSE),
  expand.grid(part = "shape", scen = setdiff(names(shapes6), "H0"), xType = "unif", n = c(100, 500), rep = 1:300, stringsAsFactors = FALSE),
  expand.grid(part = "fit", scen = c("lm", "pois"), xType = NA, n = c(10, 20, 30), rep = 1:400, stringsAsFactors = FALSE),
  expand.grid(part = "fit", scen = c("bern"), xType = NA, n = 30, rep = 1:400, stringsAsFactors = FALSE),
  expand.grid(part = "fit", scen = c("poisDisc", "lmSkew"), xType = NA, n = 100, rep = 1:400, stringsAsFactors = FALSE),
  expand.grid(part = "fit", scen = "poisGroup", xType = NA, n = 200, rep = 1:400, stringsAsFactors = FALSE))
grid$seed = 1e6 + seq_len(nrow(grid))
grid$qgam = grid$part == "shape" & (grid$n == 100 | grid$rep <= 100) # qgam is slow: n = 500 only for 100 replicates
r6 = runGrid(grid, function(i){
  t = grid[i, ]
  out = c(rep(NA, 18), 0)
  if(Sys.time() > deadline6) return(out)
  set.seed(t$seed)
  d = if(t$part == "shape") makeShape6(t$scen, t$n, t$xType) else makeFit6(t$scen, t$n)
  st = tryCatch(shapeTests(d$res, d$pred), error = function(e) NULL)
  if(is.null(st)){ out[19] = 1; return(out) } # failed rows are counted in d)
  out[1:10] = st
  if(t$qgam) out[11:18] = qgamPart(d$res, d$pred)
  out
}, libNew, c("shapeTests", "qgamPart", "shapes6", "makeShape6", "makeFit6", "deadline6"))
names(r6)[ncol(grid) + 1:19] = c("pmJ", "pm25", "pm50", "pm75", "d3", "d6", "cvmJ", "cvm25", "cvm50", "cvm75",
                                 "qgamJ", "qgamS", "qgamS25", "qgamS50", "qgamS75", "vis25", "vis50", "vis75", "err")
saveRDS(r6, "185_shapes.rds")

# a) detection (%): raw rejection rates and size-adjusted (vs. H0 with the same n)
s6 = r6[r6$part == "shape" & r6$xType == "unif" & !is.na(r6$pmJ), ]
v = c("pmJ", "d3", "d6", "cvmJ", "qgamS", "qgamJ")
det = do.call(rbind, lapply(split(s6, list(s6$scen, s6$n), drop = TRUE), function(d){
  h0 = s6[s6$scen == "H0" & s6$n == d$n[1], ]
  c(scen = d$scen[1], n = d$n[1], reps = nrow(d), qgamReps = sum(!is.na(d$qgamS)),
    raw = round(100 * colMeans(d[v] <= .05, na.rm = TRUE), 1),
    adj = round(100 * sapply(v, function(x) sizeAdjusted(na.omit(h0[[x]]), na.omit(d[[x]]))), 1))
}))
print(as.data.frame(det), row.names = FALSE)

# b) attribution with the gate rule (red if the curve's p <= 0.05 and the joint test is significant):
#    share of red among the curves that change along x (correct) and among those that do not (wrong)
att = do.call(rbind, lapply(split(s6, list(s6$scen, s6$n), drop = TRUE), function(d){
  truth = shapes6[[d$scen[1]]][[4]] == 1
  red = as.matrix(d[, c("pm25", "pm50", "pm75")]) <= .05 & d$pmJ <= .05
  c(scen = d$scen[1], n = d$n[1], correct = if(any(truth)) round(100 * mean(red[, truth]), 1) else NA,
    wrong = if(any(!truth)) round(100 * mean(red[, !truth]), 1) else NA,
    q25 = round(100 * mean(red[, 1]), 1), q50 = round(100 * mean(red[, 2]), 1), q75 = round(100 * mean(red[, 3]), 1))
}))
print(as.data.frame(att), row.names = FALSE)

# c) agreement between the colour (gate rule) and the plotted qgam band, n = 100, all curves pooled
q6 = s6[s6$n == 100 & !is.na(s6$vis25), ]
red = c(as.matrix(q6[, c("pm25", "pm50", "pm75")]) <= .05 & q6$pmJ <= .05)
vis = c(as.matrix(q6[, c("vis25", "vis50", "vis75")])) == 1
cat("curves:", length(red), " red:", round(100 * mean(red), 1), "%  band excludes q:", round(100 * mean(vis), 1),
    "%  P(band excludes q | red):", round(100 * mean(vis[red]), 1), "%  P(red | band excludes q):", round(100 * mean(red[vis]), 1), "%\n")

# d) size (%) in difficult H0 cases: joint test and any red curve (gate rule)
h6 = r6[r6$part == "fit" | r6$xType %in% "disc5", ]; h6$xType[is.na(h6$xType)] = "unif"
print(do.call(rbind, lapply(split(h6, list(h6$scen, h6$n, h6$xType), drop = TRUE), function(d)
  data.frame(scen = d$scen[1], n = d$n[1], x = d$xType[1], reps = nrow(d), na = sum(is.na(d$pmJ)), err = sum(d$err),
             joint = round(100 * mean(d$pmJ <= .05, na.rm = TRUE), 1), cvm = round(100 * mean(d$cvmJ <= .05, na.rm = TRUE), 1)))), row.names = FALSE)

# e) run time of the planned test for large n
library(DHARMa, lib.loc = libNew)
for(n in c(1e4, 5e4)){ set.seed(1); cat("n =", n, ":", round(system.time(shapeTests(runif(n), runif(n)))[3], 1), "s\n") }

# ---- 7. Level component: does each quantile curve lie at height q? ---------
# Same data as section 6 (same grid and seeds); run after section 6. Level p-values under the uniform null:
#   lvJ: joint chi2 of the counts below q with the theoretical covariance min(q,q') - qq',
#        Monte Carlo null from runif (nRep, seed 123); lv25/50/75: exact binomial test
# Combined with the shape test (section 6) by Bonferroni: p = min(1, 2 * min(level, shape)).
levelTests <- function(res, quantiles = c(.25, .5, .75), nRep = 1000, seed = 123){
  old = .Random.seed; on.exit(assign(".Random.seed", old, envir = .GlobalEnv))
  n = length(res); ci = solve(outer(quantiles, quantiles, pmin) - outer(quantiles, quantiles))
  stat = function(u){ d = colSums(outer(u, quantiles, "<=")) - n * quantiles; -sum((d %*% ci) * d) / n }
  obs = stat(res); set.seed(seed); sim = replicate(nRep, stat(runif(n)))
  cnt = colSums(outer(res, quantiles, "<="))
  c(lvJ = (sum(sim <= obs) + 1) / (nRep + 1),
    setNames(sapply(seq_along(quantiles), function(i) binom.test(cnt[i], n, quantiles[i])$p.value), c("lv25", "lv50", "lv75")))
}
r6b = runGrid(grid, function(i){
  t = grid[i, ]; set.seed(t$seed)
  d = if(t$part == "shape") makeShape6(t$scen, t$n, t$xType) else makeFit6(t$scen, t$n)
  levelTests(d$res)
}, libNew, c("levelTests", "shapes6", "makeShape6", "makeFit6"))
r6 = readRDS("185_shapes.rds"); stopifnot(nrow(r6) == nrow(r6b), all(r6$seed == r6b$seed))
r6 = cbind(r6, r6b[c("lvJ", "lv25", "lv50", "lv75")])
comb = function(a, b) pmin(1, 2 * pmin(a, b))
r6$cJ = comb(r6$pmJ, r6$lvJ); for(q in c("25", "50", "75")) r6[[paste0("c", q)]] = comb(r6[[paste0("pm", q)]], r6[[paste0("lv", q)]])
saveRDS(r6, "185_shapesLevel.rds")

s6 = r6[r6$part == "shape" & r6$xType == "unif" & !is.na(r6$pmJ), ]
v = c("cJ", "pmJ", "lvJ", "cvmJ", "qgamS", "qgamJ")
det = do.call(rbind, lapply(split(s6, list(s6$scen, s6$n), drop = TRUE), function(d){
  h0 = s6[s6$scen == "H0" & s6$n == d$n[1], ]
  c(scen = d$scen[1], n = d$n[1], raw = round(100 * colMeans(d[v] <= .05, na.rm = TRUE), 1),
    adj = round(100 * sapply(v, function(x) sizeAdjusted(na.omit(h0[[x]]), na.omit(d[[x]]))), 1))
}))
print(as.data.frame(det), row.names = FALSE)
att = do.call(rbind, lapply(split(s6, list(s6$scen, s6$n), drop = TRUE), function(d){
  truth = shapes6[[d$scen[1]]][[4]] == 1 | d$scen[1] == "shift"
  red = as.matrix(d[, c("c25", "c50", "c75")]) <= .05 & d$cJ <= .05
  c(scen = d$scen[1], n = d$n[1], correct = if(any(truth)) round(100 * mean(red[, truth]), 1) else NA,
    wrong = if(any(!truth)) round(100 * mean(red[, !truth]), 1) else NA)
}))
print(as.data.frame(att), row.names = FALSE)
h6 = r6[r6$part == "fit" | r6$xType %in% "disc5", ]; h6$xType[is.na(h6$xType)] = "unif"
print(do.call(rbind, lapply(split(h6, list(h6$scen, h6$n, h6$xType), drop = TRUE), function(d)
  data.frame(scen = d$scen[1], n = d$n[1], x = d$xType[1], reps = nrow(d),
             comb = round(100 * mean(d$cJ <= .05, na.rm = TRUE), 1), shape = round(100 * mean(d$pmJ <= .05, na.rm = TRUE), 1),
             level = round(100 * mean(d$lvJ <= .05, na.rm = TRUE), 1)))), row.names = FALSE)

# ---- 8. Combined test (sections 6 and 7) in GLMMs and under overdispersion -----
# Cases of section 2 in which degree 0 rejected often: conditional GLMM residuals
# with few observations per group, and overdispersion (no trend along the predictor).
# Compared with testUniformity() and testDispersion(). Needs makeData2 (section 2),
# shapeTests (section 6) and levelTests (section 7).
grid = rbind(
  expand.grid(scen = c("poisH0", "poisOD"), n = 200, gs = NA, rep = 1:200, stringsAsFactors = FALSE),
  expand.grid(scen = "glmmCond", n = 500, gs = c(5, 10, 50), rep = 1:200, stringsAsFactors = FALSE),
  expand.grid(scen = "glmmCond", n = 2000, gs = c(5, 50), rep = 1:200, stringsAsFactors = FALSE),
  expand.grid(scen = "glmmUncond", n = 1000, gs = 10, rep = 1:200, stringsAsFactors = FALSE))
grid$seed = 8e5 + seq_len(nrow(grid))
r8 = runGrid(grid, function(i){
  t = grid[i, ]; set.seed(t$seed)
  d = makeData2(t$scen, t$n, t$gs)
  st = shapeTests(d$res, d$pred); lv = levelTests(d$res)
  c(st[c("pmJ", "pm25", "pm50", "pm75")], lv, ks = testUniformity(d$sim, plot = FALSE)$p.value,
    disp = testDispersion(d$sim, plot = FALSE)$p.value)
}, libNew, c("makeData2", "shapeTests", "levelTests"))
saveRDS(r8, "185_glmmLevel.rds")
r8$cJ = pmin(1, 2 * pmin(r8$pmJ, r8$lvJ)); r8$gs[is.na(r8$gs)] = 0
r8$anyRed = r8$cJ <= .05 & (pmin(1, 2 * pmin(r8$pm25, r8$lv25)) <= .05 | pmin(1, 2 * pmin(r8$pm50, r8$lv50)) <= .05 | pmin(1, 2 * pmin(r8$pm75, r8$lv75)) <= .05)
a = aggregate(cbind(combined = cJ <= .05, shape = pmJ <= .05, level = lvJ <= .05, anyRed = anyRed, ks = ks <= .05, disp = disp <= .05) ~ scen + n + gs, data = r8, FUN = mean)
a$reps = aggregate(cJ ~ scen + n + gs, r8, length)$cJ
a[4:9] = round(100 * a[4:9], 1); print(a)
