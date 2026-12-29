# Default dispersion test (#663) of DHARMa 0.6.0, compared with 0.5.1 and with unconditional simulations, on the same data sets of correct GLMMs of several families (glmmTMB).
# Run: Rscript 663_families.R <library with DHARMa 0.6.0> <workers> <data sets per setting> [rows of settings]; writes compare.csv to the working directory
# DHARMa 0.6.0 (038eda7), glmmTMB 1.1.15.2, R 4.6.2, macOS; seeds 1 to nSets, 250 simulations; results in 663.md for 200 data sets (11 minutes with 16 workers)
# The test of 0.5.1 (spread around the population-level fitted values) is recalculated here; it gives the ratio of the released package 0.5.1 and p-values that differ by less than 0.01, because the p-value (b + 1) / (nSim + 1) of 0.6.0 is used for all tests.
a = commandArgs(TRUE); L = normalizePath(a[1]); W = as.integer(a[2]); N = as.integer(a[3])
library(parallel)
s = data.frame(fam = c("gaussian","poisson","poisson","nbinom2","nbinom2","Gamma","beta","binomial10","nbinom2","Gamma","poisson","poisson"),
               b0  = c(0, 1.5, 0, 1.5, 1.5, 1, 0, 0, 1.5, 1, 1.5, 1.5),
               sd  = c(1, 1, 0.5, 0.5, 1, 0.5, 1, 1, 0.5, 0.5, 0.5, 0.5),
               m   = c(3, 3, 3, 3, 3, 3, 3, 3, 10, 10, 3, 10))
s = do.call(rbind, lapply(c(20, 100, 300, 1000, 2000), function(G) cbind(s, G = G)))
s = rbind(s, data.frame(fam = "nbinom1", b0 = 1.5, sd = 0.5, m = 3, G = c(100, 300, 1000)), data.frame(fam = c("nbinom2", "Gamma"), b0 = c(1.5, 1), sd = 0.5, m = rep(c(50, 250), each = 2), G = 300)) # rows 61-67
if(length(a) > 3) s = s[eval(parse(text = a[4])), ]
run = function(i, s) tryCatch({
  set.seed(i)
  d = data.frame(g = factor(rep(seq_len(s$G), each = s$m)), x = runif(s$m * s$G, -1, 1)); n = nrow(d)
  eta = s$b0 + d$x + rnorm(s$G, sd = s$sd)[d$g]; p = plogis(eta); e = exp(eta)
  d$y = switch(s$fam, binomial10 = rbinom(n, 10, p), gaussian = rnorm(n, eta), poisson = rpois(n, e),
    nbinom1 = rnbinom(n, mu = e, size = e / 2), nbinom2 = rnbinom(n, mu = e, size = 2), Gamma = rgamma(n, shape = 2, rate = 2 / e), beta = pmin(pmax(rbeta(n, 5 * p, 5 * (1 - p)), 1e-6), 1 - 1e-6))
  fam = switch(s$fam, binomial10 = binomial(), gaussian = gaussian(), poisson = poisson(), nbinom1 = glmmTMB::nbinom1(), nbinom2 = glmmTMB::nbinom2(), Gamma = Gamma("log"), beta = glmmTMB::beta_family())
  M = suppressWarnings(glmmTMB::glmmTMB(if(s$fam == "binomial10") cbind(y, 10 - y) ~ x + (1 | g) else y ~ x + (1 | g), data = d, family = fam))
  test = function(o, centre) {
    v = apply(cbind(o$observedResponse, o$simulatedResponse) - centre, 2, var); b = v[-1]; v = v[1]; k = length(b) + 1
    c(v / mean(b), min(1, 2 * min(sum(b >= v) + 1, sum(b <= v) + 1) / k))
  }
  o = DHARMa::simulateResiduals(M, n = 250); u = DHARMa::simulateResiduals(M, n = 250, simulateREs = "unconditional")
  t = DHARMa::testDispersion(o, plot = FALSE); f = o$fittedPredictedResponse
  new = test(o, (f + rowMeans(cbind(o$observedResponse, o$simulatedResponse))) / 2)
  c(t$statistic, t$p.value, test(o, f), test(u, u$fittedPredictedResponse), max(abs(new - c(t$statistic, t$p.value))))
}, error = function(e) rep(NA_real_, 7))
cl = makeCluster(W); clusterExport(cl, "L"); invisible(clusterEvalQ(cl, {.libPaths(c(L, .libPaths())); library(DHARMa); NULL}))
res = NULL
for(j in seq_len(nrow(s))) {
  r = parSapplyLB(cl, seq_len(N), run, s = s[j, ]); r = r[, !is.na(r[1, ]), drop = FALSE]
  z = function(k) c(mean(r[k, ]), 100 * mean(r[k + 1, ] < .05 & r[k, ] > 1), 100 * mean(r[k + 1, ] < .05 & r[k, ] < 1))
  res = rbind(res, data.frame(s[j, ], new = round(t(z(1)), 3), old = round(t(z(3)), 3), uncond = round(t(z(5)), 3), n = ncol(r), maxDiff = signif(max(r[7, ]), 1)))
  cat(sprintf("%-10s b0 %.1f sd %.1f m %2d G %4d | new %.3f %5.1f/%5.1f | 0.5.1 %.3f %5.1f/%5.1f | uncond %.3f %5.1f/%5.1f | n %d diff %.0e\n", s$fam[j], s$b0[j], s$sd[j], s$m[j], as.integer(s$G[j]),
    z(1)[1], z(1)[2], z(1)[3], z(3)[1], z(3)[2], z(3)[3], z(5)[1], z(5)[2], z(5)[3], ncol(r), max(r[7, ])))
}
write.csv(res, "compare.csv", row.names = FALSE); stopCluster(cl)
