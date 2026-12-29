# ROC comparison (#663, #707) of the default dispersion test of DHARMa 0.6.0 with the test of 0.5.1, unconditional simulations and partialRefit, on the same data sets (glmmTMB)
# Run: Rscript 663_roc.R <library with DHARMa 0.6.0> <workers> <data sets per cell>; writes roc.rds to the working directory
# DHARMa 0.6.0 (code of testDispersion() as in 038eda7), glmmTMB 1.1.15.2, R 4.6.2, macOS; seeds 2 * i + (0 for correct models, 1 for the alternative); results in 663.md for 300 data sets per cell (about 1 hour with 16 workers)
# Alternatives: observation-level noise with SD od; underdispersion: binomial counts with about twice the mean as size, fitted as Poisson
# Output per test: AUC, power (%) at 5 % false positives, (% flagged in the direction of the alternative for correct models / for the alternative, two-sided test at 0.05)
a = commandArgs(TRUE); L = normalizePath(a[1]); W = as.integer(a[2]); N = as.integer(a[3])
library(parallel)
s = data.frame(fam = c("poisson","poisson","binomial10","nbinom2","Gamma","poisson","poisson"), b0 = c(1.5, 0, 0, 1.5, 1, 1.5, 0), sd = c(.5, .5, 1, .5, .5, .5, .5),
               alt = c("over","over","over","over","over","under","under"), od = c(.3, .5, .3, .7, .7, NA, NA))
s = rbind(cbind(s, m = 3, G = 100), cbind(s, m = 10, G = 100), cbind(s, m = 3, G = 1000))
run = function(i, s, H1) tryCatch({
  set.seed(2 * i + H1)
  d = data.frame(g = factor(rep(seq_len(s$G), each = s$m)), x = runif(s$m * s$G, -1, 1)); n = nrow(d)
  eta = s$b0 + d$x + rnorm(s$G, sd = s$sd)[d$g]; if(H1 && s$alt == "over") eta = eta + rnorm(n, sd = s$od)
  p = plogis(eta); e = exp(eta); K = pmax(1, ceiling(2 * e)) # underdispersion: binomial with about twice the mean as size
  d$y = if(H1 && s$alt == "under") rbinom(n, K, e / K) else switch(s$fam, binomial10 = rbinom(n, 10, p), poisson = rpois(n, e), nbinom2 = rnbinom(n, mu = e, size = 2), Gamma = rgamma(n, shape = 2, rate = 2 / e))
  fam = switch(s$fam, binomial10 = binomial(), poisson = poisson(), nbinom2 = glmmTMB::nbinom2(), Gamma = Gamma("log"))
  M = suppressWarnings(glmmTMB::glmmTMB(if(s$fam == "binomial10") cbind(y, 10 - y) ~ x + (1 | g) else y ~ x + (1 | g), data = d, family = fam))
  z = function(v, b) c(sum(b >= v) + 1, sum(b <= v) + 1, (v - mean(b)) / sd(b)) / c(length(b) + 1, length(b) + 1, 1) # one-sided p-values, standardised statistic
  test = function(o, centre) { v = apply(cbind(o$observedResponse, o$simulatedResponse) - centre, 2, var); z(v[1], v[-1]) }
  o = DHARMa::simulateResiduals(M, n = 250); u = DHARMa::simulateResiduals(M, n = 250, simulateREs = "unconditional"); f = o$fittedPredictedResponse
  part = if(s$G == 100) { q = DHARMa:::getPartialRefitPearson(o); z(sum(q$observed^2), colSums(q$simulated^2)) } else rep(NA, 3)
  c(test(o, (f + rowMeans(cbind(o$observedResponse, o$simulatedResponse))) / 2), test(o, f), test(u, u$fittedPredictedResponse), part)
}, error = function(e) rep(NA_real_, 12))
cl = makeCluster(W); clusterExport(cl, "L"); invisible(clusterEvalQ(cl, {.libPaths(c(L, .libPaths())); library(DHARMa); NULL}))
auc = function(a, b) mean(outer(b, a, function(x, y) (x > y) + .5 * (x == y)))
out = list()
for(j in seq_len(nrow(s))) {
  r = lapply(0:1, function(h) parSapplyLB(cl, seq_len(N), run, s = s[j, ], H1 = h)); out[[j]] = r; under = s$alt[j] == "under"; txt = c()
  for(t in 0:3) { k = 3 * t + 3; A = r[[1]][k, ]; B = r[[2]][k, ]; if(all(is.na(A))) next; if(under) {A = -A; B = -B}; A = A[!is.na(A)]; B = B[!is.na(B)]
    q = 3 * t + 1 + under; txt = c(txt, sprintf("%s %.2f %3.0f (%3.0f/%3.0f)", c("new", "old", "unc", "part")[t + 1], auc(A, B), 100 * mean(B > quantile(A, .95)), 100 * mean(r[[1]][q, ] < .025, na.rm = TRUE), 100 * mean(r[[2]][q, ] < .025, na.rm = TRUE))) }
  cat(sprintf("%-10s %-5s b0 %.1f m %2d G %4d n %d |", s$fam[j], s$alt[j], s$b0[j], as.integer(s$m[j]), as.integer(s$G[j]), sum(!is.na(r[[1]][1, ]))), paste(txt, collapse = " | "), "\n")
  saveRDS(list(s, out), "roc.rds")
}
stopCluster(cl); sessionInfo()
