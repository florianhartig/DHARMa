# Default dispersion test of DHARMa 0.6.0 and 0.5.1 (recalculated as in 663_families.R) for correct NB2 and Gamma GLMMs with 50 and 250 observations per RE group (#707); same models and seeds as 663_families.R, but with less memory
# Run: Rscript 707_manyObservations.R <library with DHARMa 0.6.0> <workers> <data sets per setting> [rows of settings]; writes 707_manyObservations.rds to the working directory
# DHARMa 0.6.0 (038eda7), glmmTMB 1.1.15.2, R 4.6.2, macOS; seeds 1 to nSets, 250 simulations; results in 663.md for 200 data sets (52 minutes with 10 workers, 47 GB)
# The seed of the simulations is set directly before getSimulations(), so the simulated values differ from those of simulateResiduals(), which first draws a seed for the randomization; the test is the same.
a = commandArgs(TRUE); L = normalizePath(a[1]); W = as.integer(a[2]); N = as.integer(a[3]); library(parallel)
s = expand.grid(fam = c("nbinom2", "Gamma"), G = c(100, 300, 1000), m = c(50, 250), stringsAsFactors = FALSE)
if(length(a) > 3) s = s[eval(parse(text = a[4])), ]
run = function(i, s) tryCatch({
  set.seed(i); nb = s$fam == "nbinom2"
  d = data.frame(g = factor(rep(seq_len(s$G), each = s$m)), x = runif(s$m * s$G, -1, 1)); n = nrow(d)
  e = exp(if(nb) 1.5 + d$x + rnorm(s$G, sd = .5)[d$g] else 1 + d$x + rnorm(s$G, sd = .5)[d$g])
  d$y = if(nb) rnbinom(n, mu = e, size = 2) else rgamma(n, shape = 2, rate = 2 / e)
  M = suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), data = d, family = if(nb) glmmTMB::nbinom2() else Gamma("log")))
  set.seed(123); S = DHARMa::getSimulations(M, nsim = 250); f = DHARMa::getFittedResponse(M); mb = (d$y + rowSums(S)) / 251
  test = function(centre) { v = c(var(d$y - centre), vapply(1:250, function(k) var(S[, k] - centre), 1)); b = v[-1]; v = v[1]; c(v / mean(b), min(1, 2 * min(sum(b >= v) + 1, sum(b <= v) + 1) / 251)) }
  r = c(test((f + mb) / 2), test(f)); rm(S); gc(); r
}, error = function(e) rep(NA_real_, 4))
cl = makeCluster(W); clusterExport(cl, "L"); invisible(clusterEvalQ(cl, {.libPaths(c(L, .libPaths())); library(DHARMa); NULL})); res = list()
for(j in seq_len(nrow(s))) { t0 = Sys.time(); r = parSapplyLB(cl, seq_len(N), run, s = s[j, ]); res[[j]] = r; r = r[, !is.na(r[1, ]), drop = FALSE]
  cat(sprintf("%-8s m %3d G %4d | new %.3f %5.1f/%4.1f | 0.5.1 %.3f %5.1f/%4.1f | n %d | %.0f s\n", s$fam[j], as.integer(s$m[j]), as.integer(s$G[j]), mean(r[1, ]), 100 * mean(r[2, ] < .05 & r[1, ] > 1), 100 * mean(r[2, ] < .05 & r[1, ] < 1),
    mean(r[3, ]), 100 * mean(r[4, ] < .05 & r[3, ] > 1), 100 * mean(r[4, ] < .05 & r[3, ] < 1), ncol(r), as.numeric(difftime(Sys.time(), t0, units = "secs")))); saveRDS(list(s, res), "707_manyObservations.rds") }
stopCluster(cl)
