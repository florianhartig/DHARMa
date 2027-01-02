# Issue 663: do the remaining false positives of the default dispersion test for rare events come from the test or from the fit? Same data, fitted with the Laplace approximation and with
# adaptive Gauss-Hermite quadrature (25 points). Random intercept, 100 data sets per setting (seeds 1 to 100). Rscript 663_accurateFit.R <library with DHARMa> <workers>; results in 663.md
# R 4.6.2, lme4 2.1.0, glmmTMB 1.1.15.2, GLMMadaptive 0.9.9
a = commandArgs(TRUE); lib = normalizePath(a[1]); Sys.setenv(OMP_NUM_THREADS = "1")
settings = read.table(header = TRUE, text = "
family      G    m  b0  slope  sd
poisson     1000 2  -3  0      1
poisson     1000 2  -3  0      0.7
poisson     300  2  -4  0      1
binomial2   1000 2  -3  1      0.7
nbinom2     300  3   1  1      0.7")
one = function(i, s, accurate, lib) tryCatch({
  suppressMessages(library(DHARMa, lib.loc = lib)); quiet = function(e) suppressMessages(suppressWarnings(e)); set.seed(i); n = s$G * s$m; g = rep(1:s$G, s$m)
  d = data.frame(g = factor(g), x = runif(n, -1, 1)); eta = s$b0 + s$slope * d$x + rnorm(s$G, sd = s$sd)[g]; f = if(s$slope == 0) y ~ 1 + (1 | g) else y ~ x + (1 | g)
  d$y = switch(s$family, poisson = rpois(n, exp(eta)), binomial2 = rbinom(n, 2, plogis(eta)), nbinom2 = rnbinom(n, mu = exp(eta), size = 0.3))
  m = quiet(switch(s$family, poisson = lme4::glmer(f, d, poisson, nAGQ = if(accurate) 25 else 1), binomial2 = lme4::glmer(cbind(y, 2 - y) ~ x + (1 | g), d, binomial, nAGQ = if(accurate) 25 else 1),
    nbinom2 = if(accurate) GLMMadaptive::mixed_model(y ~ x, ~ 1 | g, d, GLMMadaptive::negative.binomial(), nAGQ = 25) else glmmTMB::glmmTMB(f, d, family = glmmTMB::nbinom2())))
  sd = if(inherits(m, "glmmTMB")) sqrt(glmmTMB::VarCorr(m)$cond$g[1]) else if(inherits(m, "MixMod")) sqrt(m$D[1]) else sqrt(lme4::VarCorr(m)$g[1])
  t = quiet(testDispersion(simulateResiduals(m), plot = FALSE)); c(t$statistic[[1]], t$p.value, sd)
}, error = function(e) rep(NA_real_, 3))
cl = parallel::makePSOCKcluster(as.integer(a[2]))
for(j in seq_len(nrow(settings))) for(accurate in c(FALSE, TRUE)){
  z = na.omit(do.call(rbind, parallel::parLapplyLB(cl, 1:100, one, settings[j, ], accurate, lib)))
  cat(unlist(settings[j, ]), if(accurate) "quadrature" else "Laplace", sprintf("n %d, ratio %.2f, over %.0f %%, under %.0f %%, estimated RE SD %.2f\n", nrow(z), median(z[, 1]), 100 * mean(z[, 2] <= 0.05 & z[, 1] > 1), 100 * mean(z[, 2] <= 0.05 & z[, 1] < 1), median(z[, 3])))
}
parallel::stopCluster(cl)
