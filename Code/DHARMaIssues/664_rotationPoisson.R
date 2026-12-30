# Issue #664: type I error of tests on rotated residuals of correct phylogenetic Poisson models
# Poisson GLMM with propto() (random coalescent tree, 100 species, latent SD 1), simulateREs = "unconditional", rotation = "fitted"
# Run from the repository root: Rscript Code/DHARMaIssues/664_rotationPoisson.R 200 [REML]; seeds 1-200 for each mean count
# DHARMa 0.6.0 (ML: 8be81c0; REML: with the corrected mean for REML fits in getResponseCovariance(), glmmTMB issue 983), glmmTMB 1.1.15.2, R 4.6.2, Windows 11; 12-20 minutes per run with 200 data sets on one core
#
# Rejection rates in % (alpha = 0.05, 200 data sets; standard error 1.5 at a rate of 5 %, 3.5 at 40 %)
#             mean  uniformity  dispersion  outliers  spatial  phylogenetic
# ML             1        41.5         0.5       0.5     13.0          11.5
# ML             5         8.5         0.0       1.0      9.0           9.5
# ML            50        12.0         0.0       0.0      9.0           8.0
# REML           1        32.0         0.0       0.0     12.0          12.0
# REML           5         8.0         0.0       0.5     10.5          11.0
# REML          50        12.5         0.0       0.0      8.5           8.0
#
# REML before the correction, phylogenetic: 13.0 / 15.5 / 13.0 (mean 1 / 5 / 50)
# spatial = testSpatialAutocorrelation() with distances 1 - C (+ 0.001), i.e. a second Moran's I on the same phylogeny.
# Small p-values are also too frequent for a mean count of 1 (ML): testUniformity() gave p <= 0.01 in 26 % and p <= 0.001 in 15 %
# of the data sets, the two autocorrelation tests p <= 0.01 in 6-7 % and p <= 0.001 in 5-6 %.
# Some fits at a mean count of 1 estimate a phylogenetic variance of about 0 without a convergence error; they are included.
#
# Result: rejection rates of the uniformity and autocorrelation tests are too high, for small counts in particular testUniformity().
# This is described in the help of getResponseCovariance() and in the vignette on covariance structures.

a = commandArgs(TRUE); REML = isTRUE(a[2] == "REML")
suppressMessages({library(DHARMa); library(glmmTMB)})
cat("DHARMa", as.character(packageVersion("DHARMa")), "glmmTMB", as.character(packageVersion("glmmTMB")), "\n")
q = function(e) suppressMessages(suppressWarnings(e)); n = 100
one = function(seed, mu) { set.seed(seed)
  tree = ape::rcoal(n); C = ape::vcv(tree); C = C / max(C); x = rnorm(n)
  sp = factor(tree$tip.label, levels = tree$tip.label)
  d = data.frame(x, sp, g = factor(1), y = rpois(n, exp(log(mu) - .5 + drop(t(chol(C + 1e-6 * diag(n))) %*% rnorm(n)))))
  m = q(glmmTMB(y ~ x + propto(0 + sp | g, C), d, family = poisson, REML = REML)); if (m$fit$convergence != 0) return(rep(NA, 5))
  s = q(simulateResiduals(m, n = 1000, simulateREs = "unconditional", rotation = "fitted"))
  D = 1 - C + 1e-3 * (1 - diag(n))
  c(unif = testUniformity(s, plot = FALSE)$p.value, disp = q(testDispersion(s, plot = FALSE))$p.value,
    outl = q(testOutliers(s, plot = FALSE))$p.value,
    spatial = q(testSpatialAutocorrelation(s, distMat = D, plot = FALSE))$p.value,
    phylo = q(testPhylogeneticAutocorrelation(s, tree = tree))$p.value) }
for (mu in c(5, 1, 50)) { t0 = Sys.time()
  r = t(sapply(seq_len(as.integer(a[1])), function(i) tryCatch(one(i, mu), error = function(e) {cat(conditionMessage(e), "\n"); rep(NA, 5)})))
  cat("mean", mu, "valid", sum(!is.na(r[, 1])), "min", round(difftime(Sys.time(), t0, units = "mins"), 1), "\n"); print(round(100 * sapply(c(.05, .01, .001), function(alpha) colMeans(r <= alpha, na.rm = TRUE)), 1)) }
