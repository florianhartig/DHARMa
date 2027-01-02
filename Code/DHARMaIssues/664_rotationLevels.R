# Issue #664: type I error of autocorrelation tests on rotated residuals of correct Poisson models, by latent variance and sample size
#
# Correct Poisson GLMMs (mean count 5) with one latent process of SD 0.5 or 1 per data set, n = 100 or 200, ML and REML fits:
#   time       ar1(), correlation 0.8 per step, testTemporalAutocorrelation() (Durbin-Watson; LB = Ljung-Box, lag 10, fitdf 1)
#   space      exp(), range 0.2 in the unit square, testSpatialAutocorrelation()
#   phylogeny  propto(), random coalescent trees, testPhylogeneticAutocorrelation()
# simulateResiduals(simulateREs = "unconditional") with 1000 simulations. Fits with a non-zero convergence code or an error are excluded.
# Small counts and tests with a bootstrap: see 664.R, 664_rotationPoisson.R and 664_bootstrap.R.
#
# Run from the repository root: Rscript Code/DHARMaIssues/664_rotationLevels.R <data sets> <workers> <output file> [<library with DHARMa>]
# Seeds 1 to <data sets> in each setting, so the settings are not independent (e.g. ML and REML fits use the same data).
#
# Results (500 data sets per setting, R 4.6.2 on macOS, glmmTMB 1.1.15.2; DHARMa 0.6.0 plus the changes of PR #690, REML fits with the corrected mean
# in getResponseCovariance(), PR #711; 25 minutes with 15 workers). 27 of 12000 fits without result, all REML and spatial: 21 without
# convergence, 6 errors (NaN in the simulations or the covariance). Rejected at 5 % (standard error at most 2), n = 100 / n = 200:
#
#                    autocorrelation test                                  testUniformity()
#              SD    ML fitted    ML estim.    REML fitted  REML estim.    ML fitted    ML estim.    REML fitted  REML estim.
# time         0.5    2.4 / 2.8    2.8 / 2.0    2.6 / 3.4    2.4 / 4.2      0.0 / 0.0    0.0 / 0.0    0.0 / 0.2    0.0 / 0.6
# time, LB     0.5    6.0 / 7.2    6.4 / 7.2    6.6 / 7.6    7.8 / 7.8
# space        0.5    3.2 / 4.6    4.2 / 3.6    4.1 / 5.0    3.1 / 5.2      0.4 / 1.2    1.6 / 0.6    1.9 / 4.0    2.3 / 2.0
# phylogeny    0.5    4.4 / 6.2    5.2 / 6.4    4.0 / 6.4    4.6 / 5.8      2.4 / 6.6    2.4 / 5.4    1.8 / 6.6    2.0 / 4.8
# time         1      8.4 / 15.2   8.2 / 9.0   13.0 / 21.0   8.4 / 11.8     0.0 / 0.0    0.2 / 0.6    0.0 / 0.2    0.0 / 1.2
# time, LB     1     11.2 / 17.2  12.4 / 14.4  14.8 / 20.2  12.8 / 15.0
# space        1      7.8 / 10.4   4.8 / 6.4    8.9 / 13.0   4.9 / 9.4      5.6 / 8.8    4.0 / 9.4    6.5 / 13.8   6.1 / 13.8
# phylogeny    1     10.6 / 15.0   7.4 / 7.2   12.0 / 18.8   9.2 / 9.8     10.4 / 21.2   7.0 / 14.6   8.6 / 20.2   6.6 / 14.8
#
# Result:
# - SD 0.5: the Durbin-Watson and Moran's I tests are close to or below the nominal level.
# - SD 1, "fitted": both reject correct models too often, more often with 200 observations. "estimated" is closer to the nominal level, except for
#   AR1 with ML and n = 100 (no difference), but still rejects 8-12 % of the AR1 models.
# - The Ljung-Box test rejects too often in all settings with SD 1 and slightly too often with SD 0.5; "estimated" does not clearly improve this.
# - Uniformity: too many rejections with SD 1 for the phylogenetic and, with n = 200, the spatial models, with both rotations; not for AR1.
# This is described in the help of getResponseCovariance() and in the vignette on covariance structures.
# Not covered: larger data sets, other families, correlations and ranges, power. "estimated" has 10 (n = 100) or 5 (n = 200) simulations per observation.

a = commandArgs(TRUE); nData = as.integer(a[1]); workers = as.integer(a[2]); file = a[3]
Sys.setenv(OMP_NUM_THREADS = "1")

one = function(job, lib){
  suppressMessages({library(DHARMa, lib.loc = lib); library(glmmTMB)})
  q = function(e) suppressMessages(suppressWarnings(e))
  set.seed(job$seed)
  n = job$n; x = rnorm(n); g = factor(rep(1, n))
  if(job$type == "time"){
    C = 0.8^abs(outer(1:n, 1:n, "-")); pos = factor(1:n); term = "ar1(0 + pos | g)"
  } else if(job$type == "space"){
    xy = cbind(runif(n), runif(n)); C = exp(-as.matrix(dist(xy)) / 0.2); pos = numFactor(xy); term = "exp(0 + pos | g)"
  } else {
    tree = ape::rcoal(n); C = ape::vcv(tree); C = C / max(C); pos = factor(tree$tip.label, levels = tree$tip.label); term = "propto(0 + pos | g, C)"
  }
  latent = job$sd * drop(t(chol(C + 1e-6 * diag(n))) %*% rnorm(n))
  d = data.frame(y = rpois(n, exp(log(5) - job$sd^2 / 2 + latent)), x, pos, g)
  fit = q(glmmTMB(as.formula(paste("y ~ x +", term)), data = d, family = poisson, REML = job$REML))
  if(fit$fit$convergence != 0) stop("no convergence")
  do.call(rbind, lapply(c("fitted", "estimated"), function(rotation){
    res = q(simulateResiduals(fit, n = 1000, simulateREs = "unconditional", rotation = rotation, seed = FALSE))
    auto = q(switch(job$type,
      time = testTemporalAutocorrelation(res, time = 1:n, plot = FALSE),
      space = testSpatialAutocorrelation(res, x = xy[, 1], y = xy[, 2], plot = FALSE),
      phylogeny = testPhylogeneticAutocorrelation(res, tree = tree)))
    ljungBox = if(job$type == "time") q(testTemporalAutocorrelation(res, time = 1:n, plot = FALSE, type = "Ljung-Box", lag = 10, fitdf = 1))$p.value else NA
    data.frame(job, rotation, autocorrelation = auto$p.value, ljungBox, uniformity = testUniformity(res, plot = FALSE)$p.value)
  }))
}

jobs = expand.grid(seed = seq_len(nData), type = c("time", "space", "phylogeny"), n = c(100, 200), sd = c(0.5, 1), REML = c(FALSE, TRUE), stringsAsFactors = FALSE)
cl = parallel::makePSOCKcluster(workers)
result = parallel::clusterApplyLB(cl, split(jobs, seq_len(nrow(jobs))), function(job, one, lib) tryCatch(one(job, lib), error = function(e) conditionMessage(e)),
                                  one = one, lib = if(is.na(a[4])) NULL else a[4])
parallel::stopCluster(cl)
errors = substr(unlist(Filter(is.character, result)), 1, 80)
cat("errors:", length(errors), "\n"); print(table(errors))
result = do.call(rbind, Filter(is.data.frame, result))
write.csv(result, file, row.names = FALSE)
print(aggregate(cbind(autocorrelation, ljungBox, uniformity) ~ type + n + sd + REML + rotation, result, na.action = na.pass,
                FUN = function(p) if(all(is.na(p))) NA else round(100 * mean(p <= 0.05), 1)))
print(aggregate(uniformity ~ type + n + sd + REML, subset(result, rotation == "fitted"), length)) # data sets with a result
print(R.version.string); print(packageVersion("glmmTMB"))
