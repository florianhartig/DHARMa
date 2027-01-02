# Issue #664: does a parametric bootstrap calibrate tests on rotated residuals, also for small counts?
#
# Compares, for the same data sets, the p-values of tests on rotated residuals ("fitted", 250 simulations;
# "estimated", 1000 simulations) with bootstrap p-values: new data are simulated from the fitted model, the model
# is refitted, and the residuals of each refit are rotated with its own fitted covariance.
# Same procedure as DHARMa:::testRotatedBootstrap(), written out here so that all tests use the same refits.
#
# Run: Rscript Code/DHARMaIssues/664_bootstrap.R <data sets> <workers> <refits> <output file>
# Data set i uses seed i in every setting, so the settings are not independent (e.g. same trees for both mean counts).
#
# DHARMa 0.6.0 plus the changes of PR #690, glmmTMB 1.1.15.2, ape 5.8.1, R 4.6.2, Windows 11
# 400 data sets per setting (n = 100), 39 refits, 12 workers: about 95 minutes
#
# Rejection rates in % (p <= 0.05; standard error 1.1 at a rate of 5 %, 1.9 at 17 %)
#                                            fitted  estimated  bootstrap
# Correct models (should be 5)
#   Poisson phylo, mean 1   Moran's I          13.2       4.8        4.0
#                           uniformity         36.2      12.8        4.0
#   Poisson phylo, mean 5   Moran's I           6.0       5.2        2.2
#                           uniformity         10.8       8.8        4.0
#   Poisson AR1, mean 1     Durbin-Watson      13.5       2.8        3.2
#                           Ljung-Box          15.2       6.8        3.5
#                           uniformity          0.0       0.0        5.2
#   Gaussian AR1            Durbin-Watson       0.0       0.0        3.5
#                           Ljung-Box           6.5       5.8        7.0
#                           uniformity          0.0       0.2        4.8
# Wrong models (true AR2, fitted as AR1; should be high)
#   Poisson AR2, mean 1     Durbin-Watson      20.8      10.0        5.8
#                           Ljung-Box          18.0      11.2        6.0
#                           uniformity          0.5       0.2        2.8
#   Gaussian AR2            Durbin-Watson       2.8       2.5       17.5
#                           Ljung-Box          16.5      15.8       18.2
#                           uniformity          0.2       0.0        6.8
#
# No refit failed. 71 of the 2400 data sets have refits that did not converge (39 of 400 for Poisson AR2; at most 6 of 39 refits).
#
# Result:
# - The bootstrap removes the excess of rejections for small counts, and the lack of rejections of the Durbin-Watson
#   (Gaussian AR1) and uniformity tests (both AR1 models). Overall it is slightly conservative (4.2 % over the ten tests of
#   correct models), most clearly for Moran's I at a mean count of 5 (2.2 %).
# - Autocorrelation tests without refits: Moran's I with "estimated" is close to 5 %, and the Ljung-Box test has about the
#   same rates as with the bootstrap for the Gaussian models. The Durbin-Watson test needs the bootstrap to detect the Gaussian
#   AR2 model. The power for this model is low with all variants (at most 18 %).
# - The uniformity test rejects too often in the phylogenetic models also with "estimated"; only the bootstrap corrects this.
# - For counts with a mean of 1, the bootstrap hardly detects the wrong AR2 model (6 %; correct model 3-4 %). As it uses the
#   same statistics as "fitted", the higher rates of "fitted" are mostly false positives. The Durbin-Watson test with
#   "estimated" rejects the wrong model somewhat more often (10.0 %; correct model 2.8 %), without refits.
# - Costs: on average 21 s (AR) and 42 s (phylogenetic) per data set for all three variants together, with 12 workers running.
# Not covered: other sample sizes, spatial models, wrong phylogenetic models, bootstrap with rotation = "estimated".

a = commandArgs(TRUE); nData = as.integer(a[1]); workers = as.integer(a[2]); nBoot = as.integer(a[3]); file = a[4]
Sys.setenv(OMP_NUM_THREADS = "1")

one = function(job, nBoot){
  suppressMessages({library(DHARMa); library(glmmTMB)})
  q = function(e) suppressMessages(suppressWarnings(e))
  start = proc.time()[["elapsed"]]
  set.seed(job$seed)
  n = 100
  x = runif(n, -1, 1)
  if(job$type == "phylo"){ # similar to 664_rotationPoisson.R
    tree = ape::rcoal(n); C = ape::vcv(tree); C = C / max(C)
    latent = drop(t(chol(C + 1e-6 * diag(n))) %*% rnorm(n))
    d = data.frame(x, g = factor(1), sp = factor(tree$tip.label, levels = tree$tip.label), y = rpois(n, exp(log(job$mu) - 0.5 + latent)))
    fit = q(glmmTMB(y ~ x + propto(0 + sp | g, C), data = d, family = poisson))
    tests = function(r) list(moran = q(testPhylogeneticAutocorrelation(r, tree = tree)), unif = testUniformity(r, plot = FALSE))
  } else { # true AR1 (0.7) or AR2 (0.3, 0.5) process with variance 1, fitted as AR1
    ar = if(job$type == "ar1") 0.7 else c(0.3, 0.5)
    latent = as.numeric(arima.sim(list(ar = ar), n))
    latent = latent / sqrt(if(job$type == "ar1") 1 / (1 - 0.49) else 0.5 / (1.5 * (0.5^2 - 0.3^2)))
    d = data.frame(x, time = 1:n, times = factor(1:n), g = factor(1))
    d$y = if(is.na(job$mu)) x + latent + rnorm(n, sd = 0.5) else rpois(n, exp(log(job$mu) - log(sinh(1)) - 0.7^2 / 2 + x + 0.7 * latent))
    fit = q(glmmTMB(y ~ x + ar1(times + 0 | g), data = d, family = if(is.na(job$mu)) gaussian else poisson))
    tests = function(r) list(dw = testTemporalAutocorrelation(r, time = 1:n, plot = FALSE),
                             lb = testTemporalAutocorrelation(r, time = 1:n, plot = FALSE, type = "Ljung-Box", lag = 10, fitdf = 1),
                             unif = testUniformity(r, plot = FALSE))
  }
  if(fit$fit$convergence != 0) return(NULL)
  res = function(m, nSim = 250, rotation = "fitted") tests(q(simulateResiduals(m, n = nSim, simulateREs = "unconditional", rotation = rotation, seed = FALSE)))
  p = function(t) sapply(t, function(x) x$p.value)
  stat = function(t) sapply(t, function(x) unname(x$statistic[1]))
  direct = res(fit)
  estimated = res(fit, 1000, "estimated")
  ys = getSimulations(fit, nsim = nBoot, simulateREs = "unconditional", type = "refit")
  boot = lapply(ys, function(y) tryCatch({
    m = q(getRefit(fit, y))
    c(stat(res(m)), conv = m$fit$convergence)
  }, error = function(e) NULL))
  failed = sum(lengths(boot) == 0)
  boot = do.call(rbind, boot)
  bootP = function(b) sapply(names(direct), function(k)
    DHARMa:::getP(b[, k], stat(direct)[[k]], if(k %in% c("dw", "moran")) "two.sided" else "greater"))
  out = c(fitted = p(direct), estimated = p(estimated), boot = bootP(boot))
  data.frame(setting = job$name, seed = job$seed, name = names(out), p = unname(out), failed = failed, notConverged = sum(boot[, "conv"] != 0),
             seconds = proc.time()[["elapsed"]] - start)
}

settings = data.frame(
  name = c("Poisson phylo, mean 1", "Poisson phylo, mean 5", "Poisson AR1, mean 1", "Poisson AR2, mean 1", "Gaussian AR1", "Gaussian AR2"),
  type = c("phylo", "phylo", "ar1", "ar2", "ar1", "ar2"), mu = c(1, 5, 1, 1, NA, NA))
jobs = merge(data.frame(seed = seq_len(nData)), settings, by = NULL) # ordered by setting
jobs = jobs[order(jobs$seed), ]
cl = parallel::makePSOCKcluster(workers)
result = parallel::clusterApplyLB(cl, split(jobs, seq_len(nrow(jobs))), function(job, one, nBoot) tryCatch(one(job, nBoot), error = function(e) conditionMessage(e)),
                                     one = one, nBoot = nBoot)
parallel::stopCluster(cl)
errors = unlist(Filter(is.character, result))
result = do.call(rbind, Filter(is.data.frame, result))
write.csv(result, file, row.names = FALSE)
cat("errors:", length(errors), unique(errors), "\n")
print(aggregate(cbind(seconds, failed, notConverged) ~ setting, unique(result[c("setting", "seed", "seconds", "failed", "notConverged")]), mean))
rates = aggregate(p ~ name + setting, result, function(p) c(dataSets = length(p), rejected = round(100 * mean(p <= 0.05), 1)))
print(rates)
print(sapply(c("DHARMa", "glmmTMB", "ape"), function(x) as.character(packageVersion(x)))); print(R.version.string)
