# Issue #712: fitted values of glmmTMB REML fits, effect on the rejection rates of DHARMa tests
#
# For REML = TRUE, predict(re.form = ~0) of glmmTMB differs from the prediction with the estimated fixed effects (glmmTMB issue 983). getFitted()
# uses these values as the default predictor of testQuantiles() and in testDispersion(). Compared for the same data (200 observations in 10 groups,
# random intercept, linear effects fitted): ML fit, REML fit, and REML fit with fitted values from the fixed effects ("REMLcorr"). The scaled
# residuals of the two REML variants are the same.
#
# Run from the repository root: Rscript Code/DHARMaIssues/712_remlFitted.R <data sets per setting> <settings, e.g. 1:13> <suffix of the output files> [<workers>]
# Writes 712_raw<suffix>.csv and 712_summary<suffix>.csv to Code/DHARMaIssues (not committed). Seed per data set: 1000 * setting + data set.
#
# Results (600 data sets per setting, R 4.6.2 on macOS, glmmTMB 1.1.15.2, DHARMa 0.6.0 with PR #711; all fits converged). Rejected at 5 %, in %
# (standard error at most 2):
#
#                                                    testDispersion()         testQuantiles()
# setting                                                 ML    REML  REMLcorr      ML    REML  REMLcorr
# Poisson, correct                                       0.2     0.2       0.2     2.7     3.3       3.3
# Poisson, overdispersion                               64.3    67.2      63.7    10.8    11.2      11.2
# Poisson, missing quadratic                             5.7     9.0       4.8    33.3    34.2      34.2
# Gaussian, correct                                      0.0     0.0       0.0     2.5     2.3       2.3
# Gaussian, missing quadratic                            0.0     0.0       0.0    27.2    27.3      27.3
# Gaussian, heteroscedastic                              0.0     0.0       0.0    77.8    78.2      78.2
# Binomial 10 trials, overdispersion                    98.2    98.3      98.0    31.7    31.5      31.5
# Poisson, overdispersion, x within groups only         56.8    58.5      56.3     8.8     8.5       8.5
# Poisson, missing quadratic, x within groups only       0.5     0.5       0.5    17.5    17.0      17.0
# Poisson, correct, two predictors                       0.2     0.5       0.2     3.2     3.5       3.8
# Poisson, missing quadratic, two predictors             7.0     8.7       6.7    21.0    20.2      19.7
# Gaussian, correct, two predictors                      0.0     0.0       0.0     2.3     2.3       2.2
# Gaussian, missing quadratic, two predictors            0.0     0.0       0.0    21.2    20.8      20.0
#
# Result: correct models are not rejected more often. testDispersion() is significant slightly more often for some misspecified Poisson models with
# REML (at most 9.0 %, compared to 4.8 % with the corrected values and 5.7 % for ML). testQuantiles() is the same for REML and REMLcorr with one
# predictor, because it uses the ranks of the fitted values, and differs by at most 0.8 percentage points with two. testUniformity() does not use them.

arg = commandArgs(TRUE); R = as.integer(arg[1]); run = eval(parse(text = arg[2])); suffix = arg[3]
settings = data.frame(
  name   = c("Poisson, correct", "Poisson, overdispersion", "Poisson, missing quadratic", "Gaussian, correct", "Gaussian, missing quadratic", "Gaussian, heteroscedastic", "Binomial 10 trials, overdispersion", "Poisson, overdispersion, x within groups only", "Poisson, missing quadratic, x within groups only"),
  family = c("poisson", "poisson", "poisson", "gaussian", "gaussian", "gaussian", "binomial", "poisson", "poisson"),
  over   = c(0, .35, 0, 0, 0, 0, .6, .35, 0), quad = c(0, 0, -.12, 0, .12, 0, 0, 0, -.12), hetero = c(0, 0, 0, 0, 0, .25, 0, 0, 0), sdB = c(1, 1, 1, 1, 1, 1, 1, 0, 0))
# settings 10-13: second predictor x2, constant within groups; the missing quadratic effect is one of x + x2
s2 = settings[c(1, 3, 4, 5), ]; s2$name = paste0(s2$name, ", two predictors"); s2$sdB = 0
settings = cbind(rbind(settings, s2), two = rep(c(FALSE, TRUE), c(9, 4)))
nG = 10; nPer = 20; n = nG * nPer; g = factor(rep(1:nG, each = nPer))
one = function(st, i) {
  set.seed(1000 * st + i); p = settings[st, ]
  x = rnorm(n) + rnorm(nG, sd = p$sdB)[g]; b = rnorm(nG); x2 = if(p$two) rnorm(nG)[g] else rep(0, n); z = x + x2
  if(p$family == "gaussian") {y = 1 + z + p$quad * z^2 + 2 * b[g] + rnorm(n, sd = exp(p$hetero * x)); fam = gaussian()}
  else {eta = 0.5 + 0.5 * z + p$quad * z^2 + b[g] + rnorm(n, sd = p$over)
    if(p$family == "poisson") {y = rpois(n, exp(eta)); fam = poisson()} else {k = rbinom(n, 10, plogis(eta - .5)); y = cbind(k, 10 - k); fam = binomial()}}
  d = data.frame(x = x, x2 = x2, g = g); d$y = y
  test = function(s) c(disp = testDispersion(s, plot = FALSE)$p.value, unif = testUniformity(s, plot = FALSE)$p.value, quant = testQuantiles(s, plot = FALSE)$p.value)
  out = numeric()
  for(reml in c(FALSE, TRUE)) {
    m = glmmTMB(if(p$two) y ~ x + x2 + (1 | g) else y ~ x + (1 | g), d, fam, REML = reml); s = simulateResiduals(m); r = test(s)
    names(r) = paste0(if(reml) "REML_" else "ML_", names(r)); out = c(out, r, setNames(m$fit$convergence, paste0("conv", reml)))
    if(reml) {f = m$modelInfo$family$linkinv(drop(getME(m, "X") %*% fixef(m)$cond)); if(p$family == "binomial") f = 10 * f
      lp = m$modelInfo$family$linkfun; q = if(p$family == "binomial") 10 else 1
      out["maxdiff_link"] = max(abs(lp(f / q) - lp(s$fittedPredictedResponse / q)))
      s$fittedPredictedResponse = f; r = test(s); names(r) = paste0("REMLcorr_", names(r)); out = c(out, r)}
  }
  out }
library(parallel)
cl = makeCluster(if(length(arg) > 3) as.integer(arg[4]) else 2)
clusterEvalQ(cl, {library(DHARMa); library(glmmTMB)}); clusterExport(cl, c("settings", "nG", "nPer", "n", "g", "one"))
jobs = expand.grid(i = 1:R, st = run)
res = parLapplyLB(cl, seq_len(nrow(jobs)), function(k, jobs) {r = tryCatch(suppressMessages(suppressWarnings(one(jobs$st[k], jobs$i[k]))), error = function(e) conditionMessage(e)); if(is.character(r)) r else c(st = jobs$st[k], i = jobs$i[k], r)}, jobs = jobs, chunk.size = 5)
stopCluster(cl)
bad = vapply(res, is.character, TRUE); cat("errors:", sum(bad), "\n"); if(any(bad)) print(table(unlist(res[bad]), jobs$st[bad]))
res = as.data.frame(do.call(rbind, res[!bad])); write.csv(round(res, 5), sprintf("Code/DHARMaIssues/712_raw%s.csv", suffix), row.names = FALSE)
p = grep("_(disp|unif|quant)$", names(res), value = TRUE)
tab = do.call(rbind, lapply(split(res, res$st), function(r) data.frame(setting = settings$name[r$st[1]], n = nrow(r), t(round(colMeans(r[, p] < 0.05, na.rm = TRUE), 3)), NAs = sum(is.na(r[, p])), notConverged = sum(r$convFALSE != 0 | r$convTRUE != 0), maxdiff_link_median = round(median(r$maxdiff_link), 2))))
write.csv(tab, sprintf("Code/DHARMaIssues/712_summary%s.csv", suffix), row.names = FALSE); options(width = 250); print(tab); print(sessionInfo())
