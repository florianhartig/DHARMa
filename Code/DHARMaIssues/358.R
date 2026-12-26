# Issue #358: calibration and power of tests on residuals of mmrm models. Summary and decisions: 358.md
#
# Run from the repository root: Rscript Code/DHARMaIssues/358.R [number of data sets, default 300] [workers, default 2]
# with mmrm and the DHARMa version to check installed
# (about 10 minutes with 2 workers). Versions: R 4.6.2, mmrm 0.3.19, DHARMa 0.6.0 (before release).

args = commandArgs(trailingOnly = TRUE)
nRep = if(is.na(args[1])) 300 else as.integer(args[1])
nWorkers = if(is.na(args[2])) 2 else as.integer(args[2])

# data simulated with own code (not simulate.mmrm()), 4 visits, rows in random order
# dropout: effect of the previous response on dropout (log odds per sd); 0: responses missing at random (15 % per visit)
createMmrmData <- function(nSubj, Sigma, dropout, weights){
  nV = nrow(Sigma)
  d = expand.grid(visit = factor(paste0("V", 1:nV)), id = factor(seq_len(nSubj)))
  d$trt = factor(rep(sample(rep(c("A", "B"), length.out = nSubj)), each = nV))
  d$base = rep(rnorm(nSubj), each = nV)
  d$time = as.integer(d$visit)
  d$w = if(weights) runif(nrow(d), 0.3, 3) else 1
  e = as.vector(t(chol(Sigma)) %*% matrix(rnorm(nV * nSubj), nV)) / sqrt(d$w)
  d$y = 10 + 0.5 * d$base + 0.4 * (d$trt == "B") * d$time + 0.3 * d$time + e
  if(dropout > 0){
    prev = c(NA, d$y[-nrow(d)])
    drop = d$time > 1 & runif(nrow(d)) < plogis(-2.5 + dropout * as.vector(scale(prev)))
    d$y[as.logical(ave(drop, d$id, FUN = cumsum))] = NA
  } else d$y[d$time > 1 & runif(nrow(d)) < 0.15] = NA
  d = d[sample(nrow(d)), ]
  rownames(d) = NULL
  d
}

ar1 = function(rho) rho^abs(outer(1:4, 1:4, "-"))
cs = 0.5 * diag(4) + 0.5
us = outer(c(1, 1.3, 1.7, 2.2), c(1, 1.3, 1.7, 2.2)) * matrix(c(1, .7, .5, .2,  .7, 1, .6, .4,  .5, .6, 1, .7,  .2, .4, .7, 1), 4)
formulas = list(us = y ~ base + trt * visit + us(visit | id), ar1 = y ~ base + trt * visit + ar1(visit | id), cs = y ~ base + trt * visit + cs(visit | id))

# fit: fitted covariance structure, Sigma: true covariance
settings = list(
  us               = list(fit = "us",  Sigma = us,       nSubj = 100, dropout = 0.8, weights = FALSE),
  us_strongDropout = list(fit = "us",  Sigma = us,       nSubj = 100, dropout = 2,   weights = FALSE),
  us_small         = list(fit = "us",  Sigma = us,       nSubj = 25,  dropout = 0.8, weights = FALSE),
  ar1              = list(fit = "ar1", Sigma = ar1(0.6), nSubj = 100, dropout = 0,   weights = FALSE),
  cs               = list(fit = "cs",  Sigma = cs,       nSubj = 100, dropout = 0,   weights = FALSE),
  ar1_weights      = list(fit = "ar1", Sigma = ar1(0.6), nSubj = 100, dropout = 0,   weights = TRUE),
  wrong_cs_for_ar1 = list(fit = "cs",  Sigma = ar1(0.7), nSubj = 100, dropout = 0,   weights = FALSE),
  wrong_cs_for_us  = list(fit = "cs",  Sigma = us,       nSubj = 100, dropout = 0,   weights = FALSE))

oneRun <- function(seed, s, name){
  set.seed(seed)
  d = createMmrmData(s$nSubj, s$Sigma, s$dropout, s$weights)
  m = tryCatch(suppressMessages(mmrm(formulas[[s$fit]], data = d, weights = d$w)), error = function(e) NULL)
  if(is.null(m)) return(NULL)
  mf = model.frame(m)
  sameId = mf$id[-1] == mf$id[-nrow(mf)]
  do.call(rbind, lapply(c("none", "fitted", if(name == "us_small") "estimated"), function(rot){ # estimated: 5 simulations per observation
    r = suppressMessages(simulateResiduals(m, n = if(rot == "estimated") 5 * nobs(m) else 250, rotation = if(rot != "none") rot, seed = NULL))
    z = qnorm(r$scaledResiduals)
    data.frame(setting = name, rotation = rot,
      uniformity = testUniformity(r, plot = FALSE)$p.value,
      outliers = testOutliers(r, plot = FALSE)$p.value,
      dispersion = testDispersion(r, plot = FALSE)$p.value,
      DurbinWatson = testTemporalAutocorrelation(r, time = seq_len(r$nObs), plot = FALSE)$p.value,
      lag1 = cor.test(z[-1][sameId], z[-length(z)][sameId])$p.value,                    # consecutive visits within subjects
      variance = anova(lm(abs(z - ave(z, mf$visit, FUN = median)) ~ mf$visit))[1, 5])   # Levene test between visits
  }))
}

library(parallel)
cl = makePSOCKcluster(nWorkers)
clusterExport(cl, c("createMmrmData", "formulas", "ar1", "oneRun"))
invisible(clusterEvalQ(cl, suppressPackageStartupMessages({library(mmrm); library(DHARMa)})))
res = do.call(rbind, lapply(seq_along(settings), function(k)
  do.call(rbind, clusterApplyLB(cl, k * 1000 + seq_len(nRep), oneRun, s = settings[[k]], name = names(settings)[k]))))
stopCluster(cl)

# rejection rates at the 5 % level, in %
res$setting = factor(res$setting, names(settings))
print(aggregate(. ~ rotation + setting, res, function(p) round(100 * mean(p < 0.05), 1)))
print(table(res$setting, res$rotation)) # number of data sets
