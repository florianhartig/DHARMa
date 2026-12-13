# ISSUE 663: candidate corrections A and B of the dispersion test for GLMMs at the edges
# (Poisson with means < 1, binomial with probabilities near 0 or 1)
#
#   current  default test: var(y - f0) / var(sim - f0), f0 = population-level fitted values,
#            conditional simulations
#   B        same statistic, centred at (f0 + rowMeans(conditional simulations)) / 2
#   A        unconditional simulations; random intercepts of the observed and of each simulated
#            data set re-estimated (conditional mode) with fixed effects and RE variance held at
#            the fitted values; statistic = mean squared Pearson residual around these
#            conditional means (here with a Newton solver for random intercepts, checked
#            against glmer's fitted values in the smoke test)
#   uncond   default statistic with unconditional simulations (reference)
#
# Data: y ~ x + (1|g), x ~ U(-1, 1), slope 1, G groups with m observations; alternatives
# add observation-level noise (SD olre) on the link scale.
#
# Usage: Rscript 663_edge.R <reps> <workers> [large]   (working directory: Code/DHARMaIssues)
# Output: 663_edge.rds or 663_edge_large.rds (ignored by git). Seed 663 (parallel L'Ecuyer streams).
# Versions: R 4.6.2, DHARMa master (cde6790), lme4 2.1.0.

args = commandArgs(TRUE)
reps = as.integer(args[1]); workers = as.integer(args[2])
Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
nSim = 250

cells = rbind(
  expand.grid(fam = "poisson", size = NA, b0 = log(c(0.2, 0.5)), sdRE = c(0.5, 1), m = c(2, 5), G = 100, olre = c(0, 0.5)),
  expand.grid(fam = "binomial", size = 10, b0 = qlogis(0.05), sdRE = c(0.5, 1), m = c(2, 5), G = 100, olre = c(0, 0.5)),
  expand.grid(fam = "binomial", size = 1, b0 = qlogis(0.05), sdRE = c(0.5, 1), m = c(2, 5), G = 100, olre = 0),
  expand.grid(fam = "binomial", size = 10, b0 = qlogis(0.95), sdRE = 1, m = 5, G = 100, olre = c(0, 0.5)),
  data.frame(fam = c("poisson", "binomial"), size = c(NA, 10), b0 = c(log(0.5), qlogis(0.05)), sdRE = 0.5, m = 5, G = 400, olre = 0),
  stringsAsFactors = FALSE)
# part "large": the null cells with the largest residual bias of B, with many groups
if(isTRUE(args[3] == "large")) cells = data.frame(fam = c("poisson", "poisson", "binomial", "binomial"),
  size = c(NA, NA, 10, 1), b0 = c(log(0.5), log(0.2), qlogis(0.05), qlogis(0.05)), sdRE = c(0.5, 1, 0.5, 1),
  m = c(5, 2, 5, 5), G = c(2000, 2000, 2000, 2000), olre = 0, stringsAsFactors = FALSE)

one = function(cell){
  with(cell, {
    n = m * G; g = factor(rep(seq_len(G), each = m)); x = runif(n, -1, 1)
    eta = b0 + x + rnorm(G, 0, sdRE)[g] + rnorm(n, 0, olre)
    if(fam == "poisson"){
      d = data.frame(y = rpois(n, exp(eta)), x = x, g = g)
      fit = glmer(y ~ x + (1|g), data = d, family = poisson)
    } else if(size == 1){
      d = data.frame(y = rbinom(n, 1, plogis(eta)), x = x, g = g)
      fit = glmer(y ~ x + (1|g), data = d, family = binomial)
    } else {
      d = data.frame(y = rbinom(n, size, plogis(eta)), x = x, g = g); d$f = size - d$y
      fit = glmer(cbind(y, f) ~ x + (1|g), data = d, family = binomial)
    }
    sC = simulateResiduals(fit, n = nSim, seed = FALSE)
    sU = simulateResiduals(fit, n = nSim, seed = FALSE, simulateREs = "unconditional")
    tCur = testDispersion(sC, plot = FALSE)
    tU = testDispersion(sU, plot = FALSE)
    fh = (sC$fittedPredictedResponse + rowMeans(sC$simulatedResponse)) / 2
    tB = testGeneric(sC, summary = function(z) var(z - fh), alternative = "two.sided", plot = FALSE)

    # A: conditional modes of the random intercepts with fixed parameters
    eta0 = drop(getME(fit, "X") %*% fixef(fit)); sb2 = VarCorr(fit)$g[1]
    gi = as.integer(g); k = if(fam == "poisson") NA else size
    meanFun = function(e) if(fam == "poisson") exp(e) else k * plogis(e)
    varFun = function(mu) if(fam == "poisson") mu else mu * (1 - mu / k)
    condMu = function(Y){
      Y = as.matrix(Y); b = matrix(0, G, ncol(Y))
      if(sb2 > 1e-8) for(it in 1:200){
        mu = meanFun(eta0 + b[gi, , drop = FALSE])
        gr = rowsum(Y - mu, g) - b / sb2; h = rowsum(varFun(mu), g) + 1 / sb2
        step = pmax(pmin(gr / h, 1), -1); b = b + step
        if(max(abs(step)) < 1e-8) break
      }
      meanFun(eta0 + b[gi, , drop = FALSE])
    }
    stat = function(Y){ mu = condMu(Y); colMeans((as.matrix(Y) - mu)^2 / pmax(varFun(mu), 1e-12)) }
    obsA = stat(sU$observedResponse); simA = stat(sU$simulatedResponse)
    check = max(abs(condMu(sU$observedResponse) - meanFun(predict(fit))))
    c(statCur = unname(tCur$statistic), pCur = tCur$p.value,
      statU = unname(tU$statistic), pU = tU$p.value,
      statB = unname(tB$statistic), pB = tB$p.value,
      statA = obsA / mean(simA), pA = getP(simA, obsA, alternative = "two.sided"),
      checkA = check, singular = isSingular(fit), meanY = mean(d$y))
  })
}

library(parallel)
pkgPath = normalizePath("../../DHARMa")
cl = makeCluster(workers)
jobs = expand.grid(rep = seq_len(reps), cell = seq_len(nrow(cells)))
clusterExport(cl, c("one", "nSim", "cells", "pkgPath", "jobs"))
invisible(clusterEvalQ(cl, {
  Sys.setenv(OMP_NUM_THREADS = 1, OPENBLAS_NUM_THREADS = 1)
  suppressMessages({pkgload::load_all(pkgPath, quiet = TRUE, export_all = FALSE); library(lme4)})
  getP <<- DHARMa:::getP
  NULL
}))
clusterSetRNGStream(cl, 663)
res = parLapplyLB(cl, seq_len(nrow(jobs)), function(j){
  r = tryCatch(suppressWarnings(suppressMessages(one(cells[jobs$cell[j], ]))), error = function(e) conditionMessage(e))
  if(is.character(r)) r else c(cell = jobs$cell[j], r)
})
stopCluster(cl)
err = sapply(res, is.character)
cat(sum(err), "failed data sets
"); if(any(err)) print(table(unlist(res[err])))
res = as.data.frame(do.call(rbind, res[!err]))
saveRDS(list(cells = cells, res = res), if(isTRUE(args[3] == "large")) "663_edge_large.rds" else "663_edge.rds")

# mean statistic, % flagged as overdispersed / % flagged as underdispersed
fmt = function(s, p) sprintf("%.3f %3.0f/%2.0f", mean(s), 100 * mean(p < .05 & s > 1), 100 * mean(p < .05 & s < 1))
out = do.call(rbind, lapply(split(res, res$cell), function(r){
  cbind(cells[r$cell[1], c("fam", "size", "b0", "sdRE", "m", "G", "olre")], nData = nrow(r),
        meanY = round(mean(r$meanY), 2), singular = round(mean(r$singular), 2),
        cur = fmt(r$statCur, r$pCur), uncond = fmt(r$statU, r$pU),
        B = fmt(r$statB, r$pB), A = fmt(r$statA, r$pA),
        maxCheckA = signif(max(r$checkA), 2))
}))
out$b0 = ifelse(out$fam == "poisson", sprintf("mean %.2f", exp(out$b0)), sprintf("p %.2f", plogis(out$b0)))
options(width = 250); print(out, row.names = FALSE)
