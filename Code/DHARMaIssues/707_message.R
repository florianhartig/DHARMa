# Message of testQuantiles(), testUniformity() and testCategorical() for mixed models with many random effects (#707); results in 707_message.md
# Rscript Code/DHARMaIssues/707_message.R <data sets per setting> <workers>; seeds 1 to <data sets> in each setting
# Mixed models with a random intercept or a random intercept and slope (standard deviation sd, residual standard deviation of the Gaussian model 1), lme4: % of data sets with p < 0.05
# with conditional and unconditional simulations, % with the message, and mean of abs(residual - 0.5), 0.25 if the residuals are uniform; limit: number of random effects / sqrt(number of observations)
a = commandArgs(TRUE); nData = as.integer(a[1]); lib = .libPaths()
settings = rbind(expand.grid(size = c("20x10", "50x5", "100x3", "100x5", "100x10", "300x3", "300x10", "100x30"), sd = c(0.5, 1, 3), family = c("gaussian", "poisson", "binary"), data = "correct", stringsAsFactors = FALSE),
  expand.grid(size = c("20x10", "60x20", "60x12", "100x12", "100x5"), sd = 1, family = c("gaussian", "poisson"), data = "slope", stringsAsFactors = FALSE), # random slope with SD 1 in addition
  data.frame(size = rep(c("100x3", "300x3"), each = 2), sd = 1, family = c("poisson", "gaussian"), data = "wrong")) # negative binomial (size 1) data or heavy tails (t distribution with 3 degrees of freedom)
one = function(k, settings, lib){
  .libPaths(lib); suppressMessages(library(DHARMa)); s = settings[k$j, ]; set.seed(k$i); G = as.integer(sub("x.*", "", s$size)); m = as.integer(sub(".*x", "", s$size)); n = G * m
  d = data.frame(g = factor(rep(1:G, m)), x = runif(n, -1, 1)); eta = d$x + rnorm(G, sd = s$sd)[d$g] + if(s$data == "slope") rnorm(G)[d$g] * d$x else 0; wrong = s$data == "wrong"
  d$y = switch(s$family, gaussian = eta + if(wrong) rt(n, 3) else rnorm(n), poisson = if(wrong) rnbinom(n, mu = exp(eta), size = 1) else rpois(n, exp(eta)), rbinom(n, 1, plogis(eta)))
  suppressWarnings(suppressMessages({ f = if(s$data == "slope") y ~ x + (x | g) else y ~ x + (1 | g)
    M = if(s$family == "gaussian") lme4::lmer(f, d) else lme4::glmer(f, d, family = if(s$family == "poisson") poisson else binomial)
    cond = simulateResiduals(M, seed = k$i + 1e6); uncond = simulateResiduals(M, simulateREs = "unconditional", seed = k$i + 1e6) }))
  # the test of testQuantiles() without the qgam lines, which take most of the time and do not change the p-value
  quantiles = function(r) DHARMa:::quantileScoreTest(r$scaledResiduals, DHARMa:::rankTransform(r$fittedPredictedResponse), c(0.25, 0.5, 0.75))[1]
  uniformity = function(r) suppressWarnings(ks.test(r$scaledResiduals, "punif")$p.value)
  p = c(quantiles(cond), uniformity(cond))
  message = tryCatch({ DHARMa:::manyREsMessage(cond, min(p), ""); FALSE }, message = function(m) TRUE)
  c(100 * c(quantiles = p[1] < 0.05, uniformity = p[2] < 0.05, message = message, quantilesUncond = quantiles(uncond) < 0.05, uniformityUncond = uniformity(uncond) < 0.05), spread = mean(abs(cond$scaledResiduals - 0.5)))
}
jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(settings))); set.seed(1); jobs = jobs[sample(nrow(jobs)), ]
cl = parallel::makePSOCKcluster(as.integer(a[2])); r = parallel::clusterApplyLB(cl, split(jobs, seq_len(nrow(jobs))), function(k, one, ...) tryCatch(one(k, ...), error = function(e) conditionMessage(e)), one, settings, lib); parallel::stopCluster(cl)
ok = vapply(r, is.numeric, TRUE); if(any(!ok)) print(table(unlist(r[!ok]))); jobs = jobs[ok, ]
out = aggregate(do.call(rbind, r[ok]), settings[jobs$j, ], mean); G = as.numeric(sub("x.*", "", out$size)); n = G * as.numeric(sub(".*x", "", out$size))
out = cbind(out[1:4], limit = round(G * ifelse(out$data == "slope", 2, 1) / sqrt(n), 1), round(out[5:9], 1), spread = round(out$spread, 3)); options(width = 200); print(out[order(out$data, out$family, out$sd, out$limit), ], row.names = FALSE)
for(p in c("DHARMa", "lme4")) cat(p, as.character(packageVersion(p)), ""); cat(R.version.string, "\n")
