# Simulations for dispersionTests.qmd: around which point should the scatter be measured? Mixed models whose fixed effects, RE variance and distribution are known exactly,
# so that only the random effects (REs) differ: true values, or predicted from the data (conditional mode), as in a fitted model. No model is fitted.
# Rscript dispersionTests_centre.R <data sets per setting> <workers>; seeds 1 to <data sets> in each setting; only base R (4.6.2); writes dispersionTests_centre.csv
# (over, under: % of data sets flagged; difference: mean difference between observed and simulated scatter, in % of the simulated scatter around the middle)
# Tests: newREs (around the prediction without REs, new REs in the simulations; 0.2.0-0.4.7), without (the same, REs fixed in the simulations; 0.5.0-0.5.1), with (around the mean of
# the simulations, i.e. the prediction with REs; mgcv models until 0.5.0), middle (development version), corrected (rejected version of 0.6.0: middle, corrected with the variance function), se (0.6.0: around the prediction with REs, plus the squared
# standard errors; only the REs are uncertain). corrected and se: with the true variance function instead of an estimated one
a = commandArgs(TRUE); nData = as.integer(a[1]); K = 10; s = 0.7
set = expand.grid(groups = c(100, 500), size = c(3, 30), model = c("linear", "Poisson", "binomial, 10 trials"), REs = c("true", "predicted"), data = c("correct", "overdispersed"), stringsAsFactors = FALSE)
set = set[!(set$data == "overdispersed" & (set$model == "linear" | set$REs == "true")) & !(set$groups == 100 & set$size == 30), ]
run = function(i, x, K, s, S = 250) {
  set.seed(i); G = x$groups; m = x$size; g = rep(seq_len(G), m); n = G * m; b = rnorm(G, 0, s); b0 = if(x$model == "binomial, 10 trials") 0 else 1
  mu = function(eta) switch(x$model, linear = eta, Poisson = exp(eta), K * plogis(eta))
  sim = function(M) switch(x$model, linear = rnorm(n, M), Poisson = rpois(n, M), rbinom(n, K, M / K))
  V = function(M) switch(x$model, linear = rep(1, G), Poisson = M, M * (1 - M / K)) # variance, equals the derivative of the mean (canonical links)
  y = sim(mu(b0 + b[g] + (if(x$data == "overdispersed") rnorm(n, 0, 0.5) else 0))); total = as.vector(rowsum(y, g))
  if(x$REs == "predicted") { b = numeric(G); for(k in 1:60) { M = mu(b0 + b); b = b + pmax(-1, pmin(1, (total - m * M - b / s^2) / (m * V(M) + 1 / s^2))) } } # Newton steps
  M = mu(b0 + b); z = seq(-8, 8, length.out = 65); se = if(x$REs == "predicted") 1 / sqrt(m * V(M) + 1 / s^2) else 0
  v = (apply(matrix(mu(b0 + b + outer(rep(1, G) * se, z)), G), 1, function(e) weighted.mean((e - weighted.mean(e, dnorm(z)))^2, dnorm(z))))[g] # variance of the mean, given the data
  data = cbind(y, replicate(S, sim(mu(b0 + b[g])))); new = cbind(y, replicate(S, sim(mu(b0 + rnorm(G, 0, s)[g])))); f = mu(b0); mean = rowMeans(data); middle = (f + mean) / 2
  SS = function(d) colSums(sweep(d, 2, colMeans(d))^2); coef = switch(x$model, linear = c(0, 0), Poisson = c(1, 0), c(1, -1 / K)) # variance function: coef[1] * mean + coef[2] * mean^2
  slope = coef[1] + 2 * coef[2] * (middle + base::mean(mean - middle))
  tests = list(newREs = SS(new - f), without = SS(data - f), with = SS(data - mean), middle = SS(data - middle), corrected = SS(data - middle) - colSums(slope * (data - mean)) - coef[2] / n * colSums(data - mean)^2,
    se = colSums((data - mean)^2 - (coef[1] + 2 * coef[2] * mean) * (data - mean)) + c(sum((1 + coef[2]) * v), rep(0, S)))
  unlist(lapply(tests, function(v) { p = (1 + c(sum(v[-1] >= v[1]), sum(v[-1] <= v[1]))) / (S + 1); c(over = p[1] <= 0.025, under = p[2] <= 0.025, difference = 100 * (v[[1]] - base::mean(v[-1])) / base::mean(SS(data - middle)[-1])) }))
}
cl = parallel::makePSOCKcluster(as.integer(a[2])); jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(set)))
res = parallel::clusterApplyLB(cl, seq_len(nrow(jobs)), function(k, run, jobs, set, K, s) run(jobs$i[k], set[jobs$j[k], ], K, s), run = run, jobs = jobs, set = set, K = K, s = s); parallel::stopCluster(cl)
rates = apply(do.call(rbind, res), 2, function(v) tapply(v, jobs$j, mean)); tests = c("newREs", "without", "with", "middle", "corrected", "se")
out = do.call(rbind, lapply(tests, function(t) data.frame(set, test = t, over = round(100 * rates[, paste0(t, ".over")], 1), under = round(100 * rates[, paste0(t, ".under")], 1), difference = round(rates[, paste0(t, ".difference")], 2))))
write.csv(out, "dispersionTests_centre.csv", row.names = FALSE)
