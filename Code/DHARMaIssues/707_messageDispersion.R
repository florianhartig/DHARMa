# Message of testDispersion() for mixed models with many random effects (#707); results in 707_message.md
# Rscript Code/DHARMaIssues/707_messageDispersion.R <data sets per setting> <workers>; seeds 1 to <data sets> in each setting
# Mixed models with a random intercept (standard deviation 1), glmmTMB, conditional simulations: % of data sets with p < 0.05 (over, under: direction) and with the message;
# concentrated: % of the significant data sets with residuals concentrated around 0.5 (mean of abs(residual - 0.5) < 0.25), the rule for testQuantiles() and testUniformity()
a = commandArgs(TRUE); nData = as.integer(a[1]); lib = .libPaths()
settings = rbind(expand.grid(size = c("20x10", "200x5", "500x2", "300x3", "300x10"), family = c("gaussian", "poisson", "binary", "binomial2", "nbinom2", "Gamma"), b0 = 0, data = "correct", stringsAsFactors = FALSE),
  expand.grid(size = c("200x2", "200x5", "500x2"), family = c("poisson", "binomial2", "nbinom2"), b0 = c(-4, -3, -2, -1), data = "correct", stringsAsFactors = FALSE),
  expand.grid(size = c("20x10", "20x50", "60x17", "100x12", "100x20", "100x50", "300x50"), family = c("poisson", "binomial2"), b0 = -4, data = "correct", stringsAsFactors = FALSE), # rare events with fewer than 3 * sqrt(n) random effects
  data.frame(size = rep(c("20x10", "200x5", "500x2"), 2), family = rep(c("poisson", "binomial2"), each = 3), b0 = 0, data = "overdispersed")) # additional noise with standard deviation 1 for each observation
one = function(k, settings, lib){
  .libPaths(lib); suppressMessages({ library(DHARMa); library(glmmTMB) }); s = settings[k$j, ]; set.seed(k$i); G = as.integer(sub("x.*", "", s$size)); m = as.integer(sub(".*x", "", s$size)); n = G * m
  d = data.frame(g = factor(rep(1:G, m)), x = runif(n, -1, 1)); eta = s$b0 + d$x + rnorm(G)[d$g] + if(s$data == "overdispersed") rnorm(n) else 0; mu = exp(eta)
  d$y = switch(s$family, gaussian = eta + rnorm(n), poisson = rpois(n, mu), binary = rbinom(n, 1, plogis(eta)), binomial2 = rbinom(n, 2, plogis(eta)), nbinom2 = rnbinom(n, mu = mu, size = 2), Gamma = rgamma(n, 2, 2 / mu))
  f = if(s$family == "binomial2") cbind(y, 2 - y) ~ x + (1 | g) else y ~ x + (1 | g)
  family = switch(s$family, gaussian = gaussian(), poisson = poisson(), binary = , binomial2 = binomial(), nbinom2 = nbinom2(), Gamma = Gamma("log"))
  suppressWarnings(suppressMessages({ M = glmmTMB(f, d, family = family); r = simulateResiduals(M, seed = k$i + 1e6) }))
  message = FALSE; t = withCallingHandlers(testDispersion(r, plot = FALSE), manyREsMessage = function(m){ message <<- TRUE; invokeRestart("muffleMessage") })
  c(over = t$p.value < 0.05 && t$statistic > 1, under = t$p.value < 0.05 && t$statistic < 1, message = message, spread = mean(abs(r$scaledResiduals - 0.5)), ratio = t$statistic[[1]], mean = mean(r$observedResponse))
}
jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(settings))); set.seed(1); jobs = jobs[sample(nrow(jobs)), ]
cl = parallel::makePSOCKcluster(as.integer(a[2])); r = parallel::clusterApplyLB(cl, split(jobs, seq_len(nrow(jobs))), function(k, one, ...) tryCatch(one(k, ...), error = function(e) conditionMessage(e)), one, settings, lib); parallel::stopCluster(cl)
ok = vapply(r, is.numeric, TRUE); if(any(!ok)) print(table(substr(unlist(r[!ok]), 1, 100))); jobs = jobs[ok, ]; r = data.frame(do.call(rbind, r[ok]))
out = do.call(rbind, lapply(split(r, jobs$j), function(z){ sig = z$over + z$under > 0; low = z$spread < 0.25
  data.frame(over = 100 * mean(z$over), under = 100 * mean(z$under), message = 100 * mean(z$message), concentrated = 100 * mean(low[sig]), ratio = median(z$ratio), mean = mean(z$mean)) }))
options(width = 200); print(cbind(settings[as.integer(rownames(out)), ], round(out[1:4], 1), round(out[5:6], 3)), row.names = FALSE)
for(p in c("DHARMa", "glmmTMB")) cat(p, as.character(packageVersion(p)), ""); cat(R.version.string, "\n")
