# How much do the versions of testDispersion() (#663) depend on the estimated SD of the REs? True parameters except the SD of the REs, which is multiplied by "factor"
# Rscript 663_sensitivity.R <data sets> <workers> <library with DHARMa>; prints the table and writes sens.rds to the working directory. Seeds: 1 to <data sets> in each setting. R 4.6.2, glmmTMB 1.1.15.2, lme4 2.1.0, mgcv 1.9-4
a = commandArgs(TRUE); nData = as.integer(a[1]); workers = as.integer(a[2]); lib = normalizePath(a[3]); Sys.setenv(OMP_NUM_THREADS = "1")
s = function(fam, b0, K = 1) expand.grid(fam = fam, b0 = b0, K = K, G = c(10, 100, 500), m = c(2, 5, 20), stringsAsFactors = FALSE)
set = rbind(s(c("gaussian", "poisson", "nbinom2", "Gamma"), 1), s("poisson", -3), s("binomial", 0, 10), s("binomial", 0, 2)); factors = c(0.5, 0.8, 1, 1.25, 2); sd = 0.7; par = 2
run = function(i, s, lib, sd, par, factors) tryCatch({
  suppressMessages(library(DHARMa, lib.loc = lib)); quiet = function(e) suppressMessages(suppressWarnings(e))
  set.seed(i); n = s$G * s$m; K = s$K; g = rep(seq_len(s$G), s$m); x = runif(n, -1, 1); fixed = s$b0 + x; b = rnorm(s$G, sd = sd)
  draw = function(eta){ n = length(eta); mu = exp(eta); switch(s$fam, gaussian = rnorm(n, eta), binomial = rbinom(n, K, plogis(eta)), poisson = rpois(n, mu), nbinom2 = rnbinom(n, mu = mu, size = par), Gamma = rgamma(n, shape = par, rate = par / mu)) }
  y = draw(fixed + b[g]); r = quiet(simulateResiduals(mgcv::gam(if(K > 1) cbind(y, K - y) ~ x else y ~ x, family = if(K > 1) binomial() else gaussian()))); r$fittedModel$smooth = list(structure(list(bs.dim = s$G), class = "random.effect")); r$fittedPredictedResponse = switch(s$fam, gaussian = fixed, binomial = K * plogis(fixed), exp(fixed)) # gam() only creates the object (for lm() and glm(), testDispersion() applies no correction)
  test = function(r) { old = function(w){ all = cbind(r$observedResponse, r$simulatedResponse); f = r$fittedPredictedResponse; v = apply(all - (1 - w) * f - w * rowMeans(all), 2, var); c(v[1] / mean(v[-1]), min(1, 2 * (min(sum(v[-1] >= v[1]), sum(v[-1] <= v[1])) + 1) / length(v))) }
    t = quiet(testDispersion(r, plot = FALSE)); c(old(0), old(1/2), t$statistic, t$p.value, old(1)) }
  grid = seq(-6, 6, length.out = 1201) * sd; e = outer(fixed, grid, "+"); mu = exp(e)
  L = rowsum(matrix(switch(s$fam, gaussian = dnorm(y, e, log = TRUE), binomial = dbinom(y, K, plogis(e), log = TRUE), poisson = dpois(y, mu, log = TRUE), nbinom2 = dnbinom(y, mu = mu, size = par, log = TRUE), Gamma = dgamma(y, par, par / mu, log = TRUE)), n), g)
  unlist(lapply(factors, function(k){ mode = grid[max.col(L + rep(dnorm(grid, sd = k * sd, log = TRUE), each = s$G), "first")]; r$simulatedResponse = matrix(draw(rep(fixed + mode[g], 250)), n); test(r) }))
}, error = function(e) conditionMessage(e))
cl = parallel::makePSOCKcluster(workers); jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(set))); set.seed(1); jobs = jobs[sample(nrow(jobs)), ]
res = parallel::clusterApplyLB(cl, seq_len(nrow(jobs)), function(k, run, jobs, set, ...) run(jobs$i[k], set[jobs$j[k], ], ...), run = run, jobs = jobs, set = set, lib = lib, sd = sd, par = par, factors = factors); parallel::stopCluster(cl)
ok = vapply(res, is.numeric, TRUE); if(any(!ok)) print(table(substr(unlist(res[!ok]), 1, 100))); z = array(do.call(rbind, res[ok]), c(sum(ok), 2, 4, length(factors))); jobs = jobs[ok, ]; saveRDS(list(set = set, jobs = jobs, z = z), "sens.rds")
out = do.call(rbind, lapply(seq_len(nrow(set)), function(k) do.call(rbind, lapply(1:4, function(v){ q = z[jobs$j == k, , v, , drop = FALSE]
  o = data.frame(set[k, ], version = c("v051", "master", "new", "aroundMean")[v]); for(f in seq_along(factors)){ o[[paste0("ratio", factors[f])]] = round(mean(q[, 1, 1, f]), 3); o[[paste0("p", factors[f])]] = sprintf("%.0f/%.0f", 100 * mean(q[, 2, 1, f] <= 0.05 & q[, 1, 1, f] > 1), 100 * mean(q[, 2, 1, f] <= 0.05 & q[, 1, 1, f] < 1)) }; o }))))
options(width = 250); print(out, row.names = FALSE)
