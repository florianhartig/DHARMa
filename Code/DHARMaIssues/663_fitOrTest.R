# Are false positives of testDispersion() (#663) caused by the test or by the fitted parameters? Same data sets (same seeds) as in 663_dispersionStudy.R, tested with
# fit: the fitted model; agq: glmer() with 25 quadrature points (rare events only); true: true parameters, conditional modes of the REs; trueMean: true parameters, posterior means of the REs
# Rscript 663_fitOrTest.R <data sets> <workers> <library with DHARMa>; prints the table and writes fitOrTest.rds to the working directory. R 4.6.2, glmmTMB 1.1.15.2, lme4 2.1.0, mgcv 1.9-4
a = commandArgs(TRUE); nData = as.integer(a[1]); workers = as.integer(a[2]); lib = normalizePath(a[3]); Sys.setenv(OMP_NUM_THREADS = "1")
s = function(part, fam, G, m = 5, b0 = 1, K = 1, par = 2, design = "intercept", pkg = "glmmTMB", slope = 1) expand.grid(part = part, fam = fam, G = G, m = m, b0 = b0, K = K, par = par, design = design, pkg = pkg, slope = slope, stringsAsFactors = FALSE)
set = rbind(s("rare", c("poisson", "nbinom2", "zip"), c(50, 200, 1000), c(2, 5), -3), s("rare", "binomial", c(50, 200, 1000), c(2, 5), -4, 1:2),
  s("many", c("nbinom2", "Gamma"), 3000), s("size", c("nbinom2", "Gamma"), 500, 2), s("parameter", c("nbinom2", "Gamma"), c(100, 500), par = c(0.5, 1)),
  s("dispformula", c("nbinom2", "Gamma"), c(50, 300, 1000), design = c("dispX", "dispHabitat"), slope = 2), s("lme4", "Gamma", c(20, 200), pkg = "lme4"))
sd = 0.7
run = function(i, s, lib, sd) tryCatch({
  suppressMessages({library(DHARMa, lib.loc = lib); library(glmmTMB)}); quiet = function(e) suppressMessages(suppressWarnings(e))
  set.seed(i); n = s$G * s$m; K = s$K; g = rep(seq_len(s$G), s$m); disp = s$design != "intercept"
  x = if(s$design == "dispHabitat") rbinom(n, 1, 0.5) else runif(n, -1, 1)
  h = sample(20, n, TRUE); b = rnorm(s$G, sd = sd); fixed = s$b0 + s$slope * x; eta = fixed + b[g] + 0 * rnorm(n); par = if(disp) s$par * exp(-s$slope * x) else s$par; u = runif(n)
  draw = function(eta){ n = length(eta); mu = exp(eta); switch(s$fam, binomial = rbinom(n, K, plogis(eta)), poisson = , zip = rpois(n, mu), nbinom2 = rnbinom(n, mu = mu, size = par), Gamma = pmax(rgamma(n, shape = par, rate = par / mu), 1e-100)) }
  zero = function(y) if(s$fam == "zip") y * rbinom(length(y), 1, 0.7) else y
  y = zero(draw(eta)); d = data.frame(x, g = factor(g), y, f = K - y)
  form = if(K > 1) cbind(y, f) ~ x + (1 | g) else y ~ x + (1 | g); family = switch(s$fam, binomial = binomial(), poisson = , zip = poisson(), nbinom2 = glmmTMB::nbinom2(), Gamma = Gamma("log"))
  test = function(r) { old = function(w){ all = cbind(r$observedResponse, r$simulatedResponse); f = r$fittedPredictedResponse; v = apply(all - (1 - w) * f - w * rowMeans(all), 2, var)
      sign(v[1] - mean(v[-1])) * min(1, 2 * (min(sum(v[-1] >= v[1]), sum(v[-1] <= v[1])) + 1) / length(v)) }
    t = quiet(testDispersion(r, plot = FALSE)); c(v051 = old(0), master = old(1/2), new = unname(sign(t$statistic - 1) * max(t$p.value, 1e-10)), ratio = unname(t$statistic)) }
  M = quiet(if(s$pkg == "lme4") lme4::glmer(form, d, family) else glmmTMB(form, d, family, ziformula = if(s$fam == "zip") ~ 1 else ~ 0, dispformula = if(disp) ~ x else ~ 1))
  r = quiet(simulateResiduals(M)); out = c(sdFit = if(s$pkg == "lme4") attr(lme4::VarCorr(M)$g, "stddev")[[1]] else attr(VarCorr(M)$cond$g, "stddev")[[1]], dispFit = if(disp) NA else sigma(M), fit = test(r))
  agq = rep(NA_real_, 5); if(s$part == "rare" && s$fam %in% c("poisson", "binomial")) agq = tryCatch({ M2 = quiet(lme4::glmer(form, d, family, nAGQ = 25)); c(attr(lme4::VarCorr(M2)$g, "stddev")[[1]], test(quiet(simulateResiduals(M2)))) }, error = function(e) agq)
  names(agq) = c("sdAgq", "agq.v051", "agq.master", "agq.new", "agq.ratio")
  grid = seq(-6, 6, length.out = 1201) * sd; e = outer(fixed, grid, "+"); mu = exp(e)
  L = matrix(switch(s$fam, binomial = dbinom(y, K, plogis(e), log = TRUE), poisson = dpois(y, mu, log = TRUE), zip = log(0.3 * (y == 0) + 0.7 * dpois(y, mu)), nbinom2 = dnbinom(y, mu = mu, size = par, log = TRUE), Gamma = dgamma(y, par, par / mu, log = TRUE)), n)
  P = rowsum(L, g) + rep(dnorm(grid, sd = sd, log = TRUE), each = s$G); mode = grid[max.col(P, "first")]; P = exp(P - apply(P, 1, max)); means = drop(P %*% grid) / rowSums(P)
  with = function(b){ r$fittedPredictedResponse = (if(s$fam == "zip") 0.7 else 1) * (if(s$fam == "binomial") K * plogis(fixed) else exp(fixed)); r$simulatedResponse = matrix(zero(draw(rep(fixed + b[g], 250))), n); test(r) }
  c(out, agq, true = with(mode), trueMean = with(means))
}, error = function(e) conditionMessage(e))
cl = parallel::makePSOCKcluster(workers); jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(set))); set.seed(1); jobs = jobs[sample(nrow(jobs)), ]; start = Sys.time()
res = parallel::clusterApplyLB(cl, seq_len(nrow(jobs)), function(k, run, jobs, set, lib, sd) run(jobs$i[k], set[jobs$j[k], ], lib, sd), run = run, jobs = jobs, set = set, lib = lib, sd = sd); parallel::stopCluster(cl)
ok = vapply(res, is.numeric, TRUE); if(any(!ok)) print(table(substr(unlist(res[!ok]), 1, 100))); z = do.call(rbind, res[ok]); jobs = jobs[ok, ]; saveRDS(list(set = set, jobs = jobs, z = z), "fitOrTest.rds")
flag = function(p) if(all(is.na(p))) NA else sprintf("%.0f/%.0f", 100 * mean(p > 0 & p <= 0.05, na.rm = TRUE), 100 * mean(p < 0 & p >= -0.05, na.rm = TRUE)) # over/under
out = do.call(rbind, lapply(seq_len(nrow(set)), function(k){ q = z[jobs$j == k, , drop = FALSE]
  cbind(set[k, c("part", "fam", "G", "m", "K", "par", "design")], fits = nrow(q), sdFit = round(median(q[, "sdFit"]), 2), sdAgq = round(median(q[, "sdAgq"], na.rm = TRUE), 2), fit.v051 = flag(q[, "fit.v051"]), fit.master = flag(q[, "fit.master"]), fit = flag(q[, "fit.new"]), agq = flag(q[, "agq.new"]), true.v051 = flag(q[, "true.v051"]), true.master = flag(q[, "true.master"]), true = flag(q[, "true.new"]), trueMean = flag(q[, "trueMean.new"])) }))
options(width = 250); print(out, row.names = FALSE); print(difftime(Sys.time(), start))
