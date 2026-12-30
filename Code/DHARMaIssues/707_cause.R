# Run: Rscript 707_cause.R <library with DHARMa> <workers> <data sets per model> [rows]; glmmTMB 1.1.15.2, R 4.6.2, Windows; seeds 1 to nSets, results in 663.md for 100 data sets (5 minutes with 14 workers)
# Cause of the bias (#707): simulations with fitted (shrunk) or true random effects, fitted or true dispersion, and variance phi * mu^p with p from 1 to 2 (Tweedie)
a = commandArgs(TRUE); L = normalizePath(a[1]); W = as.integer(a[2]); N = as.integer(a[3]); library(parallel)
s = data.frame(fam = c("gaussian","nbinom1","nbinom2","Gamma","tweedie","tweedie","tweedie","tweedie"), p = c(0,1,2,2,1.1,1.4,1.7,1.9), b0 = c(0,1.5,1.5,1,1.5,1.5,1.5,1.5), disp = c(1,2,2,.5,1,1,1,.7), sd = c(1,.5,.5,.5,.5,.5,.5,.5))
if(length(a) > 3) s = s[eval(parse(text = a[4])), ]
run = function(i, s) tryCatch({
  set.seed(i); G = 300; d = data.frame(g = factor(rep(1:G, each = 3)), x = runif(3 * G, -1, 1)); n = nrow(d); b = rnorm(G, sd = s$sd)
  gen = function(eta, f, p) { m = exp(eta); switch(s$fam, gaussian = rnorm(n, eta, f), nbinom1 = rnbinom(n, mu = m, size = m / f), nbinom2 = rnbinom(n, mu = m, size = f), Gamma = rgamma(n, 1 / f, 1 / f / m),
    tweedie = { k = rpois(n, m^(2 - p) / (f * (2 - p))); ifelse(k > 0, rgamma(n, pmax(k, 1) * (2 - p) / (p - 1), scale = f * (p - 1) * m^(p - 1)), 0) }) }
  e = s$b0 + d$x; d$y = gen(e + b[d$g], s$disp, s$p)
  fam = switch(s$fam, gaussian = gaussian(), nbinom1 = glmmTMB::nbinom1(), nbinom2 = glmmTMB::nbinom2(), Gamma = Gamma("log"), tweedie = glmmTMB::tweedie())
  M = suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), data = d, family = fam)); if(!is.finite(logLik(M))) stop("fit")
  f = sigma(M); if(s$fam == "Gamma") f = f^2; pw = if(s$fam == "tweedie") glmmTMB::family_params(M) else s$p
  e0 = predict(M, type = "link", re.form = NA); h = predict(M, type = "link"); f0 = fam$linkinv(e0); sg = attr(glmmTMB::VarCorr(M)$cond$g, "stddev")
  test = function(sim, new) { S = replicate(250, sim()); ce = if(new) (f0 + rowMeans(cbind(d$y, S))) / 2 else f0; v = apply(cbind(d$y, S) - ce, 2, var); q = v[-1]; c(v[1] / mean(q), min(sum(q >= v[1]) + 1, sum(q <= v[1]) + 1) / 251 * 2) }
  c(test(function() gen(h, f, pw), TRUE), test(function() gen(h, s$disp, s$p), TRUE), test(function() gen(e0 + b[d$g], f, pw), FALSE), test(function() gen(e0 + rnorm(G, sd = sg)[d$g], f, pw), FALSE), test(function() gen(h, f, pw), FALSE), f, sg)
}, error = function(e) rep(NA_real_, 12))
cl = makeCluster(W); clusterExport(cl, "L"); invisible(clusterEvalQ(cl, {.libPaths(c(L, .libPaths())); library(glmmTMB); NULL}))
for(j in seq_len(nrow(s))) { r = parSapplyLB(cl, seq_len(N), run, s = s[j, ]); r = r[, !is.na(r[1, ]), drop = FALSE]
  cat(sprintf("%-8s p %.1f n %d |", s$fam[j], s$p[j], ncol(r)), sapply(1:5, function(k) sprintf("%s %.2f (%.0f %%) |", c("0.6.0:", "0.6.0, true dispersion:", "true RE:", "new RE (uncond.):", "0.5.1:")[k], mean(r[2 * k - 1, ]), 100 * mean(r[2 * k, ] < .05))), sprintf("disp %.2f/%.2f sd %.2f/%.2f\n", mean(r[11, ]), s$disp[j], mean(r[12, ]), s$sd[j])) }
stopCluster(cl)
