# ISSUE 663: why candidate A flags Bernoulli GLMMs with 2 observations per group (p 0.05, sd_b 1)
# A computed with a Newton solver for random intercepts (as in 663_edge.R), once with the fitted
# (plug-in) parameters and once with the true parameters; Pearson and deviance statistics.
# Usage: Rscript 663_bern.R   (4 workers, about 5 min). Seed 663 (parallel L'Ecuyer streams).
# Versions: R 4.6.2, lme4 2.1.0.
Sys.setenv(OMP_NUM_THREADS = 1)
library(parallel)
one = function(G){
  m = 2; n = m * G; g = factor(rep(seq_len(G), each = m)); gi = as.integer(g); x = runif(n, -1, 1)
  b0 = qlogis(0.05)
  y = rbinom(n, 1, plogis(b0 + x + rnorm(G, 0, 1)[g]))
  fit = lme4::glmer(y ~ x + (1|g), family = binomial)
  X = cbind(1, x)
  run = function(beta, sb){
    eta0 = drop(X %*% beta); sb2 = sb^2
    condMu = function(Y){ b = matrix(0, G, ncol(Y))
      if(sb2 > 1e-8) for(it in 1:200){ mu = plogis(eta0 + b[gi, , drop = FALSE])
        gr = rowsum(Y - mu, g) - b / sb2; h = rowsum(mu * (1 - mu), g) + 1 / sb2
        st = pmax(pmin(gr / h, 1), -1); b = b + st; if(max(abs(st)) < 1e-8) break }
      plogis(eta0 + b[gi, , drop = FALSE]) }
    stats = function(Y){ Y = as.matrix(Y); mu = condMu(Y)
      rbind(pear = colSums((Y - mu)^2 / (mu * (1 - mu))),
            dev = colSums(-2 * (Y * log(mu) + (1 - Y) * log(1 - mu)))) }
    Ys = matrix(rbinom(n * 100, 1, plogis(eta0 + matrix(rnorm(G * 100, 0, sb), G)[gi, ])), n)
    o = unname(stats(y)[, 1]); s = stats(Ys)
    c(pear = o[1] / mean(s[1, ]), pPear = mean(s[1, ] >= o[1]), dev = o[2] / mean(s[2, ]), pDev = mean(s[2, ] >= o[2]))
  }
  c(sing = lme4::isSingular(fit), sdHat = sqrt(lme4::VarCorr(fit)$g[1]),
    plug = run(lme4::fixef(fit), sqrt(lme4::VarCorr(fit)$g[1])), true = run(c(b0, 1), 1))
}
cl = makeCluster(4); clusterExport(cl, "one"); clusterSetRNGStream(cl, 663)
r = do.call(rbind, parLapply(cl, rep(c(100, 1000), each = 40), function(G) tryCatch(c(G = G, one(G)), error = function(e) {print(conditionMessage(e)); NULL})))
stopCluster(cl)
r = as.data.frame(r); print(aggregate(. ~ G + sing, r, mean), digits = 3)
cat("upper-tail p < 0.025 share:\n"); print(aggregate(cbind(plug.pPear, plug.pDev, true.pPear, true.pDev) ~ G, r, function(p) mean(p < .025)))
