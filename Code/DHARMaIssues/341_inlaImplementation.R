# ISSUE 341: how a generic response simulation for INLA / inlabru could be implemented
#
# Prototype for two questions (notes: 341_inlaImplementation.md):
#   A) observation noise: a table-driven simulateResponse() for common likelihoods, with the
#      inverse link and the hyperparameters taken from INLA; each family is checked by
#      simulating data with known parameters, fitting INLA, and comparing the recovered
#      parameters and the posterior predictive mean and variance with the data
#   B) conditioning per latent component: keep the posterior draw of a component
#      (conditional) or re-draw it from its prior given the drawn hyperparameters
#      (unconditional), using the prior precision matrix INLA stores per hyperparameter
#      configuration (fit$misc$configs), checked for iid, ar1, besag and rw2
#   C) what inlabru's bru_obs stores (family, E, Ntrials, scale); inspection only
#
# Usage: Rscript 341_inlaImplementation.R   (working directory: Code/DHARMaIssues; about 5 min)
# Versions: R 4.6.2, INLA 26.08.07 (compact mode), inlabru 2.15.0, Matrix 1.7-6.
# Seeds: set.seed() before each data set; inla.posterior.sample() also gets seed (its draws
# are reproducible only with both, see 341_inlaSimulation.md).

suppressMessages({library(INLA); library(inlabru); library(Matrix)})
inla.setOption(num.threads = "1:1")
cat("INLA", as.character(packageVersion("INLA")), " inlabru", as.character(packageVersion("inlabru")),
    " Matrix", as.character(packageVersion("Matrix")), "\n")

## A) observation noise ----------------------------------------------------------------------

# One line per family: mu = inverse link of eta (response mean before E / Ntrials), h = the
# likelihood hyperparameters of the draw, on the user scale, in INLA's order. Parametrisations
# as in inla.doc(<family>) and checked below by parameter recovery.
simTable = list(
  poisson              = function(n, mu, h, E, Ntrials, scale) rpois(n, E * mu),
  binomial             = function(n, mu, h, E, Ntrials, scale) rbinom(n, Ntrials, mu),
  nbinomial            = function(n, mu, h, E, Ntrials, scale) rnbinom(n, mu = E * mu, size = h[1]),
  gaussian             = function(n, mu, h, E, Ntrials, scale) rnorm(n, mu, 1 / sqrt(h[1] * scale)),
  zeroinflatedpoisson1 = function(n, mu, h, E, Ntrials, scale) rpois(n, E * mu) * rbinom(n, 1, 1 - h[1]),
  gamma                = function(n, mu, h, E, Ntrials, scale) rgamma(n, shape = h[1] * scale, rate = h[1] * scale / mu),
  beta                 = function(n, mu, h, E, Ntrials, scale) rbeta(n, mu * h[1] * scale, (1 - mu) * h[1] * scale)
)

# generic part: inverse link and number of likelihood hyperparameters from INLA's model table
simulateResponse = function(family, eta, hyper, E = 1, Ntrials = 1, scale = 1, link = "default") {
  lk = inla.models()$likelihood[[family]]
  if (is.null(simTable[[family]])) stop("no simulation for family ", family)
  if (link == "default") link = lk$link[2]          # first entry after "default" is the default link
  invlink = get(paste0("inla.link.inv", link), asNamespace("INLA"))
  simTable[[family]](length(eta), invlink(eta), hyper, E, Ntrials, scale)
}

# simulate one draw per column from a fitted inla object (observation i = predictor i)
simulateFit = function(fit, nSim, seed, E = 1, Ntrials = 1, scale = 1) {
  set.seed(seed)
  draws = inla.posterior.sample(nSim, fit, seed = seed)
  n = length(fit$.args$data[[1]])
  fam = fit$.args$family
  nh = length(inla.models()$likelihood[[fam]]$hyper)  # likelihood hyperparameters come first
  sapply(draws, function(d) {
    h = if (nh) d$hyperpar[seq_len(nh)] else numeric(0)
    simulateResponse(fam, d$latent[paste0("Predictor:", 1:n), 1], h, E, Ntrials, scale)
  })
}

lk = inla.models()$likelihood
cat("INLA likelihoods:", length(lk), " discrete:", sum(sapply(lk, function(m) isTRUE(m$discrete))),
    " survival:", sum(sapply(lk, function(m) isTRUE(m$survival))), "\n")

cat("\n== A) parameter recovery (n = 2000, seeds 1-5) and posterior predictive moments (seed 1)\n")
truth = list(nbinomial = c(size = 2), gaussian = c(prec = 4), zeroinflatedpoisson1 = c(p0 = 0.3),
             gamma = c(prec = 3), beta = c(phi = 10))
inCI = function(s, true) s[, "0.025quant"] <= true & true <= s[, "0.975quant"]
recov = list()
for (fam in names(simTable)) {
  est = cover = NULL
  b = if (fam %in% c("binomial", "beta")) c(0, 1) else c(0.5, 0.5)
  for (seed in 1:5) {
    set.seed(seed)
    n = 2000; x = runif(n, -1, 1)
    Ntr = if (fam == "binomial") sample(1:20, n, TRUE) else 1
    E = if (fam %in% c("poisson", "nbinomial", "zeroinflatedpoisson1")) runif(n, 0.5, 2) else 1
    sc = if (fam %in% c("gaussian", "gamma", "beta")) runif(n, 0.5, 2) else 1
    y = simulateResponse(fam, b[1] + b[2] * x, truth[[fam]], E, Ntr, sc)
    fit = inla(y ~ x, family = fam, data = data.frame(y, x), E = E, Ntrials = Ntr, scale = sc,
               control.compute = list(config = TRUE))
    hp = fit$summary.hyperpar
    s = rbind(fit$summary.fixed[, c("mean", "0.025quant", "0.975quant")],
              if (NROW(hp)) hp[1, c("mean", "0.025quant", "0.975quant")])
    tr = c(b, truth[[fam]])
    est = rbind(est, s[, "mean"]); cover = rbind(cover, inCI(as.matrix(s), tr))
    if (seed == 1) {
      sim = simulateFit(fit, 500, seed = 1, E = E, Ntrials = Ntr, scale = sc)
      mom = c(meanY = mean(y), meanSim = mean(sim), varY = var(y), varSim = mean(apply(sim, 2, var)),
              pitKS = suppressWarnings(ks.test(rowMeans(sim < y) + runif(n) * rowMeans(sim == y), "punif"))$p.value)
    }
  }
  nm = c("intercept", "slope", if (NROW(hp)) rownames(hp)[1])
  recov[[fam]] = data.frame(family = fam,
    estimate = paste(sprintf("%s %.2f (true %.2f, in 95%% CI %d/5)", nm, colMeans(est), tr, colSums(cover)), collapse = "; "),
    t(round(mom, 3)))
}
print(do.call(rbind, recov), row.names = FALSE)

## B) conditioning per latent component -----------------------------------------------------

# For each joint posterior draw, re-draw the components in 'redraw' from their prior given the
# draw's hyperparameters, and rebuild the linear predictor with INLA's observation matrix A.
# Generic for all f() models: INLA stores, per hyperparameter configuration, the prior
# precision matrix of the latent field (Qprior, upper triangle, latent field without the
# predictor) and A (predictor = A %*% latent). Draws of inla.posterior.sample() take their
# hyperparameters from these configurations.
# positions of a component in the latent field without the predictor
compIdx = function(fit, tag) {
  cf = fit$misc$configs; j = which(cf$contents$tag == tag)
  cf$contents$start[j] - cf$npred + seq_len(cf$contents$length[j]) - 1
}

redrawComponents = function(fit, draws, redraw) {
  cf = fit$misc$configs
  th = t(sapply(cf$config, function(k) k$theta))
  lapply(draws, function(d) {
    x = d$latent[-seq_len(cf$npred), 1]
    # find the configuration of this draw from its hyperparameters (internal scale)
    tht = sapply(seq_along(d$hyperpar), function(i)
      fit$misc$to.theta[[i]](d$hyperpar[[i]]))
    dist = rowSums(abs(sweep(th, 2, tht)))
    k = which.min(dist)
    Qp = cf$config[[k]]$Qprior
    for (tag in redraw) {
      i = compIdx(fit, tag)
      # Intrinsic models (besag, rw1, rw2, ...) have an improper prior; INLA stores their
      # Qprior with 1e-4 added to the diagonal, so the null space has eigenvalue 1e-4. There, the posterior
      # draw is kept and only the proper part is re-drawn (dense eigen decomposition: fine for
      # a prototype, not for large spatial models, where inla.qsample() with constraints
      # would be needed).
      e = eigen(as.matrix(forceSymmetric(Qp[i, i], uplo = "U")), symmetric = TRUE)
      null = e$values < 1e-3   # threshold for the 1e-4 added by INLA; fails if tau is very small
      V = e$vectors[, !null, drop = FALSE]
      x[i] = x[i] - V %*% crossprod(V, x[i]) + V %*% (rnorm(sum(!null)) / sqrt(e$values[!null]))
    }
    list(latent = x, eta = as.vector(cf$A %*% x), config = k, dist = dist[k])
  })
}

cat("\n== B) re-drawing components from the prior (one fit, 500 draws)\n")
set.seed(2)
G = 10; T = 30; n = G * T
d = data.frame(x = runif(n), g = rep(1:G, each = T), t = rep(1:T, G))
truthAR = as.numeric(arima.sim(list(ar = 0.7), T, sd = 0.3 * sqrt(1 - 0.7^2)))
d$y = rpois(n, exp(0.5 + d$x + rnorm(G, sd = 0.5)[d$g] + truthAR[d$t]))
fit = inla(y ~ x + f(g, model = "iid") + f(t, model = "ar1"), family = "poisson", data = d,
           control.compute = list(config = TRUE))
set.seed(3)
draws = inla.posterior.sample(500, fit, seed = 3L)
cond = redrawComponents(fit, draws, character(0))
cat("predictor rebuilt from A without re-drawing, max abs difference:",
    max(sapply(seq_along(draws), function(s) max(abs(cond[[s]]$eta - draws[[s]]$latent[1:n, 1])))), "\n")
unc = redrawComponents(fit, draws, c("g", "t"))
gi = compIdx(fit, "g"); ti = compIdx(fit, "t")
hp = t(sapply(draws, function(s) s$hyperpar))
zg = sapply(seq_along(unc), function(s) unc[[s]]$latent[gi] * sqrt(hp[s, 1]))   # standardised iid
zt = sapply(seq_along(unc), function(s) unc[[s]]$latent[ti] * sqrt(hp[s, 2]))   # ar1, marginal prec
lag1est = function(v) sum(v[-1] * v[-T]) / sum(v^2)
lag1 = sapply(seq_along(unc), function(s) lag1est(unc[[s]]$latent[ti]))
lag1ref = sapply(hp[, 3], function(rho) lag1est(as.numeric(arima.sim(list(ar = rho), T, n.start = 100))))
cat("iid re-drawn, standardised: mean", round(mean(zg), 3), " sd", round(sd(as.vector(zg)), 3), "(expected 0, 1)\n")
cat("ar1 re-drawn, standardised by marginal precision: sd", round(sd(as.vector(zt)), 3), "(expected 1)\n")
cat("ar1 lag-1 autocorrelation of re-drawn fields: mean", round(mean(lag1), 3),
    " mean rho of the draws", round(mean(hp[, 3]), 3),
    " reference: same estimator on AR(1) series with the drawn rho", round(mean(lag1ref), 3), "\n")
cat("configurations used by the 500 draws:", length(unique(sapply(unc, `[[`, "config"))), "of",
    length(fit$misc$configs$config), "; largest distance draw - configuration:",
    signif(max(sapply(unc, `[[`, "dist")), 2), "\n")

cat("\n== B) intrinsic models: besag and rw2\n")
set.seed(4)
nb = 25; W = Matrix(0, nb, nb)
for (i in 1:(nb - 1)) W[i, i + 1] = W[i + 1, i] = 1        # a line graph as neighbourhood
d2 = data.frame(x = runif(300), area = sample(1:nb, 300, TRUE), tt = sample(1:20, 300, TRUE))
d2$y = rpois(300, exp(0.5 + d2$x + sin(d2$tt / 4) * 0.5 + cumsum(rnorm(nb, sd = 0.2))[d2$area]))
fit2 = inla(y ~ x + f(area, model = "besag", graph = W) + f(tt, model = "rw2"), family = "poisson",
            data = d2, control.compute = list(config = TRUE))
cf2 = fit2$misc$configs
for (tag in c("area", "tt")) {
  i = compIdx(fit2, tag)
  ev = eigen(as.matrix(forceSymmetric(cf2$config[[1]]$Qprior[i, i], uplo = "U")), symmetric = TRUE,
             only.values = TRUE)$values
  cat(tag, ": smallest eigenvalues of Qprior", paste(signif(tail(ev, 3), 2), collapse = " "),
      " largest", signif(ev[1], 2), "\n")
}
cat("constraints in configs: ", NROW(cf2$constr$A), "rows (sum-to-zero for besag and rw2)\n")
set.seed(6)
draws2 = inla.posterior.sample(500, fit2, seed = 6L)
unc2 = redrawComponents(fit2, draws2, c("area", "tt"))
hp2 = t(sapply(draws2, function(s) s$hyperpar))
ai = compIdx(fit2, "area"); ri = compIdx(fit2, "tt")
za = sapply(seq_along(unc2), function(s) diff(unc2[[s]]$latent[ai]) * sqrt(hp2[s, 1]))
zr = sapply(seq_along(unc2), function(s) diff(unc2[[s]]$latent[ri], differences = 2) * sqrt(hp2[s, 2]))
cat("besag (line graph) re-drawn, neighbour differences standardised: sd", round(sd(as.vector(za)), 3), "(expected 1)\n")
cat("rw2 re-drawn, second differences standardised: sd", round(sd(as.vector(zr)), 3), "(expected 1)\n")
cat("sum-to-zero kept: max |sum|", signif(max(abs(sapply(unc2, function(u) c(sum(u$latent[ai]), sum(u$latent[ri]))))), 2), "\n")

## C) inlabru: what bru_obs stores -------------------------------------------------------------

cat("\n== C) inlabru bru_obs\n")
set.seed(5)
d3 = data.frame(x = runif(100), y = rbinom(100, 5, 0.4), N = 5)
fb = bru(~ Intercept(1) + x, bru_obs(y ~ ., family = "binomial", data = d3, Ntrials = d3$N))
lh = as_bru_obs_list(fb)[[1]]
cat("bru_obs fields:", paste(names(lh), collapse = ", "), "\n")
cat("family:", lh$family, "\n"); str(lh$response_data[c("BRU_E", "BRU_Ntrials", "BRU_scale")])
