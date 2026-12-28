# ISSUE 59: effect of the prior on DHARMa residuals of Bayesian models
#
# Question: how do prior strength, prior location and sample size change the DHARMa
# tests of correctly specified Bayesian models, compared with MLE fits and with real
# model errors? Notes and results: 59_priorEffect.md.
#
# Models (Poisson with log link, correctly specified unless the data contain a model error):
#   glm    y ~ b0 + b1 x1 + b2 x2, n = 20 to 2000, informative prior only on b1 (truth: 1)
#   glmm   y ~ b0 + b1 x + u_g, u_g ~ N(0, tau^2), informative prior only on tau (truth: 0.5)
#   small  y ~ b0 + 2 or 7 slopes, n = 10 (only 2 slopes) to 80, equally wide priors on all slopes
#   cases  y ~ b0 + 5 slopes, n = 20 or 200, Poisson and negative binomial (theta = 2): weak priors,
#          strong priors at the truth, and strong priors with a wrong slope, intercept or dispersion
# Posteriors without MCMC: importance resampling from a multivariate t proposal around the
# posterior mode; for glmm, the random intercepts are integrated out numerically and drawn
# from their exact full conditional. Part "check" compares this with MCMC (Stan).
#
# Usage (working directory: Code/DHARMaIssues): Rscript 59_priorEffect.R <part>
#   glm, glmm, small, cases   simulations, results in 59_<part>.rds (ignored by git)
#   summary            rejection rates of all settings
#                      The printed table is kept: Rscript 59_priorEffect.R summary > 59_priorEffect.txt
#   figure             figure of part cases in the vignette, DHARMa/vignettes/effectOfPrior.png
#   check              comparison with Stan (needs rstan)
# Environment: NREP (data sets per setting), NCORES
#
# Results in the notes: NREP = 500; 2.8 h (glm), 33 min (glmm), 37 min (small) and 37 min (cases) on 6 cores of an
# Apple M5 Pro; R 4.6.2, DHARMa 0.6.0 (a97143c), qgam 2.0.0, mgcv 1.9-4.
# Part check: R 4.6.2, rstan 2.39.1 (Windows).
#
# Seeds: data set r of setting s uses seed 1e5 * s + r (glm), 1e5 * (100 + s) + r (glmm) and
# 1e5 * (200 + s) + r (small) and 1e5 * (300 + s) + r (cases); all priors are fitted to the same data.

args = commandArgs(TRUE)
part = args[1]
nRep = as.integer(Sys.getenv("NREP", "50"))
nCores = as.integer(Sys.getenv("NCORES", "6"))
nSim = 250

# ---- posterior sampling ----

# importance resampling: logPost takes a matrix of parameters (rows = draws)
sampleImportance = function(logPost, start, nDraws, nProp = 2000) {
  opt = optim(start, function(p) -logPost(matrix(p, 1)), method = "BFGS", hessian = TRUE)
  R = chol(solve(opt$hessian))
  p = length(start); df = 5
  z = matrix(rnorm(nProp * p), nProp) / sqrt(rchisq(nProp, df) / df)
  prop = sweep(z %*% R, 2, opt$par, "+")
  lw = logPost(prop) + (df + p) / 2 * log1p(rowSums(z^2) / df)
  w = exp(lw - max(lw))
  list(draws = prop[sample.int(nProp, nDraws, replace = TRUE, prob = w), , drop = FALSE],
       ess = sum(w)^2 / sum(w^2) / nProp)
}

logPostGLM = function(y, X, m, s) function(B) {
  eta = X %*% t(B)
  colSums(y * eta - exp(eta)) - 0.5 * colSums(((t(B) - m) / s)^2)
}

# log marginal likelihood of a group with sum of counts S and expected sum E = sum(exp(eta)),
# integrated over u ~ N(0, tau^2) on a grid of mode +- 6 sd (trapezoidal rule)
uGrid = seq(-6, 6, by = 0.25)
groupPosterior = function(S, E, tau) {
  u = log((S + 0.5) / (E + 0.5)) * tau^2 / (tau^2 + 1 / (S + 0.5))
  for (i in 1:12) u = u - pmax(pmin((E * exp(u) - S + u / tau^2) / (E * exp(u) + 1 / tau^2), 1), -1)
  sd = 1 / sqrt(E * exp(u) + 1 / tau^2)
  U = u + outer(sd, uGrid)
  list(U = U, logDens = S * U - E * exp(U) - U^2 / (2 * tau^2) - log(tau), sd = sd)
}

logPostGLMM = function(y, X, g, m, s, tauPrior) {
  S = as.vector(rowsum(y, g)); yX = colSums(y * X); G = length(S)
  function(P) {
    B = P[, 1:2, drop = FALSE]; tau = exp(P[, 3]); k = nrow(P)
    E = rowsum(exp(X %*% t(B)), g)
    gp = groupPosterior(rep(S, k), as.vector(E), rep(tau, each = G))
    top = do.call(pmax, as.data.frame(gp$logDens))
    marg = top + log(rowSums(exp(gp$logDens - top)) * gp$sd)
    drop(B %*% yX) + colSums(matrix(marg, G)) - 0.5 * colSums(((t(B) - m) / s)^2) + tauPrior(P[, 3])
  }
}

# one draw of the random intercepts per parameter draw (inverse cdf on the grid)
drawRE = function(P, y, X, g) {
  S = as.vector(rowsum(y, g)); G = length(S); k = nrow(P)
  E = rowsum(exp(X %*% t(P[, 1:2, drop = FALSE])), g)
  gp = groupPosterior(rep(S, k), as.vector(E), rep(exp(P[, 3]), each = G))
  d = exp(gp$logDens - do.call(pmax, as.data.frame(gp$logDens)))
  cs = t(apply(d, 1, cumsum))
  idx = pmin(rowSums(cs < runif(G * k) * cs[, ncol(cs)]) + 1, ncol(cs))
  matrix(gp$U[cbind(seq_along(idx), idx)] + (runif(G * k) - 0.5) * 0.25 * gp$sd, G)
}

# ---- DHARMa tests ----

runTests = function(sim, y, fitted, x) {
  d = suppressMessages(createDHARMa(sim, y, fitted, integerResponse = TRUE, seed = FALSE))
  disp = testDispersion(d, plot = FALSE)
  quant = function(pred) tryCatch(suppressWarnings(suppressMessages(
    testQuantiles(d, predictor = pred, plot = FALSE)$p.value)), error = function(e) NA)
  c(uniformity = suppressWarnings(testUniformity(d, plot = FALSE)$p.value),
    dispersion = disp$p.value, dispersionRatio = unname(disp$statistic),
    outliers = suppressMessages(testOutliers(d, plot = FALSE)$p.value),
    quantFitted = quant(fitted), quantPredictor = quant(x),
    sdResiduals = sd(d$scaledResiduals), # 0.289 for uniform residuals
    slope = unname(coef(lm(d$scaledResiduals ~ x))[2])) # size of the linear trend, residuals are in [0, 1]
}
simPois = function(mu) matrix(rpois(length(mu), mu), nrow(mu))

# ---- settings ----

bTrue = c(0.5, 1, 0.5)
glmData = expand.grid(n = c(20, 50, 100, 200, 500, 1000, 2000),
                      data = c("correct", "priorDrawn", "overdispersion", "quadratic"), stringsAsFactors = FALSE)
glmData = subset(glmData, data == "correct" | n <= 500)
glmPriors = expand.grid(sd = c(0.5, 0.2, 0.1, 0.05), mean = c(1, 0)) # 1 = truth, 0 = shrinkage to zero
glmPriors = rbind(data.frame(sd = 10, mean = 0), glmPriors)

glmmData = data.frame(groups = c(10, 50, 50), perGroup = c(20, 4, 20))
tauTrue = 0.5
glmmPriors = data.frame(name = c("weak", "correct", "tooSmall", "tooLarge"),
                        median = c(0.5, 0.5, 0.1, 2.5), sdlog = c(2, 0.2, 0.2, 0.2))

oneGLM = function(s, r) {
  set.seed(1e5 * s + r)
  n = glmData$n[s]; type = glmData$data[s]
  X = cbind(1, runif(n, -1, 1), runif(n, -1, 1)); x = X[, 2]
  eps = if (type == "overdispersion") rnorm(n, sd = 0.5) else 0
  quad = if (type == "quadratic") 1 * (x^2 - 1/3) else 0
  mkY = function(b) rpois(n, exp(drop(X %*% b) + eps + quad))
  y = mkY(bTrue)
  row = function(method, mean, sd, est, ess, res) data.frame(n, data = type, r, method, mean, sd, est, ess, t(res))
  fitPrior = function(m, sd, y) {
    post = sampleImportance(logPostGLM(y, X, c(0, m, 0), c(10, sd, 10)), c(log(mean(y) + 0.1), m, 0), nSim)
    mu = exp(X %*% t(post$draws))
    row("Bayes", m, sd, mean(post$draws[, 2]), post$ess, runTests(simPois(mu), y, apply(mu, 1, median), x))
  }
  if (type == "priorDrawn") { # truth drawn from each informative prior centered at 1
    pr = glmPriors[glmPriors$mean == 1, ]
    return(do.call(rbind, lapply(pr$sd, function(sd) fitPrior(1, sd, mkY(c(0.5, rnorm(1, 1, sd), 0.5))))))
  }
  priors = if (type == "correct") glmPriors else subset(glmPriors, sd == 10 | sd %in% c(0.2, 0.1)) # fewer priors for data with a model error
  fit = suppressWarnings(glm.fit(X, y, family = poisson()))
  muRep = function(mu) matrix(mu, n, nSim)
  muTrue = exp(drop(X %*% bTrue))
  rbind(row("MLE", NA, NA, fit$coefficients[2], NA, runTests(simPois(muRep(fit$fitted.values)), y, fit$fitted.values, x)),
        row("true", NA, NA, bTrue[2], NA, runTests(simPois(muRep(muTrue)), y, muTrue, x)),
        do.call(rbind, Map(function(m, sd) fitPrior(m, sd, y), priors$mean, priors$sd)))
}

# few data and wide priors: normal(0, sd) priors on all slopes; slopes after the second are truly zero
smallData = expand.grid(n = c(10, 20, 40, 80), slopes = c(2, 7), data = c("correct", "overdispersion"), stringsAsFactors = FALSE)
smallData = subset(smallData, !(n == 10 & slopes == 7)) # importance sampling not reliable there (effective share down to 0.001)
oneSmall = function(s, r) {
  set.seed(1e5 * (200 + s) + r)
  n = smallData$n[s]; k = smallData$slopes[s]; type = smallData$data[s]
  X = cbind(1, matrix(runif(n * k, -1, 1), n)); x = X[, 2]; b = c(bTrue, rep(0, k - 2))
  y = rpois(n, exp(drop(X %*% b) + (if (type == "overdispersion") rnorm(n, sd = 0.5) else 0)))
  row = function(method, sd, ess, res) data.frame(n, slopes = k, data = type, r, method, sd, ess, t(res))
  muRep = function(mu) matrix(mu, n, nSim)
  muTrue = exp(drop(X %*% b))
  fit = suppressWarnings(glm.fit(X, y, family = poisson()))
  rbind(row("MLE", NA, NA, runTests(simPois(muRep(fit$fitted.values)), y, fit$fitted.values, x)),
        row("true", NA, NA, runTests(simPois(muRep(muTrue)), y, muTrue, x)),
        do.call(rbind, lapply(c(10, 1), function(sd) {
          post = sampleImportance(logPostGLM(y, X, 0, c(10, rep(sd, k))), c(log(mean(y) + 0.1), rep(0, k)), nSim, 40000)
          mu = exp(X %*% t(post$draws))
          row("Bayes", sd, post$ess, runTests(simPois(mu), y, apply(mu, 1, median), x))
        })))
}

oneGLMM = function(s, r) {
  set.seed(1e5 * (100 + s) + r)
  G = glmmData$groups[s]; n = G * glmmData$perGroup[s]
  g = rep(1:G, length.out = n); X = cbind(1, runif(n, -1, 1)); x = X[, 2]
  y = rpois(n, exp(drop(X %*% bTrue[1:2]) + rnorm(G, sd = tauTrue)[g]))
  start = c(log(mean(y) + 0.1), 0, log(tauTrue))
  row = function(method, prior, sims, tau, ess, res) data.frame(groups = G, perGroup = n / G, r, method, prior, sims, tau, ess, t(res))
  both = function(method, prior, P, U, tau, ess) {
    eta = X %*% t(P[, 1:2]); pop = exp(apply(eta, 1, median)) # population-level prediction, see 341_inlaSimulation.md
    Unew = matrix(rnorm(G * nSim), G) * rep(exp(P[, 3]), each = G)
    rbind(row(method, prior, "conditional", tau, ess, runTests(simPois(exp(eta + U[g, ])), y, pop, x)),
          row(method, prior, "unconditional", tau, ess, runTests(simPois(exp(eta + Unew[g, ])), y, pop, x)))
  }
  bayes = lapply(seq_len(nrow(glmmPriors)), function(i) {
    p = glmmPriors[i, ]
    post = sampleImportance(logPostGLMM(y, X, g, 0, 10, function(lt) dnorm(lt, log(p$median), p$sdlog, log = TRUE)), start, nSim)
    both("Bayes", p$name, post$draws, drawRE(post$draws, y, X, g), median(exp(post$draws[, 3])), post$ess)
  })
  # maximum likelihood: point estimates of the parameters and the modes of the random intercepts
  ll = logPostGLMM(y, X, g, 0, Inf, function(lt) 0)
  ml = optim(start, function(p) -ll(matrix(p, 1)), method = "L-BFGS-B", lower = c(-10, -10, log(1e-3)), upper = c(10, 10, 3))$par
  gp = groupPosterior(as.vector(rowsum(y, g)), as.vector(rowsum(exp(drop(X %*% ml[1:2])), g)), rep(exp(ml[3]), G))
  U = matrix(gp$U[, uGrid == 0], G, nSim)
  rbind(both("MLE", NA, matrix(ml, nSim, 3, byrow = TRUE), U, exp(ml[3]), NA), do.call(rbind, bayes))
}

# few or many data, weak or strong priors, strong priors right or wrong in one parameter
casesData = data.frame(n = c(20, 200, 20, 200, 200), family = c("poisson", "poisson", "nbinom", "nbinom", "poisson"),
                       rho = c(0, 0, 0, 0, 0.8)) # rho: correlation of the first two predictors (before transformation to uniform)
oneCase = function(s, r) {
  set.seed(1e5 * (300 + s) + r)
  n = casesData$n[s]; nb = casesData$family[s] == "nbinom"; rho = casesData$rho[s]
  X = cbind(1, matrix(runif(n * 5, -1, 1), n)); x = X[, 2]
  if (rho > 0) X[, 3] = 2 * pnorm(rho * qnorm((x + 1) / 2) + sqrt(1 - rho^2) * qnorm((X[, 3] + 1) / 2)) - 1
  truth = c(bTrue, 0, 0, 0, if (nb) log(2)); p = length(truth) # the last parameter of nbinom is log(theta)
  mu0 = exp(drop(X %*% truth[1:6]))
  y = if (nb) rnbinom(n, mu = mu0, size = 2) else rpois(n, mu0)
  logLik = function(P) {
    eta = X %*% t(P[, 1:6, drop = FALSE])
    if (!nb) return(colSums(y * eta - exp(eta)))
    th = rep(exp(P[, 7]), each = n)
    colSums(matrix(lgamma(y + th) - lgamma(th) + th * log(th) + y * eta - (y + th) * log(th + exp(eta)), n))
  }
  # priors: means and standard deviations
  weak = list(m = c(rep(0, 6), if (nb) 1), s = c(rep(10, 6), if (nb) 1.5))
  right = list(m = truth, s = c(rep(0.1, 6), if (nb) 0.2))
  wrong = function(prior, i, value) { prior$m[i] = value; prior$s[i] = right$s[i]; prior } # strong and wrong for parameter i, 10 prior SD off
  priors = list(weak = weak, right = right, slope = wrong(right, 2, 0), intercept = wrong(right, 1, 1.5),
                slopeOnly = wrong(weak, 2, 0), interceptOnly = wrong(weak, 1, 1.5)) # Only: weak priors for the other parameters
  if (nb) priors = c(priors, list(dispersion = wrong(right, 7, log(2) + 2), dispersionOnly = wrong(weak, 7, log(2) + 2)))
  row = function(prior, P, ess) {
    mu = exp(X %*% t(P[, 1:6]))
    sim = if (nb) matrix(rnbinom(length(mu), mu = mu, size = rep(exp(P[, 7]), each = n)), n) else simPois(mu)
    fitted = apply(mu, 1, median)
    out = data.frame(n, family = casesData$family[s], rho, r, prior, ess, theta = if (nb) median(exp(P[, 7])) else NA,
                     est = median(P[, 2]), t(runTests(sim, y, fitted, x)))
    d = suppressMessages(createDHARMa(sim, y, fitted, integerResponse = TRUE, seed = FALSE))
    out$residuals = I(list(d$scaledResiduals)); out$x = I(list(x))
    out
  }
  start = c(log(mean(y) + 0.1), rep(0, 5), if (nb) 1)
  ml = optim(start, function(b) -logLik(matrix(b, 1)), method = "L-BFGS-B", lower = -8, upper = 8)$par
  rbind(row("MLE", matrix(ml, nSim, p, byrow = TRUE), NA), row("true", matrix(truth, nSim, p, byrow = TRUE), NA),
        do.call(rbind, lapply(names(priors), function(i) {
          m = priors[[i]]$m; sd = priors[[i]]$s
          post = sampleImportance(function(P) logLik(P) - 0.5 * colSums(((t(P) - m) / sd)^2),
                                  pmin(pmax(start, m - 2 * sd), m + 2 * sd), nSim, 20000)
          row(i, post$draws, post$ess)
        })))
}

run = function(fun, settings) {
  tasks = expand.grid(r = seq_len(nRep), s = settings)
  tasks = tasks[sample(nrow(tasks)), ] # balance the load
  cl = parallel::makeCluster(nCores)
  on.exit(parallel::stopCluster(cl))
  parallel::clusterExport(cl, setdiff(ls(globalenv()), c("cl")), envir = globalenv())
  parallel::clusterEvalQ(cl, {
    Sys.setenv(OMP_NUM_THREADS = 1)
    suppressMessages(if (nzchar(Sys.getenv("DHARMA_LIB"))) library(DHARMa, lib.loc = Sys.getenv("DHARMA_LIB")) else
      pkgload::load_all("../../DHARMa", quiet = TRUE, export_all = FALSE))
    NULL
  })
  res = parallel::clusterMap(cl, function(s, r) tryCatch(fun(s, r), error = function(e) list(s = s, r = r, error = conditionMessage(e))),
                             tasks$s, tasks$r, MoreArgs = NULL, .scheduling = "dynamic")
  failed = !vapply(res, is.data.frame, TRUE)
  if (any(failed)) { cat("failed tasks:", sum(failed), "\n"); print(utils::head(do.call(rbind, lapply(res[failed], as.data.frame)))) }
  out = do.call(rbind, res[!failed])
  attr(out, "session") = parallel::clusterEvalQ(cl[1], sessionInfo())[[1]]
  out
}

if (part %in% c("glm", "glmm", "small", "cases")) {
  t0 = Sys.time()
  set.seed(1)
  fun = list(glm = oneGLM, glmm = oneGLMM, small = oneSmall, cases = oneCase)[[part]]
  settings = as.integer(strsplit(Sys.getenv("SETTINGS", ""), ",")[[1]])
  if (!length(settings)) settings = seq_len(nrow(list(glm = glmData, glmm = glmmData, small = smallData, cases = casesData)[[part]]))
  res = run(fun, settings)
  saveRDS(res, paste0("59_", part, ".rds"))
  print(Sys.time() - t0)
}

# The simulations were run before #691, when the p-value of testDispersion() was 2 * b / nSim. It is converted
# here to 2 * (b + 1) / (nSim + 1), as calculated since #691 (ab4aed3); the other tests used here are not affected.
# Results of a new run with DHARMa since #691 are not multiples of 2 / nSim and stay as they are.
readResults = function(f) {
  d = readRDS(f)
  b = d$dispersion * nSim / 2
  if (all(abs(b - round(b)) < 1e-6)) d$dispersion = pmin(2 * (round(b) + 1) / (nSim + 1), 1)
  d
}

if (part == "summary") {
  tests = c("uniformity", "dispersion", "outliers", "quantFitted", "quantPredictor")
  summarise = function(d, by) {
    key = interaction(d[by], drop = TRUE, lex.order = TRUE)
    do.call(rbind, lapply(split(d, key), function(z) cbind(z[1, by], N = nrow(z),
      round(100 * t(colMeans(z[tests] < 0.05, na.rm = TRUE)), 1), dispRatio = round(median(z$dispersionRatio), 2), sdRes = round(mean(z$sdResiduals), 3),
      slope = round(mean(z$slope), 3), medianEss = round(median(z$ess), 2), minEss = round(min(z$ess), 3), NAs = sum(is.na(z[tests])))))
  }
  options(width = 200)
  for (p in c("glm", "glmm", "small", "cases")) if (file.exists(f <- paste0("59_", p, ".rds"))) {
    d = readResults(f)
    by = list(glm = c("data", "method", "mean", "sd", "n"), glmm = c("groups", "perGroup", "sims", "method", "prior"),
              small = c("data", "slopes", "method", "sd", "n"), cases = c("family", "rho", "n", "prior"))[[p]]
    for (v in by) if (anyNA(d[[v]])) d[[v]] = ifelse(is.na(d[[v]]), "-", d[[v]])
    print(summarise(d, by), row.names = FALSE)
  }
}

# mean residual patterns and rejection rates of the problematic cases
if (part == "figure") {
  res = readResults("59_cases.rds")
  shown = data.frame(n = c(20, 20, 200, 200, 200), family = c(rep("poisson", 4), "nbinom"),
                     prior = c("weak", "slope", "slope", "intercept", "dispersion"),
                     title = c("1. Few data,\nweak priors", "2. Few data, prior\nwrong for slope", "3a. Many data, prior\nwrong for slope",
                               "3b. Many data, prior\nwrong for intercept", "3c. Many data, prior\nwrong for dispersion"))
  blue = "#1f5fae"
  png("../../DHARMa/vignettes/effectOfPrior.png", 1250, 940, res = 170, type = "windows") # small file; type = "cairo" on other systems
  par(mfcol = c(3, 5), mar = c(3.6, 3, 0.6, 0.6), oma = c(0, 1.6, 3, 0), mgp = c(1.9, 0.6, 0), las = 1, cex = 0.62)
  rowTitle = function(i, text) if (i == 1) mtext(text, 2, line = 3, cex = 0.62, font = 2, las = 0)
  for (i in seq_len(nrow(shown))) {
    d = res[res$n == shown$n[i] & res$family == shown$family[i] & res$prior == shown$prior[i] & res$rho == 0, ]
    p = seq(0.01, 0.99, 0.01)
    q = sapply(d$residuals, quantile, p)
    plot(0:1, 0:1, type = "n", xlab = "Expected", ylab = "Observed", asp = 1)
    polygon(c(p, rev(p)), c(apply(q, 1, quantile, 0.05), rev(apply(q, 1, quantile, 0.95))), col = "#c9dbf2", border = NA)
    abline(0, 1, lty = 2, col = "grey40"); lines(p, rowMeans(q), col = blue, lwd = 2)
    mtext(shown$title[i], line = 0.6, cex = 0.62, font = 2); rowTitle(i, "QQ plot")
    q = sapply(split(unlist(d$residuals), cut(unlist(d$x), seq(-1, 1, 0.2))), quantile, c(0.25, 0.5, 0.75))
    plot(c(-1, 1), 0:1, type = "n", xlab = "Predictor x", ylab = "Residual"); rowTitle(i, "Residuals vs. x")
    abline(h = c(0.25, 0.5, 0.75), lty = 2, col = "grey40"); matlines(seq(-0.9, 0.9, 0.2), t(q), col = blue, lwd = 2, lty = 1)
    rate = 100 * colMeans(d[c("quantPredictor", "dispersion", "uniformity")] < 0.05, na.rm = TRUE)
    h = barplot(rate, horiz = TRUE, xlim = c(0, 135), ylim = c(0.8, 6.9), space = 1.1, col = blue, border = NA, names.arg = rep("", 3),
                xlab = "Datasets, p < 0.05 (%)", axes = FALSE)
    axis(1, c(0, 50, 100)); abline(v = 5, lty = 2, col = "grey40"); rowTitle(i, "Tests")
    text(0, h + 0.85, c("Quantiles vs. x", "Dispersion", "Uniformity"), adj = 0, cex = 0.95); text(rate + 2, h, round(rate), adj = 0)
  }
  invisible(dev.off())
}

# posterior mean and sd: importance resampling vs Stan, one data set per model
if (part == "check") {
  suppressMessages(library(rstan))
  glmStan = stan_model(model_code = "data { int n; array[n] int y; matrix[n, 3] X; vector[3] m; vector[3] s; }
    parameters { vector[3] b; } model { b ~ normal(m, s); y ~ poisson_log(X * b); }")
  glmmStan = stan_model(model_code = "data { int n; int G; array[n] int y; matrix[n, 2] X; array[n] int g; real m; real s; }
    parameters { vector[2] b; real logTau; vector[G] z; } transformed parameters { vector[G] u = exp(logTau) * z; }
    model { b ~ normal(0, 10); logTau ~ normal(m, s); z ~ std_normal(); y ~ poisson_log(X * b + u[g]); }")
  compare = function(is, model, data, pars) {
    s = sampling(model, data, chains = 4, iter = 6000, warmup = 1000, seed = 1, refresh = 0, control = list(adapt_delta = 0.99))
    q = summary(s, pars = pars)$summary
    cat("max. R-hat", round(max(q[, "Rhat"]), 3), " min. effective size", round(min(q[, "n_eff"])), "\n")
    print(round(cbind(meanIS = colMeans(is), meanStan = q[, "mean"], sdIS = apply(is, 2, sd), sdStan = q[, "sd"]), 3))
  }
  for (pr in list(c(0, 10), c(0, 0.1), c(1, 0.1))) {
    set.seed(1); n = 50
    X = cbind(1, runif(n, -1, 1), runif(n, -1, 1)); y = rpois(n, exp(drop(X %*% bTrue)))
    m = c(0, pr[1], 0); s = c(10, pr[2], 10)
    is = sampleImportance(logPostGLM(y, X, m, s), c(0.5, pr[1], 0), 10000, 40000)$draws
    cat("\nglm, n = 50, prior on b1: normal(", pr[1], ",", pr[2], ")\n")
    compare(is, glmStan, list(n = n, y = y, X = X, m = m, s = s), "b")
  }
  for (i in seq_len(nrow(glmmPriors))) {
    p = glmmPriors[i, ]
    set.seed(1); G = 10; g = rep(1:G, length.out = 200)
    X = cbind(1, runif(200, -1, 1)); y = rpois(200, exp(drop(X %*% bTrue[1:2]) + rnorm(G, sd = tauTrue)[g]))
    post = sampleImportance(logPostGLMM(y, X, g, 0, 10, function(lt) dnorm(lt, log(p$median), p$sdlog, log = TRUE)), c(0.5, 0, log(tauTrue)), 5000, 40000)
    U = drawRE(post$draws, y, X, g)
    cat("\nglmm, 10 groups of 20, prior on tau:", p$name, "\n")
    compare(cbind(post$draws, U[1, ], U[2, ]), glmmStan,
            list(n = 200, G = G, y = y, X = X, g = g, m = log(p$median), s = p$sdlog), c("b", "logTau", "u[1]", "u[2]"))
  }
}
