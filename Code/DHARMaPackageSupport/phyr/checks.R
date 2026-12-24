# DHARMa support for phyr: checks behind the statements in README.md (#235)
# Run from the repository root: source("Code/DHARMaPackageSupport/phyr/checks.R")
# The section on Bayesian models requires INLA.
# Each section ends with stopifnot() for the statements in the README.

source("Code/DHARMaPackageSupport/supportChecks.R")
library(phyr)
set.seed(1)

tree = ape::rcoal(20)

# data for which the fitted model is correct, simulated without phyr;
# sdObs: SD of the variation between observations on the link scale
createPhyloData = function(family, sdObs = 0) {
  d = expand.grid(sp = tree$tip.label, site = paste0("p", 1:25), stringsAsFactors = TRUE)
  d$x = rnorm(nrow(d))
  phyloEffect = drop(t(chol(ape::vcv(tree, corr = TRUE))) %*% rnorm(20, sd = 0.8))
  eta = 0.3 * d$x + phyloEffect[match(d$sp, tree$tip.label)] + rnorm(25, sd = 0.5)[d$site] + rnorm(nrow(d), sd = sdObs)
  d$y = switch(family,
               gaussian = eta + rnorm(nrow(d), sd = 0.7),
               binomial = rbinom(nrow(d), 1, plogis(eta)),
               poisson = rpois(nrow(d), exp(eta)))
  d$success = rbinom(nrow(d), 20, plogis(eta))
  d$failure = 20 - d$success
  d
}
fit = function(d, family, formula = y ~ x + (1 | sp__) + (1 | site), ...) suppressMessages(suppressWarnings(
  pglmm(formula, data = d, family = family, cov_ranef = list(sp = tree), ...)))
simRes = function(...) suppressWarnings(simulateResiduals(...))
# SD of the residuals, sqrt(1/12) = 0.289 if they are uniform
sdRes = function(m) sd(residuals(simRes(m)))

# Correct models ----

# fitted by maximum likelihood; pglmm() adds (1 | obs) to poisson and cbind() binomial models
families = c("gaussian", "binomial", "poisson")
sds = sapply(families, function(f) mean(replicate(5, sdRes(fit(createPhyloData(f), f)))))
print(sds)
stopifnot(abs(sds - 0.289) < 0.03)

# Observation-level random effects ----

# with variation between observations, the residuals of correct models look underdispersed
sdsObs = c(
  poisson = mean(replicate(3, sdRes(fit(createPhyloData("poisson", 0.7), "poisson")))),
  cbind = mean(replicate(3, sdRes(fit(createPhyloData("binomial", 0.7), "binomial", cbind(success, failure) ~ x + (1 | sp__) + (1 | site))))))
print(sdsObs)
stopifnot(sdsObs < 0.26)

# Interface ----

d = createPhyloData("gaussian")
m = fit(d, "gaussian")
o = outcome(res <- simulateResiduals(m, seed = 1))
stopifnot(is_outcome(o, "warning", "not in class of supported models"))
# simulateREs has no effect, the simulations are always conditional
stopifnot(identical(res$simulatedResponse, simRes(m, seed = 1, simulateREs = "unconditional")$simulatedResponse))
o = c(vector = outcome(plotResiduals(res, d$x)),
      formula = outcome(plotResiduals(res, ~ x)),
      PearsonChisq = outcome(testDispersion(res, type = "PearsonChisq", plot = FALSE)),
      refit = outcome(simRes(m, n = 3, refit = TRUE)),
      phyrUnconditional = outcome(simulate(m, re.form = NA)))
print(o)
stopifnot(o["vector"] == "ok", startsWith(o[-1], "error"))

# Missing values ----

# phyr removes the rows, but nobs() still counts them
for (v in c("y", "x")) {
  dNA = d
  dNA[1:5, v] = NA
  mNA = fit(dNA, "gaussian")
  stopifnot(is_outcome(outcome(simulateResiduals(mNA)), "warning", "same dimension as nObs"),
            length(residuals(simRes(mNA))) == 495)
}

# Bayesian models ----

# gaussian: the simulations of phyr do not include the residual variance
sdBayes = sdRes(fit(d, "gaussian", bayes = TRUE))
# cbind() binomial: simulated with one trial instead of 20
resTrials = simRes(fit(createPhyloData("binomial"), "binomial", cbind(success, failure) ~ x + (1 | sp__) + (1 | site), bayes = TRUE))
stopifnot(max(resTrials$simulatedResponse) == 1, max(resTrials$observedResponse) > 1)
# poisson: the fitted values include the random effects, which gives a trend against them
resBayes = simRes(fit(createPhyloData("poisson", 0.7), "poisson", bayes = TRUE))
trend = cor(residuals(resBayes), rank(resBayes$fittedPredictedResponse))
print(c(sdGaussian = sdBayes, trendPoisson = trend))
stopifnot(sdBayes > 0.4, trend > 0.3) # about 0 without a trend (SE 0.04)
o = outcome(simRes(fit(createPhyloData("poisson"), "zeroinflated.poisson", bayes = TRUE)))
print(o)
stopifnot(startsWith(o, "error"))
