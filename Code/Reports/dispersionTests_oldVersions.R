# Check for dispersionTests.qmd: do the formulas for the earlier default tests in dispersionTests.R give the same results as the old versions of DHARMa?
# Rscript dispersionTests_oldVersions.R <library with an old version>, e.g. built from the git tags v0.1.4, v0.2.0, v0.2.5.0, v0.3.4, v0.4.7, v0.5.0, v0.5.1
# (before 0.3.0, the dependency qrnn, no longer on CRAN, has to be removed from DESCRIPTION and NAMESPACE; it is not used in the tests)
# Results (R 4.6.2, 2027-01-01): statistic and p-value are equal for all three models and all versions since 0.2.0, except glmmTMB in 0.2.0 (simulateResiduals() stops with the current glmmTMB).
# In 0.1.4, the formula (IQR test) is not compared, and refits fail with the current lme4. 0.2.0 and 0.2.5: standard deviation, later versions: variance. glmmTMB in 0.2.5: fitted values contain the REs. Binomial: fitted proportion until 0.5.0, expected successes in 0.5.1.
# Simulations and refits use new REs until 0.4.7, and REs fixed at their estimates since 0.5.0 (correlation of the simulated and observed group means).
suppressMessages({library(lme4); library(glmmTMB); library(DHARMa, lib.loc = commandArgs(TRUE)[1])}); quiet = function(e) suppressMessages(suppressWarnings(e)); version = packageVersion("DHARMa")
set.seed(3); g = factor(rep(1:40, 5)); x = runif(200, -1, 1); u = rnorm(40, sd = 0.7)[g]
d = data.frame(x, g, y = rpois(200, exp(1 + x + u + rnorm(200, sd = 0.3))), k = rbinom(200, 10, plogis(x + u)))
models = list(glmer_poisson = quiet(glmer(y ~ x + (1 | g), d, poisson)), glmer_binomial = quiet(glmer(cbind(k, 10 - k) ~ x + (1 | g), d, binomial)), glmmTMB_poisson = quiet(glmmTMB(y ~ x + (1 | g), d, family = poisson)))
test = if(version < "0.2.0") testOverdispersion else testDispersion
groupCor = function(r, obs) mean(cor(apply(as.matrix(r$simulatedResponse), 2, function(s) tapply(s, d$g, mean)), tapply(obs, d$g, mean)))
for(m in names(models)) tryCatch({
  r = quiet(simulateResiduals(models[[m]], n = 250)); t = quiet(test(r, plot = FALSE)); binomial = m == "glmer_binomial"; obs = if(binomial) d$k else d$y
  fitted = predict(models[[m]], type = "response", re.form = if(m == "glmmTMB_poisson" && version < "0.2.7") NULL else ~0) * (if(binomial && version >= "0.5.1") 10 else 1)
  s = apply(cbind(obs, r$simulatedResponse) - c(fitted), 2, if(version < "0.3.4") sd else var)
  formula = c(s[1] / mean(s[-1]), min(1, 2 * min(mean(s[-1] >= s[1]), mean(s[-1] <= s[1])))) # 0.1.4: IQR of the scaled residuals instead
  cat(format(version), m, "| package:", signif(c(t$statistic, t$p.value), 4), "| formula:", signif(formula, 4), "| correlation of group means:", round(groupCor(r, obs), 2), "\n")
}, error = function(e) cat(format(version), m, conditionMessage(e), "\n"))
r = quiet(simulateResiduals(models$glmer_poisson, n = 20, refit = TRUE)); cat("refit | package:", quiet(test(r, plot = FALSE))$statistic, "| formula:", sum(residuals(models$glmer_poisson, type = "pearson")^2) / mean(colSums(r$refittedPearsonResiduals^2)), "| correlation of group means:", round(groupCor(r, d$y), 2), "\n")
