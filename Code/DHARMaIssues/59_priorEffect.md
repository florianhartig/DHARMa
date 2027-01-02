# Effect of the prior on DHARMa residuals of Bayesian models (#59)

Script: `59_priorEffect.R` (seeds and versions in its header), all rejection rates: `59_priorEffect.txt`. The part `cases` is shown in the last section of the vignette `DHARMaForBayesians`.

## Question

The vignette stated, without simulations, that (a) Bayesian and MLE residuals agree asymptotically, (b) the influence of the prior grows with fewer data and stronger priors, (c) a dominating prior can cause residual patterns although the model structure is correct, and (d) this is small in practice compared with model errors. Is that correct, and what should users do?

## Design

500 datasets per setting, 250 posterior predictive simulations, Poisson models with log link. Percentages are rates of p < 0.05, with a Monte Carlo standard error of at most 2.2 percentage points. The simulations were run before #691; the p-values of the dispersion test are converted to the calculation used since then, 2 (b + 1) / (nSim + 1) instead of 2 b / nSim, with b the smaller number of simulated values at least as extreme as the observed one on either side (function `readResults()` in the script), which lowers its rates by at most 9 percentage points and on average by about 1. For these models, the dispersion test of DHARMa 0.6.0 was changed again after the simulations (#663). A repeat of the parts `small` and `cases` with 100 datasets per setting (same seeds, old and new test) gave rates that differ by at most 3 percentage points, except for one setting that is not shown here (negative binomial, n = 20, weak priors and a wrong strong prior for the intercept: 38 instead of 8 %, ratio 0 in both cases).

* `glm`: two predictors, slopes 1 and 0.5, n = 20 to 2000. Normal priors on the first slope with mean 0 (conflict) or 1 (at the truth) and SD 0.05 to 0.5; N(0, 10) for the other parameters. Comparisons: weak prior, MLE, true parameters, slopes drawn from the prior, and data with overdispersion or a missing quadratic term.
* `glmm`: random intercept with SD 0.5; 10 x 20, 50 x 4 and 50 x 20 groups x observations. Log-normal priors on the SD: weak, correct, too small (median 0.1), too large (median 2.5). Conditional and unconditional simulations.
* `cases`: the combinations of few or many data (n = 20, 200) with weak priors, strong priors at the truth, and strong priors that are wrong in one parameter by 10 prior SD (slope 0 instead of 1, intercept 1.5 instead of 0.5, log dispersion parameter 2 too large). Five predictors, Poisson and negative binomial. Strong priors have SD 0.1 (0.2 for the log dispersion parameter). Repeated with weak priors on all other parameters (`Only` in the table), and with a correlation of 0.8 between the first two predictors.
* `small`: n = 10 to 80 with 3 or 8 parameters, N(0, 10) or N(0, 1) priors on all slopes.

The true parameters are fixed, because a user has one true value; the slope drawn from the prior is the case for which Bayesian inference is calibrated by construction. Posteriors come from importance resampling instead of MCMC, which made 66500 Bayesian fits of part `glm` feasible; the part `check` compares it with Stan.

## Results

### Which case affects which test

Rates of p < 0.05 (%), Poisson models unless stated:

| n | Prior | Uniformity | Dispersion (ratio) | Quantiles against x1 |
|---|---|---|---|---|
| 20 | weak | 3 | 21 (0.45) | 6 |
| 20 | MLE | 0 | 14 (0.62) | 2 |
| 20 | strong, at the truth | 0 | 4 (0.81) | 4 |
| 20 | strong, wrong slope | 3 | 19 (1.45) | 29 |
| 20 | strong, wrong intercept | 99 | 11 (0.61) | 88 |
| 200 | weak | 0 | 4 (0.92) | 5 |
| 200 | MLE | 0 | 5 (0.96) | 4 |
| 200 | strong, at the truth | 0 | 4 (0.94) | 4 |
| 200 | strong, wrong slope | 0 | 9 (1.11) | 94 |
| 200 | strong, wrong intercept | 100 | 35 (0.79) | 93 |
| 200 | negative binomial, strong, wrong dispersion | 38 | 92 (1.71) | 33 |

* A wrong prior acts like a model error in the parameter that it constrains, and the test that would detect this model error reacts.
* Few data, Poisson: a wrong slope is hard to detect (29 %; 14 % with weak priors on the other parameters), whereas a wrong intercept is already visible at n = 20 (99 %; 88 %), because it shifts all observations. In the negative binomial model, conflicts are harder to detect at n = 20 (wrong dispersion: 21 %).
* Compensation: with a strong prior only on the wrong slope, the quantile test finds the conflict in 94 % (uncorrelated predictors) and 22 % (correlation 0.8).
* In the negative binomial model, the dispersion parameter absorbs a part of the conflict in the mean (theta estimated too small), so that the dispersion ratio stays near 1 for a wrong slope if the other parameters have weak priors. The quantile test still detects the conflict (90 %, Poisson: 94 %).
* Negative binomial with n = 20 and weak priors on some or all parameters (`weak`, `slopeOnly`, `interceptOnly`): the importance sampling is not reliable (effective share down to 0.000 to 0.010); these rows are not interpreted.

### Prior strength and sample size

Quantile test against x1 (%), correct model unless stated:

| Prior on slope 1 (true value 1) | n = 20 | 50 | 100 | 200 | 500 | 1000 | 2000 |
|---|---|---|---|---|---|---|---|
| N(0, 0.05), 20 prior SD off | 27 | 85 | 99 | 100 | 100 | 100 | 100 |
| N(0, 0.1), 10 SD off | 24 | 65 | 88 | 94 | 82 | 42 | 17 |
| N(0, 0.2), 5 SD off | 11 | 15 | 10 | 6 | 3 | 3 | 4 |
| N(0, 0.5), 2 SD off | 3 | 3 | 4 | 2 | 3 | 2 | 4 |
| N(1, 0.1), at the truth | 4 | 2 | 4 | 2 | 2 | 2 | 4 |
| N(0, 10), weak | 3 | 3 | 3 | 3 | 4 | 3 | 4 |
| weak, missing quadratic term | 3 | 12 | 40 | 86 | 100 | - | - |

* Slopes drawn from the prior: all tests are nominal or conservative, except the quantile test at n = 20 with prior SD 0.2 (7 %).
* Other tests, 10 SD off: uniformity at most 4 %, dispersion at most 14 %, quantiles against fitted values at most 46 %. For 20 SD off, dispersion reaches 76 % (ratio up to 1.46), so a conflict can also look like overdispersion.

### Few observations per parameter

Dispersion test (%) and median dispersion ratio for N(0, 10) priors:

| Correct model | n = 10 | 20 | 40 | 80 |
|---|---|---|---|---|
| 3 parameters, Bayes | 7 (0.46) | 4 (0.67) | 3 (0.83) | 2 (0.92) |
| 3 parameters, MLE | 7 (0.60) | 4 (0.78) | 4 (0.89) | 3 (0.95) |
| 8 parameters, Bayes | - | 37 (0.35) | 21 (0.60) | 10 (0.77) |
| 8 parameters, MLE | - | 25 (0.52) | 11 (0.76) | 6 (0.87) |

* With 8 parameters, practically all significant results are underdispersion. The N(0, 1) priors give similar values (32, 18, 10 %).
* Overdispersed data, 8 parameters, n = 80: detected in 25 % (Bayes), 53 % (MLE) and 87 % (true parameters).

### Priors on random effect variances

GLMM (%):

* Unconditional simulations react to the prior on the SD. Too large: uniformity test 100 / 49 / 100 for 10 x 20 / 50 x 4 / 50 x 20, dispersion ratio 0.00 / 0.16 / 0.27. Too small: dispersion test 49 / 81 / 22, ratio 1.45 / 1.53 / 1.30.
* Conditional simulations with 20 observations per group: at most about 10 % in the uniformity, dispersion and quantile tests for all priors.
* Conditional simulations with 4 observations per group: the quantile test rejects 28 % with the correct prior, 24 % with the weak prior and 9 % for MLE, because the residuals are too narrow (SD 0.26 instead of 0.29). This comes from the parameter uncertainty and the adaptation of the random effects, not from a prior conflict. Unconditional simulations: at most 2 % with the correct and the weak prior. With so few observations per group, conditional simulations also react to a wrong prior: too large 54 % in the dispersion test (ratio 0.67) and 52 % in the quantile test, too small 22 % in the dispersion test (ratio 1.26).

## Why a conflict is easiest to detect at intermediate n

Normal approximation for one parameter: let a be the information in the data divided by the information in the prior, and z the distance between prior mean and truth in prior SDs. The bias of the posterior mean, relative to the standard deviation of the parameter estimates among posterior predictive datasets, is z sqrt(a / ((1 + a)(1 + 2a))). It goes to 0 for a -> 0 (no data) and a -> infinity (likelihood dominates) and has its maximum 0.41 z at a = 0.71. A conflict of 2 prior SDs shifts the slope by at most 0.8 such standard deviations and is therefore hardly visible, whatever the sample size. The information in the data at which a conflict shows best depends on the prior SD, so the sample sizes in the table apply to this example only.

## Conclusions

* (a) is correct, but slow for strong conflicts: 20 prior SD off is still visible at n = 2000.
* (b) is correct for the size of the pattern: the mean slope of the residuals decreases with n (10 SD off: 0.28 at n = 20, 0.03 at n = 2000). The rate of significant tests, however, peaks at intermediate n.
* (c) is correct only if the prior is in conflict with the data (about 5 prior SD or more), not for strong priors in general.
* (d) is not correct in general: at n = 100, a conflict of 10 prior SD was found more often (88 %) than a missing quadratic term with coefficient 1 (40 %).
* In addition, wide priors with few observations per parameter cause underdispersion and loss of power, more than MLE. N(0, 1) instead of N(0, 10) priors hardly change this; strong priors at the truth (SD 0.1) avoid it.

The vignette is organized by the two mechanisms (wide posterior, shifted posterior) and the three problematic cases of data and prior. The refit with a weaker prior shows only that the prior contributed to a pattern: with a missing quadratic term, 87 / 60 / 14 % (n = 50 / 100 / 200) of the quantile tests that are significant with N(0, 0.1) are not significant after the refit with N(0, 10).

## Checks and limits

* `cases`: the maximum likelihood estimates agree with `glm()` and `MASS::glm.nb()` (slopes: differences up to 0.0002), and posteriors for the columns of the figure agree with a separate Metropolis sampler (8 to 10 datasets each; this check is not part of the script).
* `check` (not for `cases`): importance resampling and Stan agree for three GLM and four GLMM posteriors: means differ by at most 0.008, standard deviations by at most 5 % (GLM: 2 %), R-hat at most 1.002.
* Effective sample size of the importance sampling: median 0.8 to 0.9 of the proposals, 0.5 to 0.7 with 8 parameters; below 0.3 in 0.6 % or less of the fits of any GLMM setting (only the weak prior). n = 10 with 8 parameters was excluded, because the importance sampling is not reliable there.
* `createDHARMa()` is called with `seed = FALSE`, so that the randomization of the residuals is independent of the simulated data.
* Not covered: other distributions, conflicts in several parameters at once, a prior that makes the dispersion parameter theta too small, i.e. the variance too large (only a small trial with 8 datasets at n = 200, not part of the script: underdispersion, ratio 0.35 to 0.58, significant in 7, with the p-values before #691), shrinkage priors (see #136 for patterns caused by shrinkage), n > 500 for data with model errors, and the second question in #59, when simulations from a posterior point estimate are preferable to full posterior predictive simulations.
