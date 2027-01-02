# Leite, Rettelbach & Hartig (2025): dispersion tests in GLMMs

Leite, M. S., Rettelbach, D. & Hartig, F. (2025). Dispersion tests in generalized linear mixed-effects models: a methods comparison and practical guide for ecologists. EcoEvoRxiv preprint. https://doi.org/10.32942/X23M14

* Summarised version: preprint version 5 (last updated 2026-03-30), accessed 2026-12-13.
* Licence of the preprint: CC BY 4.0.
* Code and simulations: https://doi.org/10.5281/zenodo.17611060 and https://github.com/TheoreticalEcology/dispersionTest

## Summary

The paper asks which dispersion test can be used generally for Poisson and binomial GLMs and GLMMs, and what ecologists should do in practice. It compares three tests that are all available in `DHARMa::testDispersion()`: the classical Pearson chi-squared test, the same Pearson statistic compared with a parametric bootstrap with refits (`refit = TRUE`), and DHARMa's default simulation-based test, which compares the variance of the observed and simulated residuals. Type I error and power were evaluated in simulations over a wide range of sample sizes, intercepts and numbers of random-effect groups.

No test is best in all situations. The classical Pearson test is fast and powerful for GLMs, but has too high type I error for low counts and, for mixed models, is biased towards underdispersion, because the degrees of freedom of the random effects are counted naively. The bootstrap Pearson test (`refit = TRUE`) is generally well calibrated for GLMs and GLMMs (type I error around 0.05) and has more power than the default test for mixed models; the paper calls it the most reliable general test currently available, but it is slow and needs Pearson residuals. The default simulation-based test is fast and works for any model, but is often conservative and has less power. The paper therefore recommends the classical Pearson test for GLMs with enough data, `refit = TRUE` for GLMMs and other complex models, and the default simulation-based test (with conditional simulations) when refits are too slow or fail. In a case study with overdispersed redstart counts, the cause was spatial autocorrelation in the residuals, not the distribution; a second case study (orangutan behaviour) shows that Pearson residuals are not available for every model family.

The paper evaluated DHARMa before 0.6.0; the corrected default test and `type = "partialRefit"` (#663) are not covered.

## Tests compared

All tests were run with `DHARMa::testDispersion()`. The main text cites DHARMa 0.5.0, the supplement 0.4.7, i.e. versions before the change of the default test in 0.6.0 (#663).

| Name in the paper | In DHARMa |
|:--|:--|
| parametric Pearson residuals test (Pearson statistic vs. chi-squared distribution with naive residual df) | `testDispersion(type = "PearsonChisq")` |
| nonparametric Pearson residuals test (Pearson statistic vs. parametric bootstrap with refits) | `simulateResiduals(refit = TRUE)`, then `testDispersion()` |
| simulation-based residual variance test, conditional or unconditional on the fitted random effects | `testDispersion()` with the default `refit = FALSE` |

## Simulation design

* Poisson and binomial (K = 10 trials) data; sample size 10 to 10,000; intercept -3 to 3 (link scale).
* Overdispersion by Gaussian noise on the linear predictor, ten standard deviations from 0 to 1.
* GLMMs: random intercept with 10, 50 or 100 groups; n = 1,000 in the main figures, varied in supplement S7.
* 250 simulations per test (DHARMa default); 10,000 replicates per setting for GLMs and for the parametric Pearson test in GLMMs, 1,000 for the other tests in GLMMs.
* Models fitted with `glm()` and `lme4::glmer()`.

## Main results

* **Parametric Pearson test, GLMs:** fast and with good power, but type I error too high for low counts (intercept -3), even for n = 10,000 (Poisson); slightly conservative (around 0.04) for binomial GLMs.
* **Parametric Pearson test, GLMMs:** counting one df per random effect underestimates the model df. The dispersion statistic is therefore biased towards underdispersion, increasingly with the number of groups, and two-sided tests often flag underdispersion in correct models. Testing only for overdispersion (`alternative = "greater"`) is the only reasonable use, at the cost of power. A better df approximation (supplement S9) helped, but did not reach the nonparametric test with many groups.
* **Nonparametric Pearson test:** type I error around 0.05 for GLMs and GLMMs (slightly conservative for the lowest Poisson counts, and further from 0.05 for extreme binomial intercepts); power similar to the parametric Pearson test for GLMs and higher than the simulation-based test for GLMMs. The paper calls it the most reliable general test currently available. Downside: run time (in the supplement about 28 s vs. about 0.07 s for the other two tests; minutes for larger GLMMs), and Pearson residuals are not available for all distributions.
* **Simulation-based residual variance test:** fast and applicable to any model, but often overly conservative: type I error from almost 0 to 0.06 depending on the intercept for Poisson GLMs, below 0.01 for binomial GLMs. Power is therefore lower than for the Pearson tests; after calibrating p-values with their simulated distribution, the difference disappears. For GLMMs, conditional simulations have more power than unconditional ones. The dispersion statistic is not directly comparable to the Pearson statistic.

## Case studies

* **Redstart counts (Poisson GLM):** all three tests found overdispersion (dispersion statistic 2.38 to 2.45). Its cause was spatial autocorrelation in the residuals; a spatial Poisson model removed it, and the forest-cover effect was no longer significant.
* **Orangutan behaviour (zero-truncated Poisson GLMM, glmmTMB):** the parametric Pearson test (`alternative = "greater"`) could not detect the underdispersion that the other two tests found. A zero-truncated Conway-Maxwell-Poisson model fitted much better; for it, only the simulation-based test was available, because glmmTMB gives no Pearson residuals for this family.

## Recommendations of the paper

* GLMs with enough data: parametric Pearson test.
* GLMMs and other complex models: nonparametric Pearson test (`refit = TRUE`).
* If refits are too slow or fail: simulation-based residual variance test with conditional simulations.
* In practice: judge the size of the dispersion statistic, not only the p-value, and check for misspecification (e.g. autocorrelation, missing predictors) before changing the distribution.

## Relevance for DHARMa

* The paper evaluated the default test before 0.6.0. Since 0.6.0 (#663), the default test measures the scatter around the predictions including random effects and accounts for their standard errors, and `type = "partialRefit"` was added; neither is covered by the paper. Notes and simulations: `Code/DHARMaIssues/663.md`.
* The help of `testDispersion()` cites the paper for the bias of `type = "PearsonChisq"`, its limits with small data, and the good calibration and power of `refit = TRUE`.
