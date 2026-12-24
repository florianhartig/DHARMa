# DHARMa support for phyr

Models fitted with `phyr::pglmm()`. Their class is not in DHARMa's list of supported classes (`DHARMa:::getPossibleModels()`), so DHARMa warns and uses its default methods.

Support: **not official**, but `simulateResiduals()` runs for gaussian, binomial and poisson models. Open issue #235.

Checked on 2026-12-24 with DHARMa 0.6.0 (before release), phyr 1.1.3, INLA 26.08.07 and R 4.6.2, for models with the random effects `(1 | sp__) + (1 | site)`. Evidence: sections of [checks.R](checks.R).

- `bayes = FALSE`: residuals of correct gaussian and 0/1 binomial models are approximately uniform, also of poisson models if the data have no variation between observations (*Correct models*).
- `pglmm()` adds `(1 | obs)` to poisson and `cbind()` binomial models (`add.obs.re = TRUE`). With variation between observations, residuals of correct models look underdispersed, because DHARMa conditions on this effect (*Observation-level random effects*).
- `simulateREs = "unconditional"` is ignored without a message: `getSimulations.default()` does not pass it on, and `simulate(re.form = NA)` of phyr stops with an error for `bayes = FALSE` (*Interface*).
- `plotResiduals()` with a formula, `refit = TRUE` and `testDispersion(type = "PearsonChisq")` stop with an error (*Interface*).
- Missing values, `bayes = FALSE`: phyr removes the rows, but `nobs()` still counts them, so DHARMa warns (*Missing values*).
- `bayes = TRUE` (*Bayesian models*): wrong residuals for gaussian models, because `phyr:::bayes_simulate()` returns draws of the fitted values without the residual variance; wrong residuals for `cbind()` binomial models, because they are simulated with one trial; for poisson models, the fitted values include the random effects, which gives a trend of the residuals against them; zero-inflated families stop with an error.

## Former scripts

[archive/](archive/): `phyrTests.R` (binomial `pglmm()` examples with the `oldfield` data, frequentist and Bayesian).
