# DHARMa support for glmmTMB

Model class: `glmmTMB`.

Support: **full**, with the limits below.

Checked on 2026-12-16 with DHARMa 0.6.0 (before release), glmmTMB 1.1.15.2 and R 4.6.2. Evidence: sections of [checks.R](checks.R) (run `source("Code/DHARMaPackageSupport/glmmTMB/checks.R")` from the repository root) and the package tests [testModelTypes.R](../../../DHARMa/tests/testthat/testModelTypes.R) and [testCompatibility.R](../../../DHARMa/tests/testthat/testCompatibility.R).

## Support

| Feature | Status | Evidence |
|---|---|---|
| Families: gaussian, poisson, binomial (0/1, factor, k/n as `cbind()` or proportion + weights), betabinomial and combinomial (both k/n forms), nbinom1, nbinom2, genpois, beta, Gamma, tweedie | supported | checks.R, *Families*; testModelTypes.R, *glmmTMB* |
| Zero-inflation (`ziformula`), hurdle (`truncated_poisson`), dispersion model (`dispformula`) | supported | checks.R, *Families* |
| Fitted values | without random effects; for zero-inflated models the expected response including the zero-inflation | checks.R, *Fitted values*; testCompatibility.R |
| `simulateREs` | conditional (default) and unconditional supported; random effects in `ziformula` are kept in conditional simulations, those in `dispformula` are always re-simulated (Code/DHARMaIssues/700.md); DHARMa restores the simulation settings of the model afterwards (#538) | checks.R, *Conditional and unconditional simulations*; testCompatibility.R, testSimulateResiduals.R |
| Conditioning on selected REs | not supported: DHARMa stops with a message for any `re.form` argument (#612) | checks.R, *Conditioning on selected random effects* |
| Covariance structures | conditional simulations supported for `ar1()` and `ou()`; for `exp()`, `cs()`, `propto()` and `rr()` in the conditional or zero-inflation model (and, from the code, not run, other structures for which conditional simulation fails, e.g. `gau()`, `mat()`), DHARMa falls back to unconditional simulations with a message; `equalto()` terms are always re-simulated, as are smooth terms such as `s(x)` (with a warning, because correct models usually look wrong). With one observation per time step, conditional residuals of correct Gaussian models are underdispersed; use `simulateREs = "unconditional"`, with `rotation = "fitted"` to test autocorrelation (#527, #665) | checks.R, *Covariance structures*; testSimulateResiduals.R; #527 |
| `refit = TRUE` | supported, refit reproduces the fit; refits of some families (betabinomial, nbinom, genpois, tweedie) may raise convergence warnings of glmmTMB | checks.R, *Families*, *Refit* |
| Prior weights | DHARMa warns that they are ignored in the simulations; `cbind()` response + weights: DHARMa stops (#568) | checks.R, *Prior weights*; testCompatibility.R |
| Offsets | `offset()` and `offset =` supported, same fitted values; refit reproduces the fit | checks.R, *Offsets* |
| Missing values | `na.omit` (default): residuals for the complete rows, refit supported; `na.exclude`: residuals for the complete rows, but fitted values padded with NA, so the dispersion test gives NA, `plot()` stops and refit stops with "wrong dimension of simulations"; workaround: fit with `na.omit` (#88, #134) | checks.R, *Missing values*; #88 |
| Order of residuals | data order | checks.R, *Order of residuals* |
| Pearson residuals | supported, all `testDispersion()` types, also for zero-inflated models | checks.R, *Pearson residuals and dispersion tests* |

## Not checked

- Families `compois`, `ordbeta`, `skewnormal`, `lognormal` and others not listed above.
- Covariance structures other than those listed above (e.g. `gau()`, `mat()`); the fallback for them is from the code (compatibility.R, `getSimulations.glmmTMB`), not run.

## Former scripts

[archive/](archive/): `glmmTMB.R`, `glmmTMB.Rmd`/`glmmTMB.md` (Salamander examples, Tweedie, beta-binomial and beta families, old refit and factor response problems; the families are now in *Families*), `glmmTMB-AR1.R` (AR1 examples across packages; AR1 is now in *Covariance structures*).
