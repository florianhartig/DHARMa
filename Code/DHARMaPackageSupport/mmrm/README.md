# DHARMa support for mmrm

Model classes: `mmrm`.

Support: **full** (all covariance structures), with the limits below.

Checked on 2026-12-25 with DHARMa 0.6.0 (before release), mmrm 0.3.19 and R 4.6.2. Evidence: sections of [checks.R](checks.R) (run `source("Code/DHARMaPackageSupport/mmrm/checks.R")` from the repository root), the package tests [testCompatibility.R](../../../DHARMa/tests/testthat/testCompatibility.R), and the notes on [#358](../../DHARMaIssues/358.md).

## Support

| Feature | Status | Evidence |
|---|---|---|
| Covariance structures | all of mmrm 0.3.19 (`us`, `toep(h)`, `ar1(h)`, `ad(h)`, `cs(h)`, `sp_exp`, `sp_gau`), also with weights; covariance per group checked for `us` and `ar1h` | checks.R, *Covariance structures*; testCompatibility.R |
| Simulations | fitted values plus correlated normal errors, drawn by DHARMa, because `simulate()` of mmrm simulates only missing responses, returns observed ones unchanged and ignores the weights | checks.R, *simulate() of mmrm* |
| `simulateREs` | no effect (no random effects) | checks.R, *Interface* |
| Residual correlation | without rotation, autocorrelation tests reject correct models (message); `rotation = "fitted"` supported | checks.R, *Interface*; 358.md |
| `refit = TRUE`, `simulateLRT()` | supported, except for models with a function as argument `start` (e.g. `start = emp_start`); `control = mmrm_control(start = emp_start)` works | checks.R, *Interface*, *Special cases*, *Tests* |
| Order of residuals | sorted by subject and visit (`sp_exp`, `sp_gau`: only by subject); formula predictors are taken in this order (vectors that are not in the data of the model stop with an error), vector predictors must be given in it | checks.R, *Order of residuals* |
| Transformed responses, `poly()`, `covariance =`, ML, Kenward-Roger, collinear predictors, models without `data` | supported | checks.R, *Special cases* |
| `testDispersion(type = "PearsonChisq")` | not available (mmrm has no `df.residual()`; DHARMa stops with a message); the default `testDispersion()` is supported | checks.R, *Tests* |

## Not checked

- Large data sets with rotation, which uses a dense covariance matrix (the largest checked data set had 537 observations).
- Fits from `fit_mmrm()` or tidymodels.
