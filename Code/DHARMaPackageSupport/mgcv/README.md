# DHARMa support for mgcv

Model classes: `gam`, `bam`. Not supported: `gamm()$gam` and `gamm4()$gam` (DHARMa stops with a message, because they lack the random effects of `random =`; #669); for gamm4, use the `$mer` part, see [lme4](../lme4/README.md).

Support: **full** for families with one linear predictor; **partial** for families with several linear predictors (#600).

Checked on 2026-12-25 with DHARMa 0.6.0 (before release), mgcv 1.9-4, mgcViz 0.2.1 and R 4.6.2. Evidence: sections of [checks.R](checks.R) (run `source("Code/DHARMaPackageSupport/mgcv/checks.R")` from the repository root) and the package tests [testModelTypes.R](../../../DHARMa/tests/testthat/testModelTypes.R) and [testCompatibility.R](../../../DHARMa/tests/testthat/testCompatibility.R).

## Support

| Feature | Status | Evidence |
|---|---|---|
| Standard families: gaussian, poisson, Gamma, binomial (0/1, factor, k/n as `cbind()` or proportion + weights); `gam()` and `bam()` | supported, also without mgcViz (#567) | checks.R, *Standard families*; testModelTypes.R, *mgcv::gam*; testCompatibility.R |
| Extended families: `nb`, `ziP`, `tw`, `betar`, `scat` | supported if mgcViz is installed; without mgcViz, DHARMa stops with a message that mgcViz is needed | checks.R, *Extended families* |
| Several linear predictors (`gaulss`, `gammals`, `gevlss`, `shash`, `ziplss`) | simulations, residuals, tests and plots run; fitted values are the first column of the predictions (the mean for `gaulss` and `gammals`, the location for `gevlss` and `shash`); `refit = TRUE` and the `offset =` argument stop with a message (use `offset()` in the formula) (#600) | checks.R, *Models with several linear predictors* (gaulss, ziplss), *Offsets* |
| `ocat` | `simulateResiduals()` runs; correctness of the simulations not checked | checks.R, *Models with several linear predictors* |
| `mvn`, `multinom`, `cox.ph`, `twlss`, `cnorm`, `clog`, `cpois`, `gfam` | not supported, DHARMa stops with a message (#418, #174) | checks.R, *Models with several linear predictors* (mvn, multinom) |
| Fitted values | without random effect smooths (`bs = "re"`, `"fs"`, #544) | testCompatibility.R |
| `simulateREs` | only conditional; `"unconditional"` gives a warning and simulates conditionally | checks.R, *Conditional and unconditional simulations* |
| `refit = TRUE` | supported for standard and extended families; refit reproduces the fit (checked for gaussian, poisson, k/n binomial) | checks.R, *Standard families*, *Extended families*, *Refit* |
| Prior weights | gaussian: used in the simulations, no warning; other families: DHARMa warns that they are ignored in the simulations; `cbind()` response + weights: DHARMa stops (#568) | checks.R, *Prior weights*; testModelTypes.R; testCompatibility.R |
| Offsets | `gam()`: `offset()` and `offset =` supported, same fitted values. `bam()`: `offset()` supported; with `offset =`, DHARMa stops, because mgcv drops the offset from the fitted values (#572). Several linear predictors: `offset =` stops (see above) | checks.R, *Offsets*; testCompatibility.R |
| Missing values | `na.omit` (default): residuals for the complete rows; `na.exclude`: same results as `na.omit` (#88) | checks.R, *Missing values* (na.omit); tests of the package (na.exclude) |
| Order of residuals | data order | checks.R, *Order of residuals* |
| `bam(rho = )` (AR1 errors) | Gaussian with identity link: AR1 errors are simulated, `rotation = "fitted"` supported; without rotation, residuals show the autocorrelation that `rho` describes (message). Other families and links: not simulated (message with `discrete = TRUE`; otherwise mgcv ignores `rho` with a warning) (#671) | checks.R, *AR1 errors in bam()*; testCompatibility.R |
| Pearson residuals | supported, all `testDispersion()` types (DHARMa uses `residuals(type = "scaled.pearson")`), except for `ziP`, `betar`, `ocat` and families with several linear predictors (e.g. `gaulss`, `ziplss`), for which `testDispersion(type = "PearsonChisq")` stops | checks.R, *Pearson residuals and dispersion tests* |

## Not checked

- Correctness of `ocat` simulations; `bam(discrete = TRUE)`; families not listed above. Of the stops listed above, checks.R runs those for `mvn`, `multinom` and `gamm()$gam`; the stops for `cox.ph`, `twlss`, `cnorm`, `clog`, `cpois`, `gfam` and `gamm4()$gam` are from the code (compatibility.R, `checkModel()`), not run.

## Former scripts

[archive/](archive/): `GAM.R` (simulate.gam, nlme and gamm4 experiments), `GAMproblems.R`, `GAMProblems.Rmd`/`.md` (old k/n binomial simulation format and fitted value problems, fixed in #567, #568, #590).
