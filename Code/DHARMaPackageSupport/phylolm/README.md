# DHARMa support for phylolm

Model classes: `phylolm`, `phyloglm`.

Support: **partial**: supported for gaussian `phylolm()` and binary `phyloglm()`, with the limits below.

Checked on 2026-12-16 with DHARMa 0.6.0 (before release), phylolm 2.6.5 and R 4.6.2. Evidence: sections of [checks.R](checks.R) (run `source("Code/DHARMaPackageSupport/phylolm/checks.R")` from the repository root) and the package tests [testModelTypes.R](../../../DHARMa/tests/testthat/testModelTypes.R).

## Support

| Feature | Status | Evidence |
|---|---|---|
| `phylolm()` (models `lambda`, `BM`); `phyloglm()` (methods `logistic_MPLE`, `logistic_IG10`) | supported | checks.R, *Model classes*; testModelTypes.R, *phylolm::pylolm/phyloglm* |
| `phyloglm(method = "poisson_GEE")` | not supported, DHARMa stops with a message (a GEE defines no distribution to simulate from; #478, #339) | checks.R, *poisson_GEE* |
| Simulations | drawn directly from the fitted model with `rTrait()` (`phylolm`) and `rbinTrait()` (`phyloglm`), as in the bootstrap of phylolm but without its refits (#478) | checks.R, *Simulations* |
| `simulateREs` | no effect; the phylogenetic structure is always re-simulated | checks.R, *Simulations* |
| Residual correlation | residuals stay correlated (simulations re-simulate the phylogeny), so the uniformity test rejects too often for correct models. `rotation = m$sigma2 * vcv(tree)` (`model = "BM"`, tip order) fixes this; `rotation = "estimated"` also works since 0.6.0 (uniform for any n; use at least 5 simulations per observation), but for binary `phyloglm()`, the test can still reject too often (#489, #665) | checks.R, *Residual correlation*; #489 |
| `refit = TRUE` | supported; refit reproduces the fit when the response is given in tree tip order, as returned by `getObservedResponse()`; refits may pass on phylolm warnings, e.g. about parameters at their bounds | checks.R, *Model classes*, *Refit* |
| Models fitted inside a function | supported, also with refit (#478) | checks.R, *Models fitted inside a function* |
| Order of residuals | order of the tree tips, not of the data (see Known problems) | checks.R, *Order of residuals* |
| Pearson residuals | not available: `testDispersion(type = "PearsonChisq")` stops; the default `testDispersion()` is supported | checks.R, *Pearson residuals and dispersion tests* |

## Known problems

- Residuals are in the order of the tree tips (#609). Predictors given as formula are taken in this order automatically (since 0.6.0; package test testTests.R); order vector predictors as `tree$tip.label`.

## Not checked

- Other `phylolm()` models (`OUrandomRoot`, `OUfixedRoot`, `EB`, `kappa`, `delta`), prior weights, missing values, offsets.
- Data with strong phylogenetic signal: in the check data, lambda and alpha were estimated at their bounds (the warnings are in the output of checks.R).

## Former scripts

[archive/](archive/): `phylolm.R` (`phyloglm()` and `phylolm()` examples, rotation; now in *Model classes* and *Residual correlation*).
