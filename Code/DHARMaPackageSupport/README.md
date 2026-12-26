# Package support

What DHARMa supports for each regression package, and its main limits. The table links to a page per package with the details; each statement there is backed by checks in the repository ([Code/DHARMaPackageSupport](https://github.com/florianhartig/DHARMa/tree/HEAD/Code/DHARMaPackageSupport)) or by a GitHub issue. The version for users is the vignette [Supported packages](../../DHARMa/vignettes/DHARMaSupportedPackages.Rmd); update it when the support of a package changes.

## Overview

| Package | Model classes | Support | Main limits |
|---|---|---|---|
| [stats, MASS](stats/README.md) | `lm`, `glm`, `negbin` | full | no quasi families |
| [lme4](lme4/README.md) | `lmerMod`, `glmerMod`, `lmerModLmerTest`; gamm4 via `$mer` | full | conditioning on selected REs only correct if the others have more levels (lme4 <= 2.1-0, lme4/lme4#1025) |
| [glmmTMB](glmmTMB/README.md) | `glmmTMB` | full, incl. `combinomial()` (#675) | no conditioning on selected REs; conditional simulations fall back to unconditional for some covariance structures, e.g. `exp()`, `cs()`, `propto()` and `rr()` (message); `equalto()` terms, random effects in `dispformula` and smooth terms such as `s(x)` (warning, #700) are always re-simulated |
| [mgcv](mgcv/README.md) | `gam`, `bam` | full (one linear predictor), partial (several, #600) | only conditional simulations; extended families need mgcViz; several linear predictors: no refits; `bam(rho = )`: AR1 errors only simulated for Gaussian models with identity link (#671); `mvn()`, `multinom()` and some other families (#418, #174), `gamm()$gam` and `gamm4()$gam` (#669) stop |
| [spaMM](spaMM/README.md) | `HLfit` | full | no k/n binomial via weights; no conditioning on selected REs (simulations of spaMM keep the fitted values of the others) |
| [GLMMadaptive](GLMMadaptive/README.md) | `MixMod` | partial | residuals sorted by the grouping factor; vector predictors must be in this order (#609); beta-binomial with more than one trial requires GLMMadaptive >= 0.9-9 (#565); no Pearson residuals |
| [phylolm](phylolm/README.md) | `phylolm`, `phyloglm` | partial | residuals in tree tip order; vector predictors must be in this order (#609); `poisson_GEE` not supported (#478); no Pearson residuals |
| [mmrm](mmrm/README.md) | `mmrm` | full | residuals sorted by subject and visit (spatial structures: by subject); vector predictors must be in this order (#609); residuals need `rotation = "fitted"` for autocorrelation tests (message); no `testDispersion(type = "PearsonChisq")` (#358) |
| [brms](brms/README.md) | `brmsfit` | partial (univariate models) | prior weights ignored, with a warning (#7); censored responses (`cens()`): wrong residuals before DHARMa 0.6.0, not with `refit = TRUE` or autocorrelation terms (#687); multivariate, categorical and ordinal models stop (#612) |
| [phyr](phyr/README.md) | `communityPGLMM` | not official, runs with a warning | only conditional simulations, also of the observation-level RE that phyr adds to poisson and k/n binomial models (underdispersed residuals); gaussian and k/n binomial models with `bayes = TRUE` give wrong residuals; no refit, no Pearson residuals (#235) |
| [gamlss](gamlss/README.md), [VGAM](vgam/README.md) | | not supported | #319, #322 |
| [sjSDM](sjSDM/README.md) | | not supported | |
| INLA, inlabru | `inla`, `bru` | partial (#341) | one likelihood (poisson, binomial, nbinomial, gaussian, zeroinflatedpoisson1, gamma, beta), `config = TRUE` required; conditional simulations only (joint posterior draws); no refit, no Pearson residuals, no weights; calibration in [notes](../DHARMaIssues/341_inlaImplementation.md) |
| censReg, VAST, gjam, rstanarm | | not checked | #223, #170, #164, #58 |

Problems that affect several packages:

- Models fitted in a function (formula passed as an argument): formula predictors work if the variables are in the model frame or the model stores the data (glm, GLMMadaptive, spaMM, brms), refits only in the latter case; otherwise they stop (#621, #625).
- Conditional simulations (the default) give underdispersed residuals for correct models if each value of a latent field is informed by about one observation, e.g. `ar1()` with one observation per time step or spatial fields with one observation per location (strongly for Gaussian, less for Poisson models); the same mechanism applies to observation-level REs (not checked) (#527).
- `rotation = "estimated"`: since 0.6.0, the residuals are uniform for any n; at least 5 simulations per observation are recommended (#489, #665).

## Running the checks

From the repository root, with the packages of the respective folder installed:

```r
source("Code/DHARMaPackageSupport/lme4/checks.R")
```

Each script sources [supportChecks.R](supportChecks.R), which loads the current DHARMa (`devtools::load_all("DHARMa")`) and contains the shared check functions (`checkInterface()`, `refitReproduces()`, `simulationVariance()`, `inDataOrder()`, ...). The scripts run on one core in 5 seconds (stats) to about 9 minutes (glmmTMB).

## Conventions

- One folder per package; sections in `checks.R` are RStudio sections (`# Title ----`), and README statements cite them as "checks.R, *Title*". Statements already covered by the package tests cite the test instead of repeating it.
- Each section ends with `stopifnot()` for its statements. Known bugs are asserted as they currently behave (with the issue number, if any), so the script stops when they are fixed.
- Statements that are not backed by a check cite a GitHub issue or issue comment with a reproducible example; otherwise they are listed under "Not checked".
- Former scripts are kept unchanged in `archive/` subfolders (and in [archive/](archive/) for files that were not package-specific).
