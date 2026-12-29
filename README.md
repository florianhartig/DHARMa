[![Project Status: Active – The project has reached a stable, usable state and is being actively developed.](http://www.repostatus.org/badges/latest/active.svg)](http://www.repostatus.org/#active)
[![License: GPL (>= 3)](https://img.shields.io/badge/License-GPL%20(%3E%3D%203)-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/DHARMa)](https://cran.r-project.org/package=DHARMa)
[![minimal R version](https://img.shields.io/badge/R%3E%3D-3.6.0-6666ff.svg)](https://cran.r-project.org/)
[![Monthly CRAN downloads](https://cranlogs.r-pkg.org/badges/DHARMa)](https://cran.r-project.org/package=DHARMa)

# DHARMa - Residual Diagnostics for HierARchical Models <img src="DHARMa/man/figures/logo.png" align="right" height="139" alt="DHARMa logo" />

The 'DHARMa' package uses a simulation-based approach to create readily interpretable scaled (quantile) residuals for fitted generalized linear (mixed) models. Currently supported are linear and generalized linear (mixed) models from 'lme4' (classes 'lmerMod', 'glmerMod'), 'glmmTMB', 'GLMMadaptive', 'spaMM', and 'brms' (simple models); models with one likelihood from 'INLA' and 'inlabru'; phylogenetic linear models from 'phylolm' (classes 'phylolm' and 'phyloglm'); mixed models for repeated measures from 'mmrm'; generalized additive models ('gam' from 'mgcv'); 'glm' (including 'negbin' from 'MASS', but excluding quasi-distributions) and 'lm' model classes. Moreover, externally created simulations, e.g. posterior predictive simulations from Bayesian software such as 'JAGS', 'STAN', or 'BUGS' can be processed as well. The resulting residuals are standardized to values between 0 and 1 and can be interpreted as intuitively as residuals from a linear regression. The package also provides a number of plot and test functions for typical model misspecification problems, such as over/underdispersion, zero-inflation, and residual spatial, temporal and phylogenetic autocorrelation.


## Installing DHARMa

### From CRAN 

DHARMa is on [CRAN](https://cran.r-project.org/web/packages/DHARMa/index.html), and for most users, installing from CRAN will be the best option. To install the latest CRAN release, just run 

```{r}
install.packages("DHARMa")
```

To get an overview about its functionality once the package is installed, run

```{r}
library(DHARMa)
?DHARMa
vignette("DHARMa", package="DHARMa")
```
The vignette, which can also be read online [here](https://cran.r-project.org/web/packages/DHARMa/vignettes/DHARMa.html), provides many examples about how to use the package function for the supported regression models. Details for each supported regression package are in the vignette [Supported packages](https://github.com/florianhartig/DHARMa/blob/master/DHARMa/vignettes/DHARMaSupportedPackages.Rmd). To cite the package, run 

```{r}
citation("DHARMa")
```

To fit a model (from any package supported by DHARMa), run 


```{r}
testData = createData(sampleSize = 200, family = poisson())
m1 <- glm(observedResponse ~ Environment1, 
                     family = "poisson", data = testData)

res <- simulateResiduals(m1, plot = TRUE)
```

and read the help of ?simulateResiduals and the vignette to understand what you can do with the object `res`. If you want to ask questions about DHARMa or report a bug, please first read [how to ask for help and report issues](CONTRIBUTING.md#asking-for-help-and-reporting-issues), then use the [DHARMa GitHub issue page](https://github.com/florianhartig/DHARMa/issues).

### Development release 

New features in DHARMa will typically be available on GitHub 1-2 months before they are on CRAN. If you want to install the current (development) version from this repository, run

```{r}
devtools::install_github(repo = "florianhartig/DHARMa", subdir = "DHARMa", 
dependencies = TRUE, build_vignettes = TRUE)
```
Below the status of the automatic tests via GitHub Actions

[![R-CMD-check.yaml](https://github.com/florianhartig/DHARMa/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/florianhartig/DHARMa/actions/workflows/R-CMD-check.yaml)

Changes between versions are listed in the [release notes (NEWS)](DHARMa/NEWS.md).

### Development branches / older releases

To install a specific (older) release, or a particular branch, decide for the version number that you want to install in [https://github.com/florianhartig/DHARMa/releases](https://github.com/florianhartig/DHARMa/releases) (version numbering corresponds to CRAN, but there may be smaller releases that were not pushed to CRAN), or branch and run 

```{r}
devtools::install_github(repo = "florianhartig/DHARMa", subdir = "DHARMa", 
ref = "v0.6.0", dependencies = TRUE, build_vignettes = TRUE)
```
with the appropriate version number / branch as argument to ref. 

# Contributing to DHARMa

Contributions to DHARMa are welcome. Please read the [contributing guidelines](CONTRIBUTING.md) before opening an issue or pull request. Note in particular the policy on AI-generated contributions (see also the [instructions for AI coding agents](AGENTS.md)) and the criteria for acknowledgement.

See also:

* [Code of conduct](CODE_OF_CONDUCT.md)
* [Adding support for new R packages](ADDING_PACKAGES.md)
* [Maintaining DHARMa](MAINTAINING.md) (for the DHARMa team)

# Acknowledgements

The DHARMa package has been funded by the **Deutsche Forschungsgemeinschaft (DFG)**, project number 528747641 (2024-now).

A question by Catalina Gutiérrez Chacón provided Florian with the motivation to write the first version of DHARMa. Thanks for useful suggestions to improve DHARMa by Jochen Fründ, Tomer J. Czaczkes, Luis Cayuela Delgado, Alexandre Courtiol, Jim Thorson, Lukas Lohse, jmniehaus, justintimm and many other people that made comments on GitHub, Cross Validated or via email. 

# Copyright and license

Copyright (C) 2015–2026 Florian Hartig and the DHARMa authors and contributors. DHARMa is free software, licensed under GPL (>= 3).
