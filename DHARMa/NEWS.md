NOTE: for more news about the package, see https://github.com/florianhartig/DHARMa/releases

# DHARMa 0.6.1 (in development)

## New features

* `getResponseCovariance()` and `rotation = "fitted"` now also support `lme4` models (`lmer()`, `glmer()`, `glmer.nb()`, e.g. with `ar1()` in lme4 >= 2.0), `spaMM` models (e.g. `AR1()`, `Matern()`, `corrMatrix()`; Gaussian and Poisson) and `phylolm` models (BM, OU, lambda, kappa, delta, EB). Before, they stopped with "not implemented" for these classes (#664).

* `simulateResiduals()` gives a message (once per session) if the model has a temporal, spatial or phylogenetic covariance structure (e.g. `glmmTMB` `ar1()`, `exp()`, `propto()`; `lme4` `ar1()`; `spaMM` `AR1()`, `Matern()`, `corrMatrix()`; `phylolm`) and the residuals are not rotated, recommending unconditional simulations with `rotation = "fitted"` or `"estimated"`; defaults are unchanged (#664).

* `testTemporalAutocorrelation()` has a new option `type = "Ljung-Box"` (arguments `lag`, `fitdf`), which tests the autocorrelation at several lags jointly, e.g. for rotated residuals of models with a temporal covariance structure; the default (Durbin-Watson) is unchanged (#664).

# DHARMa 0.6.0

This is a major maintenance release with substantial improvements of core functions. Residuals and several test results therefore differ from earlier versions (details in the linked issues and pull requests); earlier results can be reproduced with DHARMa 0.5.1.

## Major changes for all models

* PIT residuals (the default): for count data, too many outliers were reported for correct models. Residuals are now randomized ranks among the observed and simulated values; all change, also for continuous responses. They are never exactly 0 or 1: to find outliers, use `outliers()` (`lowerQuantile` and `upperQuantile` now default to `NULL`) instead of comparing with 0 or 1. Objects from earlier versions give a warning and should be recalculated (#658).
* Seeds: results with a `seed` depended on the random state of the session and on refits; simulations and residuals change (#644, #674). In all functions with a `seed` argument, a seed drawn in the call, e.g. `seed = sample.int(1e6, 1)`, now differs between calls (before, it was always the same) (#699).
* `createDHARMa()` and `recalculateResiduals()` reused the random numbers of data simulated with the same seed (default 123), so that residuals of correct models could correlate with a predictor. They now use a separate seed; residuals change, also for continuous responses (with `refit = TRUE` only for integer responses) (#699).
* `testDispersion()`: correct mixed models were often flagged as overdispersed; results change, mainly for these models (#666, #699). Negative binomial (quadratic variance), Gamma and Tweedie (power near 2) mixed models with many groups and few observations per group can still be flagged, but less often (#707).
* `testQuantiles()` and quantile lines in `plotResiduals()`: the qgam summaries rejected correct models too often; a calibrated test replaces them, p-values change. A line is now red only if the combined test is also significant (@bbolker, #185, #654).
* `testOutliers()`: the binomial test is now the default also for integer responses. The bootstrap no longer overestimates the expected number of outliers and gives the same result in repeated calls. Results change (#619, #635, #658, #699).
* Simulation-based tests (`testGeneric()`, `testDispersion()`, `testZeroInflation()`, bootstrap in `testOutliers()`, `simulateLRT()`): p-values were slightly too small and could be 0. They are now (b + 1) / (nSim + 1) instead of b / nSim, with b the number of simulated values at least as extreme as the observed one (#691).
* Missing responses: tests, plots and `recalculateResiduals()` now omit these observations, with a message, instead of stopping or returning NA (#134).
* Refits of models with `subset` or NA rows recomputed terms such as `poly()` on fewer rows than in the fit; terms are now the same as in the fit, so results change (#677).
* `rotation = "estimated"`: residuals were too wide unless there were many more simulations than observations; residuals change (#665).
* `recalculateResiduals()` after `refit = TRUE` did not group the simulated responses, so that `testZeroInflation()` and `testGeneric()` could give p = 0 for correct models (#610, #637).
* Smaller changes of results: integer responses are detected from the simulations instead of the name of the family (#627); `recalculateResiduals()` with only `rotation` (without `group` or `sel`) now rotates the residuals, before it was ignored (#665); NA values of a predictor are omitted with `rank = TRUE`, before they were ranked highest (#685).

## Major changes for single model types

* k/n binomial models and factor responses: with `refit = TRUE`, simulations were stored on another scale than the response, so `testGeneric()` and `testZeroInflation()` could be wrong (#637). For k/n models, `fittedPredictedResponse` is now the number of successes instead of a proportion, which changes the default x-axis of `plotResiduals()` and predictor of `testQuantiles()` (#646); `fittedResiduals` are now numbers of successes also with `refit = FALSE`; scaled residuals do not change (#680).
* `glmmTMB` k/n binomial models with a proportion response and `weights`: for some numbers of trials (e.g. 49), rounding made correct models look wrong; the residuals are now the same as with `cbind()`. Grouped residuals of `glm` and `lme4` models with `weights` can change slightly for the same reason.
* `gam` models with several linear predictors (e.g. `gaulss()`): the fitted values contained all linear predictors, so that e.g. `testDispersion()` stopped; now only the first one (the mean) is used. For these models, `refit = TRUE` and the argument `offset` of `gam()` now stop with a clear error (#600, #629).
* `glmmTMB` (version 1.1.10 or later is now required for simulations) (#700):
    * Random effects in `ziformula` were re-simulated in conditional simulations (the default), so that residuals of correct models differed between groups; residuals, and `simulateLRT()` with such a null model, change.
    * Models with `rr()` terms (where correct models were flagged as overdispersed), or with structures such as `propto()` in `ziformula`, are now simulated unconditionally (all random effects), with a message. The residuals now contain the fitted correlation, e.g. differences between groups.
    * Smooth terms such as `s(x)`: a new warning names alternatives, because `glmmTMB` re-simulates the smooths, so that correct models usually look wrong; results do not change.
* `lme4` models with missing values, `subset` or data sorted after the fit: in some cases, e.g. missing values in a predictor and, in other rows, in the response, conditional simulations of `lme4` (2.1-0) assigned the random effects to the wrong rows; residuals change. Models with `subset` or missing values in a grouping factor stopped with an error (#134, #679).
* `brms` models with censored responses (`cens()`): correct models looked wrong, because the simulations of brms are not censored. Censored observations are now replaced by simulations from their censoring region, so residuals and test results change; for these models, `refit = TRUE` and autocorrelation terms stop with an error (#687).
* Gaussian `mgcv::bam(rho = )` models with identity link: simulations ignored the AR1 errors, so that e.g. `testDispersion()` could reject correct models; the errors are now simulated, so residuals and test results change. Refits of all `bam(rho = )` models use the `rho` of the fitted model (#671).
* `phylolm` and `phyloglm`: models fitted inside a function now work, and simulations are much faster. Results change for `phyloglm` with `y ~ x - 1` (the predictor was ignored) and for OU models on non-ultrametric trees (#668).
* `GLMMadaptive` with `cbind()`: raw residuals (`getResiduals()`) are now on the proportion scale, and refits work (#657).

## Removed or now an error

* Observations with 0 trials: `simulateResiduals()` now also stops for `glmer`, `glmmTMB`, `GLMMadaptive` and `brms` models, as for `glm` and `gam`, and for prior weights of 0 in binomial `glmer`, `glmmTMB` and `spaMM` models; so does `testDispersion(type = "PearsonChisq")` for `glmer`, `glmmTMB` and `gam`. These rows had random residuals or caused unclear errors. Please remove them and refit; estimates do not change (for `gam`, slightly) (#701).
* These inputs now stop, because they could give wrong results: in `testTemporalAutocorrelation()`, `time = NULL` (random times before), NA, text, or a factor of numbers sorted as text, e.g. `factor(as.character(1:100))`; in `testSpatialAutocorrelation()`, NA or factor coordinates (unless the levels increase in steps of 1); in `testGeneric()`, a `summary` that is not a function returning one number; in `testQuantiles()`, `quantiles` that are not distinct values between 0 and 1. `sel` formulas must return `TRUE` / `FALSE`; row indices, e.g. `~which(x > 0)`, are no longer supported (#654, #669, #693).
* These models now stop: `gamm()$gam` and `gamm4()$gam`, which lack the random effects (#669); `simulateLRT()` with brms models, whose results were meaningless (#687); refits after changes of the data, which were silently used (#623, #631, #677); beta-binomial models with more than one trial from `GLMMadaptive` before 0.9-9, whose simulations ignore the number of trials (@algoria-contributions, #643).
* Dependencies: the package gap (about 40 further packages) is no longer imported; `plotQQunif()` draws the same plot, but ignores gap-specific options with a warning (#674). `sfsmisc` moved to Imports (#639). The minimal R version is now 3.6.0 (#676).

## New features

* `testDispersion(type = "partialRefit")` and `getPartialRefit()`: a dispersion test for mixed models, usually with more power than the default, which is often conservative (#666).
* Models with covariance structures: `getResponseCovariance()`, `rotation = "fitted"` (glmmTMB, Gaussian `mgcv::bam(rho = )`, mmrm) and a new vignette (#665, #671, #358).
* INLA and inlabru: support for models with one likelihood, with simulations from joint posterior draws (conditional on all latent effects) and population-level predictions as fitted values (#341, #688).
* mmrm: support for mixed models for repeated measures, with all covariance structures (#358).
* New vignette "Supported packages" with limitations and workarounds for each regression package (before in the main vignette). "DHARMa for Bayesians" has a clearer workflow and advice on how weak and strong priors affect residuals and tests (#59, #446, #692).
* Plots state the interpretation of test results, e.g. "Overdispersion", instead of "significant" / "n.s."; `testGeneric()` has a new argument `interpretation` (#645, #652).
* Boxplots of categorical predictors show the residuals as jittered points (`jitterPoints` in `plotResiduals()` and `testCategorical()`) (#615, #617).
* Package website <https://florianhartig.github.io/DHARMa/> (#667) and a package logo (#706); help pages with return values, overview tables and figures (#673, #678).
* Smaller additions: `outliers(strict = TRUE)` returns only observations outside the range of all simulations; `recalculateResiduals()` returns the group of each grouped residual in `$groupLevels`; DHARMa objects record in `$rotated` whether residuals were rotated (#658, #624, #665).

## Bug fixes and smaller changes

* Formula arguments used only their first variable and are now evaluated as written, e.g. `form = ~log(x)` (#624, #631); `recalculateResiduals()` now aggregates predictors per group (#624). `GLMMadaptive` and `phylolm`: formula predictors were not in the order of the residuals, so tests and plots could be wrong (#609, #624).
* `glmmTMB` `combinomial()` models are now treated as k/n binomial models: residuals were wrong with a proportion response and `weights`, and with `cbind()` the fitted values were proportions (#675, #686). `gam` simulations with binomial weights are now integers (#629).
* Models fitted with `na.action = na.exclude` stopped or gave NA p-values; results are now the same as with `na.omit` (#88). `createDHARMa()` with `rotation` supports missing responses; predictors, groups and distance matrices can have one value (row) per row of the data, including rows not used in the fit, if DHARMa can access these data (#134).
* Refits: failed refits no longer cause false warnings or NA p-values in `simulateLRT()` and `testDispersion(refit = TRUE)` (#658, #666, #674, #685); refits now work for `lmerTest`, `spaMM` with transformed response and `glmmTMB` with `propto()` (#626, #665).
* `getData()` failed for most models (e.g. `glm`, `glmmTMB`) if `lme4`, `nlme` or `mgcv` were attached after DHARMa, because `nlme::getData()` was called; `nlme::getData()` now also works for these models (#676).
* `recalculateResiduals()` with row numbers or a formula in `sel` now also works for models fitted without the argument `data` (#622, #631), and `simulateResiduals()` for brms models with fewer posterior draws than simulations: draws are reused, with a message (#591, #627).
* `testCategorical()` failed for factors with unused levels (@averill-murray, #348, #617).
* `plot()`, `plotResiduals()`, `testQuantiles()` and `testOutliers()` no longer change the random state of the session (#619).
* `recalculateResiduals()`: new message (and help) if conditional residuals are grouped by a random effect, because these grouped residuals concentrate around 0.5 even for correct models; use unconditional simulations instead (#383).
* `spaMM`: `re.form = ~(1 | group)` with `simulateREs = "user-specified"` gives misleading residuals for models with several random effects, and now gives a warning (#693).
* `createDHARMa()` help: for hierarchical models with conditional simulations, it now recommends the population-level prediction as `fittedPredictedResponse`; with the median posterior prediction recommended before, `testDispersion()` reported underdispersion for correct models (#341).
* Messages: clear messages for unsupported models and inputs instead of unclear errors (#618, #626, #629, #665, #669), e.g. for `phyloglm(method = "poisson_GEE")` (@Rekyt, #478). New messages for `bam(rho = )` and `glmmTMB` `propto()` models and for `method = "traditional"` without refits (#665, #669, #671). The prior-weights warning also covers `brms` and no longer appears for Gaussian `gam` models or weights of 1 (#626, #669, #673). The startup message names the changes (#678).
* `runBenchmarks()`: parallel runs are now reproducible with `set.seed()` or the new argument `seed`, and give the same results as sequential runs; results of sequential runs with a given seed change. Without `controlValues`, parallel runs also work for functions without arguments; `parallel = 1` uses one core (#704, #705).
* Small fixes in tests, plots, printed output and helper functions (#617, #627, #635, #639, #668, #669, #673, #678, #685).

# DHARMa 0.5.1


## Bugfixes

* `testDispersion` (type = "DHARMa", refit = FALSE) was biased for binomial models with more than one trial (k/n models, specified via `cbind(k, n - k)` or as proportions with the number of trials given in `weights`): residuals were calculated as observed / simulated number of successes minus the fitted *proportion*. Residuals are now calculated with the fitted values on the scale of the observed response (expected number of successes), provided by the new function `getFittedResponse`. Poisson, Bernoulli (0/1) and all other models are not affected (#557).

* Version 0.5.0 was changing the `glmmTMB` model object "simcode" when using simulateResiduals. We fixed this problem by restoring the original simcode to the model object (#538).

* Fixing bug in predictions via getFitted for `gam` and `bam` models. Predictions are now unconditional on random effects and factor smooth interactions; previously they were conditional (#544).

* Fixed `gam` simulations without mgcViz or with `mgcViz = FALSE` (#567).

* Binomial models with `cbind()` response and additional prior weights now stop with an informative error (#568).

* `bam` models with the `offset` argument now stop with an error if mgcv excludes the offset from the fitted values (#572).

* Simulations of `gam` models with `cbind()` response via mgcViz are now integers (#590).

* Solving duplicated plots in `plotResiduals`: (1) when having quadratic effects written with I(variable) in the formula, and (2) for brms with transformed variables in the formula, e.g. `log(variable)` (#536, #542).

* Small fixes in `plotResiduals(form = ~x | group)` (#573).

* `recalculateResiduals()` now sets `nObs` and `nGroups` to the number of grouped residuals, which fixes `testOutliers()` and `testTemporalAutocorrelation(time = NULL)` for grouped residuals (#603, #605).

* `recalculateResiduals()` now stops if fewer than 2 residuals remain after grouping and selection, and warns if fewer than 10 remain (#604).

* `plotResiduals(form = ...)`: default title no longer reads "DHARMa residual Residual vs. predictor"; `recalculateResiduals()` gives an informative error if not called on a DHARMa object.

* Minor fixes in testSpatialAutocorrelation: DHARMa errors if repeated values for space in distMat, extended help, improved plot titles and legend (#73, #546).

* Revised weights handling: introduced more robust check for prior weights (especially in n/k models) with new helper function `hasWeights` (#230, #540).

* Predictions from `GLMMadaptive` models are now created using `fitted()`, which avoids errors on models with transformations (e.g. offset, log) (#556).

* brms: `getPearsonResiduals()` stops with an informative error; unconditional simulations re-simulate the random effects instead of setting them to zero and stop for unsupported models (#574).

* Fix in behavior of `update()` on models with transformed predictors (e.g. `offset()`). This fixes behavior of `getRefit` and related functions such as `simulateLRT` (#351).

* `getRefit()` now works for transformed responses (e.g. `log(y)`) and glmmTMB `cbind()` responses, and `simulateResiduals(refit = TRUE)` works for glmmTMB proportions with weights and stops with an informative error if all refits fail (#571).

* `getRefit()` now works for models fitted with `subset` given as row numbers or as a logical vector defined outside the data (#599).

* Small output fixes in `testCategorical()`, `testOutliers()` and `print.DHARMa` (#569).

* `runBenchmarks()` no longer warns about NA values when the output contains none (#577).

* `testTemporalAutocorrelation()` no longer fails if AlgDesign is loaded, e.g. via agricolae (#504).

* `plotResiduals(form = ~x | group %in% c(...))` now plots one panel per selected group level instead of a wrong subset of the data; comparison operators other than `==`, such as `!=`, give an error (#596).

* `plotResiduals(absoluteDeviation = TRUE)` now also transforms the residuals for factor predictors, `form = ~x | group` and `~x | group == "level"` (#596).

* `testDispersion()` with `refit = TRUE` now aggregates the observed Pearson residuals like the refitted ones after `recalculateResiduals()`, and warns and returns NA if these are all (close to) zero (#575).

* `testQuantiles()` now gives the same results with and without plot, evaluates transformations such as `~log(x)`, and stops for categorical predictors and formulas with several variables (#576).

* `recalculateResiduals()` now always uses the traditional randomization for residuals with `refit = TRUE`, as `simulateResiduals()` does, so `rotation` is not available for them; `$method` of both functions stores the method used (#589).

* `simulateResiduals(refit = TRUE)` now randomizes the residuals of binomial and beta-binomial models with more than one trial on the scale of the number of successes instead of proportions, which had removed most of the power (#598).

## Minor changes

* `testOutliers()`: argument `plotBoostrap` renamed to `plotBootstrap`, old name deprecated (@BertvanderVeen, #535, #560).

* `plotResidualsAll()` is deprecated, use `plotResiduals()` with `form` instead (#596).

* Plot titles of `simulateLRT()` and `testOutliers()` now explain the line colors (@BertvanderVeen, #535).

* New compatibility function `getFittedResponse`, which returns the fitted values on the scale of the observed response, i.e. the expected number of successes for k/n binomial models (`getFitted` returns proportions). It is used in `testDispersion`.

* Documentation: improved vignette (more explanations for conditional vs unconditional simulations); corrected several errors in help files, examples and vignette (#570).




# DHARMa 0.5.0


## Major changes

* For hierarchical models (GLMMs), we changed the default simulations from the supported model's default (mostly unconditional) to conditional simulations (for most of the supported models and packages). This represents a major change in the calculated scaled residuals and is implemented to ensure higher power in dispersion and other tests. We expect different results for calculated residuals using this or older `DHARMa` versions. For compatibility, you can use the argument `simulateREs  = "user-specified"` to change back to the model's default (older `DHARMa` versions). See package vignette for more details.

* In `plotResiduals`, we increased the threshold for the automatic change from quantile regression lines to the spline: from 2,000 to 10,000 data points. When it happens, a message is displayed to warn users. Also, when `quantreg = F`, the color of the spline was changed to black because there is no test associated with the line (as there is for quantile regression). 

* In `plotResiduals`, the argument `form` has a new functionality. Beyond the syntax `data$predictor`, it allows now to use the formula structure  `~predictor`, `~predictor1+predictor2`, `~.`,  `~predictor|group` and `~predictor|group == "group_level"` to plot the residuals against specific/all predictors and grouping variables/levels. This works for most of the supported model functions. It solves problems with NAs in datasets that were excluded by the model (#407, #425).

* In `testCategorical`, `recalculateResiduals`, `testQuantiles`, `testSpatialAutocorrelation` and `testTemporalAutocorrelation`, additional predictors (`catPred`, `group, sel`, `predictor`, `time`, `x,y`- respectively) can now be specified as a formula (similar to `plotResiduals`). This handles rows with NAs that were excluded by the model automatically.

* `brms` is now supported by DHARMa for simple models, i.e. models that could also be fit using glmmTMB (no multi-response, multinomial or structural equation models).


## Bugfixes

* Fixing error in runBenchmarks.  

* Fixing inconsistency in testQuantiles(), including rankTransform() help function (#465).


## Minor changes

* Using 95% confidence intervals for confidence bands in plots for testQuantiles(). Before, we were using standard errors (~ 68% CI).

* Vectorized randomization of residuals to improve speed (@StaffanBetner, #493).

* Faster rotation of residuals in `getQuantile()` (argument `rotation`), using `forwardsolve()` instead of `solve()` (@StaffanBetner, #492).

* `getRefit()` now passes additional arguments (`...`) to `update()` (`update_resp()` for `spaMM`) also for `lm`/`glm`, `glmmTMB`, `spaMM` and `GLMMadaptive` models (@LuthanV, #515).

* Adding color legend to testSpatialAutocorrelation().

* New function plotResidualsAll() to plot residuals against multiple predictors/all predictors of the model via plotResiduals(). 

* New function getPredictorNames() extracts names of fixed and random effects (predictors) from a model.

* testCategorical() now allows additional arguments to boxplot via ..., mainly to allow for appropriate x-axis labels when running plotResidualsAll(). 

* Improved appearance of user-specified titles via "main" in plotResiduals(). 

 

# DHARMa 0.4.7

## New Features

* Includes support for the package phylolm.
* New function for testing residual phylogenetic autocorrelation testPhylogeneticAutocorrelation().

## Major change

* New optional argument 'rotation' in simulateResiduals() for the rotation of the residual space prior to calculating the quantile residuals to account for residual covariance as created by temporal, spatial or phylogenetic autocorrelation. 

## Minor changes

* Residual plots: Option to change the red color for significant results to any color of preference through options(DHARMaSignalColor = "red"). This is a good option for color-blind friendly plots.
* Documentation: improved help files and vignette.


# DHARMa 0.4.6

## New Features

* new function benchmarkRuntime() for checking runtime of functions
* new function simulatedLRT() to generate a simulated likelihood ratio test

## Bugfixes

* fixed issue with parallelization in runBenchmarks
* various minor bugfixed and help improvements


# DHARMa 0.4.5

## Minor changes

* included option to simulate mgcv models using the functions implemented in mgcViz which should improve mgcv compatibility with DHARMa

* Added option to include plot title in plot() #320

## Bugfixes

* fixed issues with plotting, see #313 and #274


# DHARMa 0.4.4

## Major changes

* remodelled tests so that all tested packages can be used conditionally

## Minor changes

* re-introduced glmmTMB to suggests
* phyr moved to enhances
* re-modelled package unit tests
* added RStan, CmdStanR, rjags, BayesianTools to enhances, as they could be used with DHARMa
* moved parallel calculations in runBenchmark to R native parallel functions

## New features

* Added rotation option to all functions that create residuals (simulateResiduals, recalculateResiduals, createDHARMa)

## Documentation

* Added help comments about autocorrelation structures, in particular in simulateResiduals, testSpatialAutocorrelation, testTemporalAutocorrelation
* Added example about the use of rotation in testTemporalAutocorrelation
* Improved help of dispersion test


# DHARMa 0.4.3

## Bugfixes

* Removed glmmTMB completely, see #289


# DHARMa 0.4.2

## Bugfixes

* Moved glmmTMB from suggest to import because this package is used in the vignette, see #289

## Minor changes

* Added hurricane dataset
* Help and vignette updates
* phyr added in suggests


# DHARMa 0.4.1

## Bugfixes

* Force method = traditional for refit = T, as it turns out that the PIT method is not a good idea on the residuals, see #272


# DHARMa 0.4.0

This is actually a bugfix release for 0.3.4, but on reflection I decided that 0.4.0 should have been a minor release, so I pushed the version number up to 0.4.0

## Bugfixes

* bugfix in getResiduals, which had consequences for quantile residual calculations with refit = T


# DHARMa 0.3.4

0.3.4 is a relatively important release with various minor improvements a smaller new features, most noteworthy the support of GLMMadaptive

## New features

* added parametric dispersion test in testDispersion (0.3.3.2)
* support for GLMMadaptive (0.3.3.1)
* new plot for categorical predictors
* new plots for result of runBenchmarks

## Major changes

## Minor changes

* changed test statistics in standard dispersion test to standardized variance, to be more in line with standard dispersion parameters
* defaults for plot function unified
* removed option to provide no x,y / time in the correlation tests
* recalculateResiduals now allows subsetting #246
* better input checking in correlation tests #190

## Bugfixes

* bugfix in runBenchmarks included in https://github.com/florianhartig/DHARMa/pull/247
* bugfix in testQuantiles https://github.com/florianhartig/DHARMa/pull/261
* bugfix in getRandomState https://github.com/florianhartig/DHARMa/issues/254


# DHARMa 0.3.3

## Bugfixes

* bugfix in testOutliers, see https://github.com/florianhartig/DHARMa/issues/197
* bugfix in the ecdf / PIT residual function, see https://github.com/florianhartig/DHARMa/issues/195

# DHARMa 0.3.2

## Bugfixes

* bugfix in testOutliers, see https://github.com/florianhartig/DHARMa/issues/182


# DHARMa 0.3.1

## Major changes

* added PIT quantile calculations based on suggestion in #168. For details see ?getQuantiles

## Bugfixes

* bugfix for passing on parameters to plot.default through plotR.DHARMa and plotResiduals

## Minor changes

* added checks / warnings for models fit with weights


# DHARMa 0.3.0

## New features

* quantile regressions switched to qgam, which also calculates p-values on the quantile estimates
* new testQuantiles function, based on the qgam quantile regressions

## Changes

* syntax change for plotResiduals, see ?plotResiduals
* transformQuantiles is deprecated, functionality included in residuals()
* nearly all functions can now also be called directly with a fitted model (for computational efficiency, however, it is still recommended to calculate the residuals first)
* qqPlot now shows distribution, dispersion and outlier test

## Bugfixes

* bugfix #158 for fitting glmmTMB binomial with proportions


# DHARMa 0.2.7

## New features

* added smooth scatter in plotResiduals https://github.com/florianhartig/DHARMa/commit/da01d8c7a9a74558817e4a73fe826084164cf05d
* glmmTMB now fully supported through new compulsory version 1.0 of glmmTMB, which includes the re.form argument in the simulations required by DHARMa https://github.com/florianhartig/DHARMa/pull/140


# DHARMa 0.2.6

## Bugfixes

* return of plotResiduals set to invisible


# DHARMa 0.2.5

## New features

* transformQuantiles function added to transform uniform DHARMa residuals to normal or other residuals

## Minor changes

* several smaller corrections to help


# DHARMa 0.2.4

## Bugfixes

* corrected issues in the vignette
* small corrections to help


# DHARMa 0.2.3

## Bugfixes

* added missing distributions https://github.com/florianhartig/DHARMa/pull/104
* bugfix in simulate residuals https://github.com/florianhartig/DHARMa/issues/107


# DHARMa 0.2.2

## Bugfixes

* fixes bug in Vignette (header lost)


# DHARMa 0.2.1

## New features

* Outlier highlighting (in plots) and formal outlier test, implemented in https://github.com/florianhartig/DHARMa/pull/99
* Supporting now also models fit with the spaMM package

## Major changes

* Remodelled createDHARMa function * option to directly provide scaled residuals was removed
* Rewrote ecdf function for DHARMa to get fully balanced scale, in the course of https://github.com/florianhartig/DHARMa/pull/99

## Minor changes

* a number of smaller updates, mostly to help files

## Bugfixes

* fixes #82 / Bug in recalculateResiduals


# DHARMa 0.2.0

## New features

* support for glmmTMB https://github.com/florianhartig/DHARMa/issues/16, implemented since https://github.com/florianhartig/DHARMa/releases/tag/v0.1.6.2
* support for grouping of residuals, see https://github.com/florianhartig/DHARMa/issues/22
* residual function for DHARMa

## Major changes

* remodeled benchmarks functions in https://github.com/florianhartig/DHARMa/releases/tag/v0.1.6.3
* remodeled dispersion tests in https://github.com/florianhartig/DHARMa/releases/tag/v0.1.6.4, addresses https://github.com/florianhartig/DHARMa/issues/62

## Minor changes

* changed plot function names in https://github.com/florianhartig/DHARMa/releases/tag/v0.1.6.1

## Bugfixes

* fixed bug with zeroinflation test for k/n binomial data https://github.com/florianhartig/DHARMa/issues/55
* fixed bug with p-value calculation via ecdf https://github.com/florianhartig/DHARMa/issues/55


# DHARMa 0.1.6

## New features

* option to apply rank transformation of x values in plotResiduals, see https://github.com/florianhartig/DHARMa/issues/44
* option to convert predictor to factor
* random seed is fixed, random state is recorded

## Minor changes

* changed syntax in tests for spatial / temporal autocorrelation * null provides now random. Also, custom distance matrices can be provided to testSpatialAutocorrelation
* slight changes to plot layout

## Bugfixes

* error catching for crashes in plot function https://github.com/florianhartig/DHARMa/issues/42
* bugfix for glmer.nb testOverdispersionParametric https://github.com/florianhartig/DHARMa/issues/47


# DHARMa 0.1.5

## Minor changes

* fixes a bug in version 0.1.4 that occurred when running simulateResiduals with refit = T. Apologies for any inconvenience.


# DHARMa 0.1.4

## Major changes

* new experimental non-parametric dispersion test on simulated residuals. Extended simulations to compare dispersion tests

## Minor changes

* supports for binomial with response coded as factor
* error catching for refit procedure https://github.com/florianhartig/DHARMa/issues/18
* warnings in case the refit procedure fails or produces identical parameter values https://github.com/florianhartig/DHARMa/issues/20


# DHARMa 0.1.3

## Major changes

* includes support for model class 'gam' from package 'mgcv'. Required overwriting the 'fitted' function for gam, see https://github.com/florianhartig/DHARMa/issues/12

## Minor changes

* plotResiduals includes support for factors
* updates to the help


# DHARMa 0.1.2

* This bugfix release fixes an issue with backwards compatibility introduced in the 0.1.1 release, which used the 'startsWith' function that is only available in R base since 3.3.0. In 0.1.2, all occurrences of 'startsWith' were replaced with 'grepl', which restores the compatibility with older R versions.


# DHARMa 0.1.1

* including now the negative binomial models from MASS and lme4, as well as the possibility to create synthetic data from the negative binomial family
* includes a createDHARMa function that allows using the plot functions of DHARMa also with externally created simulations, for example for Bayesian predictive simulations


# DHARMA 0.1.0

* initial release, with support for lm, glm, lme4
