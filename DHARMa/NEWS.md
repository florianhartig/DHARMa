NOTE: for more news about the package, see https://github.com/florianhartig/DHARMa/releases

# DHARMa 0.6.1 (in development)

## New features

* `getResponseCovariance()` and `rotation = "fitted"` now also support `lme4` models (`lmer()`, `glmer()`, `glmer.nb()`, e.g. with `ar1()` in lme4 >= 2.0), `spaMM` models (e.g. `AR1()`, `Matern()`, `corrMatrix()`; Gaussian and Poisson) and `phylolm` models (BM, OU, lambda, kappa, delta, EB). Before, they stopped with "not implemented" for these classes (#664).

* `simulateResiduals()` gives a message (once per session) if the model has a temporal, spatial or phylogenetic covariance structure (e.g. `glmmTMB` `ar1()`, `exp()`, `propto()`; `lme4` `ar1()`; `spaMM` `AR1()`, `Matern()`, `corrMatrix()`; `phylolm`) and the residuals are not rotated, recommending unconditional simulations with `rotation = "fitted"` or `"estimated"`; defaults are unchanged (#664).

* `testTemporalAutocorrelation()` has a new option `type = "Ljung-Box"` (arguments `lag`, `fitdf`), which tests the autocorrelation at several lags jointly, e.g. for rotated residuals of models with a temporal covariance structure; the default (Durbin-Watson) is unchanged (#664).

# DHARMa 0.6.0

## Major changes

* PIT residuals (default `method = "PIT"`) are now (k + U (t + 1)) / (nSim + 1), the rank of the observation among the nSim + 1 values spread within its cell, so all PIT residuals change once. They are exactly uniform if the model is correct with known parameters (approximately for fitted models) and never exactly 0 or 1. Before, residuals k / nSim placed observations tied with the most extreme simulated values too often in the outer cells, so that `testOutliers()` found too many outliers for count data from a correct model, increasingly so for large data sets; outliers in `testOutliers()` and `outliers()` (`lowerQuantile` and `upperQuantile` now default to `NULL`) are residuals < 1/(nSim + 1) or > nSim/(nSim + 1), see `?getQuantile` (cf. randomized conformal p-values, Bates et al. 2023); plots mark only observations outside the range of all simulations. Code that compares PIT residuals with 0 or 1 no longer finds outliers (use `outliers()` instead), and objects created with earlier versions give a warning and should be recalculated with `simulateResiduals()`; results of earlier versions can be reproduced with DHARMa 0.5.1, e.g. `remotes::install_version("DHARMa", "0.5.1")`. `testDispersion()`, `testZeroInflation()` and `testGeneric()` use the simulated responses and are not affected; `hist()` shows outliers at the margins and stretches the other residuals so that its bins stay flat under H0. Residuals of continuous responses are now also randomized within their cell and therefore depend on the seed, as those of discrete responses already did. (#653).

* `testDispersion()` (default `type = "DHARMa"`, `refit = FALSE`): raw residuals are now calculated relative to the mean of the fitted values and the simulated values, because fitted values of mixed models exclude the random effects that conditional simulations contain, so correctly specified mixed models were flagged as overdispersed, in particular with small groups or observation-level random effects. Dispersion statistics and p-values change, also in `plotQQunif()`, substantially for such mixed models and slightly for other models. The corrected test is often conservative for mixed models; `type = "partialRefit"` (below) usually has more power (#663).

* New `testDispersion(type = "partialRefit")` for lme4, glmmTMB and spaMM (`fitme`) models, which refits the model to unconditional simulations with fixed parameters (new function `getPartialRefit()`); slower, but more accurate than the default for rare events and many groups, except for binary data with very few observations per group (#663).

* `testOutliers()` uses the binomial test by default, also for integer responses; the bootstrap is the default only for traditional residuals (incl. `refit = TRUE`) with duplicated non-integer simulated values and nObs <= 500, and no longer overestimates the expected outlier frequency; the message about inflated type I error rates is removed (#653, #202).

* DHARMa no longer imports the package gap, which brought about 40 further packages into a DHARMa installation: `plotQQunif()` now draws the QQ plot with base R (same plot as before). Its arguments `xlab` and `ylab` now work; the gap-specific options `logscale`, `type`, `base`, `ci` and `alpha` are ignored with a warning; `lcol` still sets the color of the 1:1 line (#648).

## Bugfixes

* `testQuantiles()` and `plotResiduals()`: with `rank = TRUE`, NA predictor values were drawn and tested as the highest ranks, which could show a false trend if the missingness depends on the residuals; they are now omitted, as with `rank = FALSE`. With NA predictor values, `plotResiduals(quantreg = FALSE)` now also draws the smoothing line for `rank = FALSE` (before, it was silently missing), and a predictor with few distinct values plus NA gets the same plot type as without NA (#685).

* `createDHARMa()` and `recalculateResiduals()`: random numbers drawn in the arguments of the call (e.g. `createDHARMa(matrix(rnorm(100), 10), rnorm(10))` or `group = sample(...)`) are no longer affected by the `seed` argument, so repeated calls no longer give identical data (#661).

* `simulateResiduals(refit = TRUE)`: failed refits are no longer counted as duplicate parameter estimates, so failed refits no longer also trigger the warning about optimizer convergence; if all refits fail, the error shows the last refit error, or says that the refits returned NA (before: an empty "Last error:") (#592).

* `simulateLRT()`: if some refits fail, the p-value is now calculated from the successful refits with a warning (before: p-value NA without warning); if all refits fail, it stops with the refit error (before: an unclear error from `hist()`) (#642).

* `simulateResiduals()` and `getRefit()` work for `phylolm` and `phyloglm` models fitted inside a function (before: e.g. "object 'tree' not found"); simulations are now drawn with `phylolm::rTrait()` / `rbinTrait()` instead of phylolm's bootstrap (much faster; same results, except for OU models on non-ultrametric trees, where the bootstrap drew from a modified tree and often failed), and use the predictor for `phyloglm` models with one predictor and no intercept (`y ~ x - 1`); `phyloglm(method = "poisson_GEE")` stops with a message that GEE models are not supported (#478).

* `testUniformity()`, `testDispersion()`, `testZeroInflation()`, `testResiduals()`, `testQuantiles()`, `testTemporalAutocorrelation()` and `testCategorical()` show the name of the object passed in after "data:" in the printed output (before: "simulationOutput", "simulationOutput$scaledResiduals", "scaledResiduals ~ 1" or "dd[x, ]"); `testDispersion(type = "PearsonChisq")` on objects created with `createDHARMa()` stops with a clear message (before: "Non-numeric argument to mathematical function").

* `testUniformity()` with a numeric vector of residuals and `plot = TRUE` (default) no longer stops with "missing value where TRUE/FALSE needed"; the plot then shows only the KS test.

* `simulateResiduals()` for Gaussian `gam` and `bam` models with prior weights warned that the weights are ignored in the simulations, although they are used; the warning now appears only for other families (#672).

* `createData(hasNA = TRUE)` set an NA in the response instead of `Environment1` for `binomialTrials > 1` and stopped with an error for `replicates > 1` (#672).

* `getFitted()` returned its result invisibly for most model classes, and `getRefit()` for brms models; both now return it visibly (#672).

* `plotResiduals()` said "Some quantile regressions failed" in the title also when all failed; it now says "All quantile regressions failed".

* `testDispersion()` printed misleading method names: "via sd of residuals" for the default test, which compares variances, and "via mean deviance residual" for `refit = TRUE`, which compares summed squared Pearson residuals; they now read "via variance of residuals" and "via Pearson residuals".

* `testDispersion()` with `refit = TRUE` removes failed refits from the test instead of returning NA (#663).

* `getRefit()` / `simulateResiduals(refit = TRUE)` now refit on all rows of the data and select the rows used in the fit, in their order. Before, after NA rows were removed, refits failed with "variable lengths differ" for models fitted without `data` with transformed predictors (e.g. `glm(y ~ x + log(z))`) and for offsets, weights or predictors outside the data (#601); with `subset` or removed NA rows, terms such as `poly()`, `scale()` or `splines::ns()` were recomputed on the rows of the fit only, so refitted coefficients differed from the model (#636). Models fitted without `data` and with removed rows stop with a message if their variables were changed after fitting or their subset selects other rows when evaluated again (e.g. random subset).

* `testOutliers(type = "bootstrap")` and `getQuantile(method = "traditional")` no longer stop when some simulations are NA, e.g. after failed refits; `getQuantile(method = "PIT")` stops with a clear message if simulations are NA (before: "missing value where TRUE/FALSE needed"); `plotResiduals(absoluteDeviation = TRUE)` no longer marks residuals of exactly 0.5 as outliers (#653).

* GLMMadaptive beta-binomial models with more than one trial stop with an update message for GLMMadaptive < 0.9-9, whose simulations ignore the trial totals (@algoria-contributions, #565).

* `testCategorical()` no longer fails for factors with unused levels (#348, #616).

* `plotResiduals()` applies transformations in `form`, e.g. `~log(x)`; `~x + I(x^2)` gives two plots (#607).

* After `recalculateResiduals()`, predictors given as formula or as vector with one value per observation are aggregated per group (#359, #298).

* Predictors given as formula are in the order of the residuals for `GLMMadaptive` and `phylolm` models, and work for `phyloglm` models, also with `plotResiduals(form = ~.)` (#609).

* Formula arguments such as `plotResiduals(form = ~x)` or `recalculateResiduals(group = ~g)` and numeric `sel` in `recalculateResiduals()` work for models fitted without `data` argument; variables that are not in the model frame are taken from the environment of the formula (#622, #631).

* `plotResiduals(form = ~.)` no longer fails for models fitted with the `offset` argument (e.g. `glm(..., offset = log(area))`) (#624).

* `getRefit()` / `simulateResiduals(refit = TRUE)` and predictors given as formula (e.g. `plotResiduals(form = ~x)`) use the data stored in the fitted model if possible (e.g. `glm`, `GLMMadaptive`, `spaMM`; for formula predictors also `brms` and the model frame), otherwise the data in the environment, and stop with an error if rows used in the fit were removed or variables of the model were changed after fitting; previously, refits (since 0.5.1) and formula predictors silently used the changed data (#611, #625, #631).

* `getData()` stops with an error instead of returning a function such as `utils::data` (models fitted inside a function) or `NULL` (`lme4` models fitted without `data`), and works for `brms` models with an expression as `data` (#621, #631).

* `simulateResiduals(refit = TRUE)` no longer fails for `lmerTest` models and for `spaMM` models with a transformed response such as `log(y + 1)` (#626).

* Prior weights that are all 1 no longer trigger the warning about ignored prior weights, e.g. for `gamm4()$mer` models fitted without weights (#626).

* `gam` models with several linear predictors (e.g. `gaulss()`): `testDispersion()` and residual plots no longer fail; `refit = TRUE`, offsets via the `offset` argument (ignored by mgcv) and the families `mvn()`, `multinom()` and `cox.ph()` stop with an informative error (#600, #629).

* `gam` simulations of binomial models with the number of trials given via weights are integers; without mgcViz, families that the stats package cannot simulate (e.g. `nb()`) stop with an error recommending mgcViz (#580, #629).

* `getData()` for `spaMM` models returns the data stored in the model object (without rows with NAs); previously it failed for models fitted inside a function or could return another object with the same name (#621, #626).

* `simulateResiduals()` for `brms` models no longer fails if `n` exceeds the number of posterior draws (e.g. the default `n = 250` for a model with 200 draws); draws are then reused, with a message (#591, #627).

* `simulateResiduals()`: `integerResponse` is now detected from the simulated values instead of a list of family names, which missed many integer-valued families (e.g. `glmmTMB` `nbinom12`, `mgcv` `ziP`, `spaMM` `negbin2`); beta-binomial families of `spaMM` and `GLMMadaptive` are now treated as binomial (#620, #627).

* `testSpatialAutocorrelation()` and `testPhylogeneticAutocorrelation()` return and print the chosen `alternative` (#633).

* `createDHARMa()` stores `method`, so `testOutliers(type = "bootstrap")` uses the same randomization method as the residuals; previously it always used PIT (#634).

* `runBenchmarks()` no longer fails if `calculateStatistics` returns a single value (#628).

* `simulateResiduals()` warns that prior weights are ignored in the simulations of `brms` models fitted with `weights()`, as for other model classes (#638).

* `testTemporalAutocorrelation()` stops if `time` is a character vector, whose alphabetical order ("1", "10", "100", "11", ...) was used as time order, or contains NA; `testSpatialAutocorrelation()` stops if `x` or `y` contain NA (#612).

* `testSpatialAutocorrelation()` accepts a `distMat` of class `dist`, `createDHARMa()` accepts the simulations as a data.frame, and `simulateResiduals(refit = TRUE)` works for `lm(..., model = FALSE)` (#612).

* A value of `options(DHARMaSignalColor = ...)` set before loading DHARMa is no longer overwritten when the package is loaded (#613).

* `simulateResiduals(refit = TRUE)` stores `simulatedResponse` as a matrix on the scale of the observed response, as for `refit = FALSE`, and `recalculateResiduals()` aggregates it; previously, `testGeneric()` gave wrong results with `refit = TRUE` for k/n binomial models and for factor responses of glm and lme4 models, `testZeroInflation()` for `cbind()` responses, and both after grouping (#610, #632, #637).

* `simulateResiduals()` stores `fittedPredictedResponse` and `refittedPredictedResponse` on the scale of the observed response, i.e. the expected number of successes for k/n binomial models, as documented in `createDHARMa()`; previously these were predicted proportions. For these models, the default x-axis of `plotResiduals()` and the default predictor of `testQuantiles()` change accordingly; use `form = getFitted(model)` or `predictor = getFitted(model)` for predicted proportions (#502).

* With the same `seed`, results are identical in a fresh R session and in a session with an existing random state, and the randomization of residuals in `simulateResiduals()` no longer depends on the random numbers used by simulations and refits; simulations and residuals therefore differ from earlier versions (#630, #496).

* `testQuantiles()` and the quantile lines in `plotResiduals()` calculate p-values with a calibrated test of whether each quantile curve lies at its expected height and is flat along the predictor, instead of the qgam summaries, which rejected correctly specified models too often, especially for small data (up to a third of correct data sets with 100 observations). The p-values change for all models, warnings of qgam are no longer shown, p-values are no longer `NA`, quantile lines are colored red only if the combined test is also significant, and `quantiles` that are not distinct values between 0 and 1 give an error (#185, #612).

* `simulateResiduals(refit = TRUE)` works for `GLMMadaptive` models with a `cbind()` response (binomial and beta-binomial); `getResiduals()` returns residuals on the proportion scale (observed minus fitted proportion) for these models instead of an n x 2 matrix (#655).

* `rotation = "estimated"` estimates the covariance from the observed and simulated data together instead of from the simulations only; previously, rotated residuals were too wide (too many values near 0 and 1) unless the number of simulations was much larger than the number of observations. Residuals with `rotation = "estimated"` therefore differ from earlier versions. A message recommends more simulations if there are fewer than 5 per residual (#489, #664).

* mgcv `bam()` models with AR1 errors (`rho`): `simulateResiduals()` gives a message that the simulations do not contain the AR1 errors, so that the residuals keep this autocorrelation and autocorrelation tests reject correct models (#664, #671).

* `getRefit()`, `simulateResiduals(refit = TRUE)` and `testDispersion(type = "partialRefit")` for `glmmTMB` models evaluate the refit in the environment of the model formula, so that objects used in the formula are found, e.g. a `propto()` matrix named `C` (before, it was taken to be `stats::C`) (#664).

* `recalculateResiduals()` with `rotation` but without `group` and `sel` returned the residuals unrotated; the rotation is now applied. The rotation of `simulationOutput` is not taken over, so rotated residuals became unrotated after grouping or selection without notice; if `simulationOutput` was rotated and `rotation` is not given, a message is now shown. DHARMa objects store whether the residuals were rotated in `$rotated` (#664).

* `glmmTMB` models with `propto()` terms: `simulateREs = "conditional"` gave unconditional simulations without notice; DHARMa now falls back to unconditional simulations with a message, as for spatial structures (#664).

## Minor changes

* `createDHARMa()`: the help now says that NA observations give NA residuals, which stop e.g. `testOutliers()`, `plotResiduals()`, `plotQQunif()` and `plot()` and make some tests return NA.

* The legend of `testTemporalAutocorrelation()` is smaller.

* The startup message now says that residuals and some test results changed in version 0.6.0, instead of the note on conditional simulations from version 0.5.0.

* New function `getResponseCovariance()`: covariance of the response implied by a fitted `glmmTMB` model with all random effects re-simulated (e.g. `ar1()`, `ou()`, `exp()`, `gau()`, `mat()`, `propto()`; Gaussian, and Poisson / negative binomial with log link). `simulateResiduals()` and `recalculateResiduals()` accept `rotation = "fitted"`, which uses this covariance; the message about the fallback to unconditional simulations for `glmmTMB` spatial structures points to this option (#664).

* New vignette "DHARMa for models with covariance structures"; the main vignette and the help pages now recommend unconditional simulations with rotation for these models (#664).

* `getQuantile()` (and thus `simulateResiduals()`, `recalculateResiduals()`, `createDHARMa()`) checks the dimensions of a rotation matrix and accepts matrices of class `Matrix` (#664).

* `getQuantile()` stops with an explanatory error if the rotation matrix contains Inf / NaN values or is not positive definite (e.g. a fitted correlation near 1), instead of the error from `chol()` (#664).

* Help pages: every exported function documents its return value and has see-also links; the examples of `testTemporalAutocorrelation()`, `testPhylogeneticAutocorrelation()` and `getResponseCovariance()` now run (if the packages they need are installed). New overview tables of the tests (`?testResiduals`), of the supported model classes and of the options of `simulateREs` (`?simulateResiduals`), and of the history of the residual calculation (`?getQuantile`); new figures of the standard residual plot with its elements labelled (`?plot.DHARMa`) and of the residual calculation (`?getQuantile`). Corrected descriptions, e.g. of `integerResponse` (only used for `method = "traditional"` or `refit = TRUE`), of the direction of `alternative` in `testUniformity()` and of k/n data in `testGeneric()` (#672, #613).

* New package website <https://florianhartig.github.io/DHARMa/> built with pkgdown, with help pages and vignettes of the released version (#586).

* `outliers(strict = TRUE)` returns only observations strictly outside the simulation range, independent of the randomization of ties (#653).

* `recalculateResiduals()` returns `groupLevels`, the group of each grouped residual (#359).

* `recalculateResiduals()` gives a message if each group has one observation and the grouped residuals are not in the order of the observations (#624).

* Formula arguments of `testCategorical()`, the autocorrelation tests and `recalculateResiduals(group = )` (e.g. `catPred = ~year > 10`, `group = ~interaction(a, b)`) are evaluated as written; previously only their first variable was used (#624).

* `testSpatialAutocorrelation()` accepts `x` and `y` as a mix of formula and vector (#612).

* `plotResiduals()` / `testCategorical()`: boxplots for categorical predictors show residuals as jittered points with outliers marked (unless `smoothScatter = TRUE`, default for > 10,000 observations; jitter set by the new argument `jitterPoints`, also for numeric predictors); further arguments such as `ylab` are passed to the boxplot (#562, #616).

* `testCategorical()`, `testOutliers()`, `testDispersion()` (with `refit = TRUE`), `testTemporalAutocorrelation()` and `testSpatialAutocorrelation()` mark significant results in their plots with `DHARMaSignalColor` instead of red (#613, #616).

* GEE models (class `gee`, e.g. `geepack::geeglm`) now give a warning that they are not supported (#339).

* `sfsmisc`, used by `createData()` for temporal and spatial autocorrelation, is now in Imports instead of Suggests (#594).

* Plots interpret test results (e.g. "Overdispersion", "Too few outliers", "Positive autocorrelation", "No quantile problem") instead of "significant" / "n.s.", with the same threshold p < 0.05 in all plots (previously p <= 0.05 in some): legends of `plotQQunif()` / `plot.DHARMa()` (after an arrow; the dispersion legend shows the dispersion ratio and sits below the KS legend), titles of `plotResiduals()` (combined quantile test), `testOutliers()`, `testDispersion()`, `testZeroInflation()`, `testGeneric()` (new argument `interpretation`), `testCategorical()` and the autocorrelation tests. The x-axis label of `hist.DHARMa()` no longer says "red" (#563, #650).

* `simulateResiduals()`, `recalculateResiduals()` and `createDHARMa()` give a message if `method = "traditional"` is chosen without refits: these residuals are exactly 0 or 1 for observations below or above all simulations and therefore not uniform for a correct model (see `?getQuantile`). The option remains available, and `refit = TRUE` still uses it (#660).

* `recalculateResiduals()`: a formula for `sel` must return `TRUE` or `FALSE` for each observation, e.g. `sel = ~x > 0`; formulas that return row indices, e.g. `~which(x > 0)`, are no longer supported (#640).

* Clear error messages instead of unclear or internal errors for: `testTemporalAutocorrelation()` without `time` (the fallback to random times for `time = NULL` was removed), `createData()` if `sampleSize` is not a multiple of `numGroups`, `simulateResiduals()` with `n` that is not a whole number > 1, `re.form` for `glmmTMB` models and `use.u` for `lme4` models, multivariate, categorical and ordinal `brms` models and `draw_ids` / `ndraws` for `brms` models, `gamm()$gam` and `gamm4()$gam`, the `mgcv` families `twlss()`, `cnorm()`, `clog()`, `cpois()` and `gfam()`, predictors given as a character string (e.g. `form = "x"`), formula predictors for objects from `createDHARMa()`, panel formulas (`~x | g`) outside `plotResiduals()`, and `sel` in `recalculateResiduals()` that leaves fewer than 2 residuals (#612).

* `testZeroInflation()` gives a message if neither the observed nor the simulated data contain zeros (e.g. for continuous responses), where the test is not informative (#612).

* `plotResiduals(form = ~.)` no longer warns about character variables in the model data, the x-axis label of `testCategorical(catPred = ~x)` is `x`, and `?createData` documents its output columns, e.g. `observedResponse1` and `observedResponse0` for `binomialTrials > 1` (#612).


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
