# Message for mixed models with many random effects (#707)

**Question:** `testQuantiles()`, `testUniformity()` and, in some cases, the default `testDispersion()` flag correct mixed models if there are many random effects (REs) and few observations per level, because conditional simulations treat the fitted REs as known. What should DHARMa 0.6.0 do about it?

**Options**

| Option | False positives | Power | Decision |
|---|---|---|---|
| Test the height and shape of the quantile lines against unconditional simulations | 1 of 101 correct settings above 7.5 % | much lower, e.g. 30 instead of 82 % for a Gaussian model with unequal variances (20 levels x 5 observations) | rejected for 0.6.0; does not help `testUniformity()` |
| Simulate conditional on one random draw of the REs | 2-6 % | similar on average, lower for some problems | changes the residuals of all mixed models; considered for 0.6.1 |
| Keep `testQuantiles()` and `testUniformity()`, display a message if a significant result can have this cause | unchanged | unchanged | **0.6.0** |

**Rule for the message of `testQuantiles()`, `testUniformity()` and `testCategorical()`:** number of REs > 3 * sqrt(number of observations). The deviation of the residuals from uniformity grows with the number of REs per observation, and a test detects it better the more observations there are, so REs / observations * sqrt(observations) = REs / sqrt(observations) is a natural measure.

- **Choice of the limit:** 101 correct models with a random intercept (development version e77954b, 100 to 200 data sets each; settings of a first study with random models, script not in the repository). With the limit 3, 50 of the 51 settings in which `testQuantiles()` was significant in more than 10 % of the data sets are above the limit, and 28 of the other 50 are below it. A limit of 4 misses one more setting and has 34 of 50 below it. The settings above the limit without a problem have mainly RE variances near 0, rare events, or are just above the limit (100 levels x 10 observations).
- **Other models:** the REs of all terms are added up, with two per level for a random intercept and slope, and for nested factors (`a/b`) the levels of both. With one per level, the message would be missing for most random slope models with false positives (`707_message.R`, slope and intercept with SD 1, 300 data sets per setting; % of data sets):

  | Levels x obs. | REs / sqrt(n) | Model | `testQuantiles()` | `testUniformity()` | Message |
  |---|--:|---|--:|--:|--:|
  | 20x10 | 2.8 | Gaussian | 5 | 0 | 0 |
  | 60x20 | 3.5 | Gaussian | 6 | 0 | 6 |
  | 60x12 | 4.5 | Gaussian | 12 | 0 | 12 |
  | 100x12 | 5.8 | Gaussian | 27 | 4 | 27 |
  | 100x5 | 8.9 | Gaussian | 68 | 20 | 68 |
  | 20x10 | 2.8 | Poisson | 9 | 1 | 0 |
  | 60x20 | 3.5 | Poisson | 11 | 1 | 11 |
  | 60x12 | 4.5 | Poisson | 19 | 5 | 21 |
  | 100x12 | 5.8 | Poisson | 43 | 23 | 49 |
  | 100x5 | 8.9 | Poisson | 82 | 70 | 87 |

- **Direction:** no message if the mean of abs(residual - 0.5) is at least 0.25 (uniform residuals: 0.25), because this cause concentrates the residuals around 0.5. It was below 0.25 on average in all correct settings, and 0.271 for Poisson models of negative binomial data, for which the tests are significant for a good reason.
- **Check with new data** (`707_message.R`, random intercept, lme4, 300 data sets per setting; % of data sets with p < 0.05, ranges over Gaussian, Poisson and binary models):

| Levels x obs. | Levels / sqrt(n) | RE SD | `testQuantiles()` | `testUniformity()` | Message | `testQuantiles()`, unconditional | `testUniformity()`, unconditional |
|---|--:|--:|--:|--:|--:|--:|--:|
| 20x10 | 1.4 | 0.5 | 2-6 | 0 | 0 | 2-4 | 0 |
| 20x10 | 1.4 | 1.0 | 1-5 | 0-2 | 0 | 2-3 | 0-1 |
| 20x10 | 1.4 | 3.0 | 1-3 | 0-2 | 0 | 3-24 | 0-23 |
| 100x30 | 1.8 | 0.5 | 2-8 | 0-1 | 0 | 2-5 | 0 |
| 100x30 | 1.8 | 1.0 | 2-8 | 0-3 | 0 | 2-9 | 0-6 |
| 100x30 | 1.8 | 3.0 | 2-5 | 0-2 | 0 | 3-62 | 4-78 |
| 50x5 | 3.2 | 0.5 | 4-6 | 0-1 | 3-5 | 1-2 | 0 |
| 50x5 | 3.2 | 1.0 | 5-13 | 0-2 | 5-13 | 2-4 | 0 |
| 50x5 | 3.2 | 3.0 | 4-13 | 0-2 | 4-13 | 3-10 | 0-4 |
| 100x10 | 3.2 | 0.5 | 5-8 | 0-1 | 5-8 | 1-5 | 0 |
| 100x10 | 3.2 | 1.0 | 6-15 | 0-6 | 6-17 | 1-3 | 0 |
| 100x10 | 3.2 | 3.0 | 5-8 | 1-4 | 5-9 | 4-24 | 0-21 |
| 100x5 | 4.5 | 0.5 | 6-9 | 0 | 6-9 | 2 | 0-1 |
| 100x5 | 4.5 | 1.0 | 12-23 | 0-5 | 12-23 | 2-3 | 0 |
| 100x5 | 4.5 | 3.0 | 7-26 | 1-7 | 7-26 | 4-11 | 0-5 |
| 300x10 | 5.5 | 0.5 | 12-27 | 0-5 | 12-27 | 3 | 0 |
| 300x10 | 5.5 | 1.0 | 29-55 | 3-27 | 29-58 | 2-5 | 0 |
| 300x10 | 5.5 | 3.0 | 14-37 | 5-12 | 16-38 | 3-24 | 1-25 |
| 100x3 | 5.8 | 0.5 | 4-11 | 0-2 | 4-11 | 2-3 | 0 |
| 100x3 | 5.8 | 1.0 | 16-41 | 0-11 | 16-45 | 2-5 | 0 |
| 100x3 | 5.8 | 3.0 | 17-63 | 6-22 | 20-64 | 2-7 | 0 |
| 300x3 | 10.0 | 0.5 | 7-27 | 0-12 | 7-30 | 2-3 | 0 |
| 300x3 | 10.0 | 1.0 | 55-94 | 24-93 | 56-98 | 1 | 0 |
| 300x3 | 10.0 | 3.0 | 45-100 | 35-100 | 53-100 | 3-5 | 0-1 |

Wrong models (RE SD 1; Gaussian model of data with heavy tails, t distribution with 3 degrees of freedom; Poisson model of negative binomial data, size 1):

| Levels x obs. | Model | `testQuantiles()` | `testUniformity()` | Message | `testQuantiles()`, unconditional | `testUniformity()`, unconditional |
|---|---|--:|--:|--:|--:|--:|
| 100x3 | Gaussian | 96 | 77 | 96 | 52 | 27 |
| 300x3 | Gaussian | 100 | 100 | 100 | 92 | 74 |
| 100x3 | Poisson | 33 | 46 | 0 | 24 | 43 |
| 300x3 | Poisson | 83 | 96 | 0 | 84 | 98 |

**Advice in the help:** with up to 5 observations per level and an RE SD up to 3, unconditional simulations are a good check: at most 11 % of the correct models are significant. With 10 or more observations per level and a large RE variance (SD 3 on the link scale, Gaussian residual SD 1), they are not, because all residuals of a level share the same simulated RE: `testQuantiles()` is then significant for 22 to 62 % of the correct Gaussian and Poisson models. For this reason, the message only says "compare with".

**Not covered** (no message): refits, residuals from `recalculateResiduals()` or `createDHARMa()`, INLA models, `mgcv` smooths other than `bs = "re"`, covariance structures, and `glmmTMB` smooth terms. `testOutliers()` can be significant because of too few outliers. For `testUniformity()` in Gaussian models, the limit is lower than necessary.

## `testDispersion()`

The rule above does not fit the default dispersion test. Simulations with the version of 0.6.0 (standard error of the predictions, see `663.md`) show that false positives remain only in the cases below. In the other settings, a significant result is reliable and a message would only create doubts. Models with REs in `ziformula` can also be flagged (see `?testDispersion`), without a message. The message is displayed for

- **underdispersion with rare events:** less than 0.2 events per observation (binomial models: events or non-events) and more than 1.5 * sqrt(n) REs. Binomial models with 2 trials are the most critical ones (up to 78 % of the correct models); with at least 0.3 events per observation, at most 5 % are flagged.
- **underdispersion in negative binomial (quadratic variance) and Gamma models** with more than 1.5 * sqrt(n) REs: 14-22 % with very strong dispersion (`663_standardError.R`). Overdispersion does not give a message any more: with the version of 0.6.0, 5 % are flagged with 3000 levels x 5 observations (99 % with the development version before, 100 % with 0.5.1).
- **lognormal models** with more than 3 * sqrt(n) REs (underdispersion: 1.5). In glmmTMB, 41 % of the correct data sets were flagged as overdispersed in an unfavourable setting (`663_standardError.R`, 200 levels x 3 observations; 35 % with 0.5.1), because the predictions are far from the true means.

`707_messageDispersion.R`: random intercept with SD 1, glmmTMB, 200 data sets per setting; % of data sets with p < 0.05, ranges over 200x5, 500x2, 300x3 and 300x10 levels x observations (intercept 0) or 200x2, 200x5 and 500x2 (rare events). Overdispersed data (200x5 and 500x2): additional normal noise with SD 1 for each observation. With 20x10, below the limits, no message was displayed.

| Data | Model | Intercept | Events per obs. | Overdispersed | Underdispersed | Message |
|---|---|--:|--:|--:|--:|--:|
| correct | Gaussian | 0 |  | 0 | 0 | 0 |
| correct | Poisson | 0 | 1.94 | 1-2 | 0-1 | 0 |
| correct | binary | 0 | 0.50 | 0 | 0 | 0 |
| correct | binomial, 2 trials | 0 | 1.00 | 0-2 | 0-4 | 0 |
| correct | nbinom2 | 0 | 1.94 | 2-4 | 0-1 | 0-1 |
| correct | Gamma | 0 |  | 0-6 | 0-5 | 0-5 |
| correct | Poisson | -4 | 0.04 | 2-5 | 0-4 | 0-4 |
| correct | binomial, 2 trials | -4 | 0.06 | 0-2 | 16-78 | 16-78 |
| correct | nbinom2 | -4 | 0.04 | 0-5 | 0-2 | 0-2 |
| correct | Poisson | -3 | 0.10 | 2 | 1-2 | 1-2 |
| correct | binomial, 2 trials | -3 | 0.15 | 0-1 | 4-24 | 4-24 |
| correct | nbinom2 | -3 | 0.10 | 2-12 | 0 | 0 |
| correct | Poisson | -2 | 0.26 | 1-2 | 0-1 | 0 |
| correct | binomial, 2 trials | -2 | 0.33 | 0-1 | 2-5 | 0 |
| correct | nbinom2 | -2 | 0.26 | 2-4 | 0 | 0 |
| correct | Poisson | -1 | 0.71 | 0-2 | 0 | 0 |
| correct | binomial, 2 trials | -1 | 0.62 | 0-1 | 0-3 | 0 |
| correct | nbinom2 | -1 | 0.72 | 2 | 0 | 0 |
| overdispersed | Poisson | 0 | 3.21 | 100 | 0 | 0 |
| overdispersed | binomial, 2 trials | 0 | 1.00 | 89-99 | 0 | 0 |

Rare events (intercept -4) with fewer than 3 * sqrt(n) REs, same script, % flagged as over- / underdispersed; the message is displayed for the underdispersed data sets if REs / sqrt(n) > 1.5:

| Levels x obs. | REs / sqrt(n) | Poisson | Binomial, 2 trials |
|---|--:|--:|--:|
| 20x10 | 1.4 | 6 / 1 | 3 / 0 |
| 20x50 | 0.6 | 3 / 1 | 2 / 2 |
| 60x17 | 1.9 | 5 / 4 | 6 / 8 |
| 100x12 | 2.9 | 3 / 5 | 2 / 8 |
| 100x20 | 2.2 | 4 / 3 | 4 / 4 |
| 100x50 | 1.4 | 2 / 3 | 2 / 4 |
| 300x50 | 2.4 | 5 / 3 | 6 / 2 |

Versions: lme4 2.1.0, glmmTMB 1.1.15.2, R 4.6.2; DHARMa: development version 0.6.0 with this change.
