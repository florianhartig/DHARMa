# Issue 341: simulations from INLA and inlabru, and the dispersion test

Script: `341_inlaSimulation.R` (parts, seeds and versions in its header). Numbers below are from the runs on 2026-12-17 with R 4.6.2, DHARMa 0.6.0 from this repository at c0e84f7, INLA 26.08.07, inlabru 2.15.0, lme4 2.1-0, brms 2.24.1 / rstan 2.39.1.

## Question

A first recipe for DHARMa residuals of `inla()` fits used joint draws of the linear predictor from `inla.posterior.sample()`, added Poisson noise, and passed the median of the simulated means to `createDHARMa()` as `fittedPredictedResponse`. In a first run (not part of the script), it flagged 7 of 50 correctly specified Poisson GLMMs as underdispersed. Are the INLA and inlabru simulations wrong, or is the cause the posterior parameter uncertainty in the simulations, the prior, or the dispersion test itself?

## Design

- Data: y ~ Poisson(exp(0.5 + x + b_g)), x ~ U(-1.5, 1.5), b_g ~ N(0, 0.5²), n = 200; 10 groups × 20 observations and 50 groups × 4 observations, 500 data sets each.
- Fits of the correct model: `inla()` with the default prior on the random-effect precision (loggamma(1, 5e-5)) and with a PC prior (P(sd > 1) = 0.01); inlabru `bru()` with default prior; `glmer()`; brms with default priors (300 data sets per setting; 2 chains × 1000 post-warmup iterations thinned to 250 draws).
- Simulations (250 per data set): INLA joint posterior draws of the linear predictor ("joint"); INLA plug-in at the posterior mean of the linear predictor, i.e. with the fitted random effects and without parameter uncertainty ("plug-in"); inlabru `generate()`; DHARMa defaults for glmer (conditional; unconditional for comparison) and brms (`posterior_predict()`); simulations from the true parameters and random effects ("true").
- Reference values `fittedPredictedResponse`: "cond" = conditional on the fitted random effects (as in the recipe); "pop" = population level, fixed effects only (posterior means of the fixed effects for INLA and inlabru), which is what `getFitted()` returns for glmer, glmmTMB and brms. Since DHARMa 0.6.0, `testDispersion()` centres the residuals at the mean of `fittedPredictedResponse` and the mean of the observed and simulated values (#663, `663.md`). With "pop", this is the default for other mixed models; with "cond", the centre is close to the conditional fitted values, i.e. option 1 rejected in `663.md`.
- Two-sided default dispersion test (`testDispersion()`, `refit = FALSE`) and KS uniformity test, α = 0.05; 95 % Wilson intervals.

## Q1: are the simulations correct? Yes

One data set (part `check`), 4000 draws:
- INLA and glmer agree: fixed effects 0.603 / 1.067 vs 0.602 / 1.065; random-effect estimates differ by at most 0.012; linear predictor max. difference 0.013.
- The `Predictor` rows equal intercept + slope · x + random effect of the same draw (max. difference 4e-16): the random effect is included once, on the link scale. The simulations are conditional on the posterior draws of the random effects of the observed groups; the random effects are not re-simulated from the hyperparameters (unconditional simulations were not tested).
- Draw means and SDs of the linear predictor match `summary.linear.predictor` (mean difference ≤ 0.003, SD ratio 0.98–1.02). Hyperparameters are drawn jointly with the latent field (mean precision of the draws 5.10 vs summary 4.96; within a draw, the SD of the random effects correlates with the drawn random-effect SD, r = 0.42). Defaults of `inla.posterior.sample()`: `use.improved.mean = TRUE`, `skew.corr = TRUE`.
- inlabru `generate()` reproduces the INLA draws (mean difference ≤ 0.005, SD ratio 0.97–1.02).
- The posterior predictive variance is on average 9 % larger than the plug-in Poisson variance (parameter uncertainty).
- Draws of `inla.posterior.sample()` and inlabru `generate()` are reproducible only if both `set.seed()` and their `seed` argument are set (max. difference between two calls: `seed` alone 0.05 / 0.06, `set.seed()` alone 1.29 / 0.91, both 0 / 0). The script sets both.

In the simulation study, INLA joint draws, inlabru and brms give similar statistics and rejection rates with the same reference value (table below), also with 50 groups of 4, where the posterior of the random effects is wide. Nothing indicates an error in the simulations of INLA or inlabru.

## Q2: what causes the underdispersion flags?

Dispersion test: mean dispersion ratio, and share of data sets with p < 0.05 in %, split into underdispersion flags (ratio < 1, with 95 % CI) and overdispersion flags (ratio > 1).

| Simulations | Reference | 10 × 20: ratio | under | over | 50 × 4: ratio | under | over |
|---|---|---|---|---|---|---|---|
| INLA joint (recipe) | cond | 0.86 | 15.2 (12.3–18.6) | 0.2 | 0.59 | 90.6 (87.7–92.9) | 0.0 |
| INLA joint | pop | 0.95 | 0.2 (0.0–1.1) | 0.4 | 0.82 | 3.0 (1.8–4.9) | 0.0 |
| INLA plug-in | cond | 0.94 | 6.8 (4.9–9.4) | 1.6 | 0.77 | 42.8 (38.5–47.2) | 0.0 |
| INLA plug-in | pop | 1.02 | 0.0 (0.0–0.8) | 1.6 | 1.04 | 0.0 (0.0–0.8) | 0.4 |
| INLA joint, PC prior | cond | 0.86 | 15.2 (12.3–18.6) | 0.0 | 0.58 | 92.0 (89.3–94.1) | 0.0 |
| INLA joint, PC prior | pop | 0.94 | 0.6 (0.2–1.7) | 0.0 | 0.81 | 3.8 (2.4–5.9) | 0.0 |
| inlabru `generate()` | cond | 0.86 | 14.2 (11.4–17.5) | 0.4 | 0.59 | 89.0 (86.0–91.5) | 0.0 |
| inlabru `generate()` | pop | 0.95 | 0.4 (0.1–1.4) | 0.4 | 0.82 | 3.2 (2.0–5.1) | 0.0 |
| brms, DHARMa default | pop | 0.92 | 0.7 (0.2–2.4) | 0.3 | 0.81 | 3.7 (2.1–6.4) | 0.0 |
| brms | cond | 0.85 | 17.3 (13.5–22.0) | 0.3 | 0.58 | 91.3 (87.6–94.0) | 0.0 |
| glmer, DHARMa default | pop | 1.00 | 0.2 (0.0–1.1) | 1.2 | 1.01 | 0.0 (0.0–0.8) | 0.6 |
| glmer, conditional | cond | 0.93 | 7.8 (5.8–10.5) | 1.6 | 0.75 | 49.6 (45.2–54.0) | 0.0 |
| glmer, unconditional | pop | 0.99 | 0.0 (0.0–0.8) | 0.4 | 0.99 | 0.0 (0.0–0.8) | 0.4 |
| true parameters | true | 1.00 | 3.2 (2.0–5.1) | 4.2 | 1.00 | 3.4 (2.1–5.4) | 2.4 |

Mean p-value (pop reference): 10 groups INLA joint 0.61, plug-in 0.58, glmer 0.57, true 0.49; 50 groups INLA joint 0.42, inlabru 0.41, brms 0.38, plug-in 0.62, glmer 0.65, true 0.50. Share of p < 0.2 with 50 groups: INLA joint 23 %, brms 29 %, plug-in 6 %, glmer 4 %, true 18 %.

KS uniformity test, rejections in % (10 groups / 50 groups; the same for both reference values): INLA joint 0.6 / 3.8, PC prior 0.4 / 3.4, inlabru 0.6 / 4.2, brms 0.7 / 3.3, INLA plug-in 0.4 / 0.8, glmer conditional 0.4 / 0.2, glmer unconditional 0.2 / 0.0, true parameters 3.6 / 2.8.

Estimated random-effect SD (true 0.5), mean over data sets: 10 groups INLA 0.41 and PC prior 0.44 (1/√ of the posterior mean of the precision), glmer 0.46 (ML), brms 0.57 (posterior mean of the SD); 50 groups INLA 0.46, PC prior 0.47, glmer 0.49, brms 0.52. The summaries differ between packages (on one data set, INLA's 1/√ of the mean precision was 0.449 and its posterior median of the SD 0.469), so these values are not directly comparable.

brms convergence: max. R-hat over all parameters ≤ 1.04 (10 groups) and ≤ 1.07 (50 groups), above 1.01 in 87 % and 100 % of the fits; smallest effective sample size ratio (`neff_ratio()`) 0.27 and 0.15. With 50 groups, all brms fits had max. R-hat > 1.01 (up to 1.07), so the brms comparison rests on fits that are not fully converged by that criterion. The logs show Stan warnings, which were not recorded per fit.

### Explanation the evidence supports

1. **Main cause: the reference value of the recipe.** The recipe used fitted values that contain the fitted random effects. The random effects are fitted to the observed data, so observed values lie closer to them than simulated values do, and the test reports underdispersion. This is option 1 rejected in `663.md`; INLA plug-in and glmer show the same effect (6.8 % / 7.8 % with 10 groups, 42.8 % / 49.6 % with 50 groups). With the population-level reference that DHARMa uses for other mixed models, underdispersion flags drop from 15.2 % to 0.2 % (10 groups) and from 90.6 % to 3.0 % (50 groups).
2. **Posterior parameter uncertainty: second effect.** Joint posterior draws add parameter uncertainty to the simulations, so the simulated spread is larger than the observed one. With the population-level reference, the ratio falls from 1.02 (plug-in) to 0.95 with 10 groups, and from 1.04 to 0.82 with 50 groups of 4. With 10 groups, the test is conservative already with plug-in simulations and glmer (mean p 0.58 and 0.57 vs 0.49 for true parameters), and joint draws make it slightly more so (0.61). With 50 groups, the test is shifted towards underdispersion (ratio 0.82, mean p 0.42 vs 0.50 for true parameters): underdispersion flags stay at the level of the true-parameter run (3.0–3.8 % vs 3.4 %), but overdispersion flags disappear (0 % vs 2.4 %), so power against overdispersion is probably reduced (not simulated). brms gives similar ratios with both group sizes (0.92 and 0.81). So this is a property of posterior predictive simulations, not of INLA's approximation. The KS test is not affected in a problematic way: with 50 groups, joint draws reject at about the rate of the true-parameter run, while plug-in and glmer are conservative.
3. **Ruled out: the prior.** A PC prior instead of the INLA default changes the estimated random-effect SD slightly, but not the results (15.2 vs 15.2 % and 90.6 vs 92.0 % with "cond"; 0.2 vs 0.6 % and 3.0 vs 3.8 % with "pop"). brms with its own default priors gives similar results.
4. **Ruled out: the simulations** (Q1) and **the dispersion test with population-level reference** (glmer default 1.4 % and 0.6 % in total). With true parameters, the test rejects in 7.4 % (5.4–10.0) and 5.8 % (4.1–8.2) of the data sets. This is slightly above the expected 14 / 251 = 5.6 % (7.4 % is about 1.8 standard errors above it): `getP()` computes the two-sided p-value without a +1 correction (before PR #691), so with 250 simulations p < 0.05 means at most 6 simulations beyond the observed value in one tail.

## Q3: does this affect hand-made Bayesian residuals with createDHARMa()?

`?createDHARMa` recommends "the median posterior prediction as fittedPredictedResponse" for posterior predictive simulations; without `fittedPredictedResponse`, the mean of the simulations is used. For hierarchical models with conditional simulations, both are close to the conditional fitted values. Part `createDHARMa`: INLA joint draws as above, 300 data sets per setting, read in with `createDHARMa()` in DHARMa 0.6.0 (c0e84f7) and 0.5.1 (installed from the git tag v0.5.1). 0.5.1 centres the residuals at `fittedPredictedResponse` alone; 0.6.0 at its mean with the mean simulated value (#663).

| `fittedPredictedResponse` | Version | 10 × 20: ratio | under | over | mean p | 50 × 4: ratio | under | over | mean p |
|---|---|---|---|---|---|---|---|---|---|
| omitted (mean of the simulations) | 0.5.1 | 0.87 | 15.0 (11.4–19.5) | 0.0 | 0.39 | 0.60 | 89.3 (85.3–92.3) | 0.0 | 0.03 |
| omitted (mean of the simulations) | 0.6.0 | 0.87 | 16.3 (12.6–20.9) | 0.0 | 0.38 | 0.60 | 89.3 (85.3–92.3) | 0.0 | 0.03 |
| median posterior prediction | 0.5.1 | 0.86 | 16.0 (12.3–20.6) | 0.0 | 0.38 | 0.60 | 87.7 (83.5–90.9) | 0.0 | 0.03 |
| median posterior prediction | 0.6.0 | 0.86 | 16.7 (12.9–21.3) | 0.0 | 0.38 | 0.60 | 89.0 (85.0–92.1) | 0.0 | 0.03 |
| population level | 0.5.1 | 1.01 | 0.0 (0.0–1.3) | 0.3 | 0.71 | 1.00 | 0.0 (0.0–1.3) | 0.0 | 0.78 |
| population level | 0.6.0 | 0.95 | 0.3 (0.1–1.9) | 0.3 | 0.61 | 0.83 | 2.3 (1.1–4.7) | 0.0 | 0.42 |

- With the recommended median posterior prediction, or without `fittedPredictedResponse`, correct hierarchical models are flagged as underdispersed (15–17 % with 10 groups, 88–89 % with 50 groups of 4), in 0.5.1 and 0.6.0 alike. In this Poisson setting, the centring introduced in 0.6.0 does not change this; the problem is older than 0.6.0.
- With the population-level prediction, the ratio is about 1 in 0.5.1 (1.01 and 1.00), presumably because the bias towards overdispersion from centring at the population level (#663) and the parameter uncertainty offset each other (not tested separately); the test is very conservative (mean p 0.71 and 0.78, no flags with 50 groups). In 0.6.0, the ratio is further from 1 (0.95 and 0.83, mean p 0.61 and 0.42, 2.3 % underdispersion flags with 50 groups), presumably because the 0.6.0 centring (#663) removes the bias towards overdispersion that offset the parameter uncertainty in 0.5.1. Neither version is calibrated for posterior predictive simulations with many small groups; this belongs to #59.
- The example in the vignette "DHARMa for Bayesians" (JAGS model without random effects) is not affected, because there the median posterior prediction is the population-level prediction.

## Consequences

- For hierarchical models, `?createDHARMa` should recommend the population-level prediction (without random effects) instead of the median posterior prediction, and say that the default (mean of the simulations) gave spurious underdispersion flags for such models in this setting.
- The recipe for `inla()` must use the population-level prediction (fixed effects only) as `fittedPredictedResponse`, as `getFitted()` does for glmer, glmmTMB and brms; the same holds for future methods for inlabru objects. The `seed` argument of `inla.posterior.sample()` / `generate()` should be set for reproducible residuals.
- Joint posterior draws make the dispersion test conservative, and with many small groups they shift it towards underdispersion. Whether DHARMa should simulate Bayesian models with or without parameter uncertainty is issue #59.

Not covered: unconditional simulations (random effects re-simulated from the hyperparameters), other families (binomial, negative binomial), models with `inla.stack()` / projector matrices, spatial or temporal random effects, glmmTMB (expected to match glmer, not simulated), and `refit = TRUE` / `type = "partialRefit"`.
