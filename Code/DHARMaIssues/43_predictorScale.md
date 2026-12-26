# Issue 43: which predictions to plot and test residuals of mixed models against

Script: `43_predictorScale.R` (scenarios, seeds and versions in its header). Runs on 2026-12-17 with R 4.6.2, DHARMa 0.6.0 from this repository at c0e84f7, lme4 2.1-0, INLA 26.08.07; 200 data sets per scenario, 250 simulations each.

## Question

`fittedPredictedResponse` is the default x-axis of `plotResiduals()`, the default predictor of `testQuantiles()` (both use its ranks) and enters the reference of `testDispersion()`. #43 (2018) recommended predictions without random effects, with the argument that predictions with random effects produce artefacts when the residuals come from unconditional simulations. Since 0.5.0, simulations are conditional by default, and for Bayesian models users choose the value themselves in `createDHARMa()` (#341, `341_inlaSimulation.md`). Against which predictions are the residuals of correctly specified GLMMs free of spurious patterns, for ML and Bayesian fits, conditional and unconditional simulations, and with few data?

## Design

- Scenarios (slope 1, x ~ U(-1.5, 1.5)):
  - Poisson, random intercept SD 0.5: 10 groups × 20 and 50 groups × 4 (n = 200)
  - Poisson, random intercept and slope (SD 0.5 each): 20 groups × 10
  - binomial with 10 trials, random intercept SD 1: 50 groups × 4
  - few data: Poisson, random intercept SD 0.8, 5 groups × 6 (n = 30), intercept -0.5
- Fits: glmer with `simulateResiduals()` (ML, plug-in), and INLA with joint posterior draws (Bayes; unconditional draws re-simulate the random effects from the drawn variances).
- x-axes:
  - pop: population level, random effects set to 0; Bayes: posterior median over the draws (341_inlaSimulation.md used the posterior means of the fixed effects; the difference is small). For a monotone link this equals the median over the random-effect distribution.
  - margMedian (Bayes only): median of the posterior draws with re-simulated random effects.
  - margMean: mean over the random-effect distribution.
  - cond: conditional on the fitted random effects.
  - simMean: mean of the simulations, the `createDHARMa()` default.
- Measures: `testQuantiles()` (pattern of the residuals along the x-axis) and `testDispersion()` (default, two-sided), share of p < 0.05. In 0.6.0, `testDispersion()` centres at the average of `fittedPredictedResponse` and the mean of the observed and simulated values of each observation (#663), so the columns below give the value passed in, not the final centre. Tables are printed with `Rscript 43_predictorScale.R summary`.

## Results

pop, margMedian and margMean gave the same results within Monte Carlo error in every scenario and setting. For the ML fits their ranks were identical in all data sets, so `testQuantiles()` and `plotResiduals()` do not distinguish them; for the Bayesian fits the quantile-test p-values were identical in 51–89 % of the data sets (cause assumed: Monte Carlo noise in the draws). simMean behaved like pop with unconditional simulations and like cond with conditional ones. The tables therefore show pop and cond. Values are rejections in %; the 95 % CI half-width is about 3 percentage points at 5 %.

**testQuantiles():** pop / cond

| Simulations | Poisson 10 × 20 | Poisson 50 × 4 | random slope 20 × 10 | binomial 50 × 4 | few data 5 × 6 |
|---|---|---|---|---|---|
| ML conditional | 5.0 / 4.5 | 15.0 / 16.5 | 8.0 / 9.5 | 19.0 / 19.5 | 2.0 / 2.0 |
| ML unconditional | 2.5 / 65.0 | 3.0 / 78.0 | 5.0 / 96.5 | 4.5 / 100 | 2.0 / 12.0 |
| Bayes conditional | 5.0 / 4.0 | 31.0 / 33.5 | 17.0 / 18.5 | 49.5 / 50.0 | 3.0 / 3.0 |
| Bayes unconditional | 3.0 / 63.0 | 6.5 / 78.0 | 2.5 / 94.0 | 3.0 / 100 | 2.0 / 9.0 |

**testDispersion(), underdispersion flags:** pop / cond

| Simulations | Poisson 10 × 20 | Poisson 50 × 4 | random slope 20 × 10 | binomial 50 × 4 | few data 5 × 6 |
|---|---|---|---|---|---|
| ML conditional | 0.0 / 8.0 | 0.0 / 53.0 | 0.0 / 34.5 | 1.5 / 70.5 | 0.0 / 3.5 |
| ML unconditional | 0.0 / 27.0 | 0.0 / 88.5 | 0.0 / 82.0 | 0.0 / 100 | 0.0 / 2.5 |
| Bayes conditional | 0.0 / 14.0 | 3.0 / 88.0 | 0.0 / 59.5 | 12.5 / 99.0 | 0.0 / 3.0 |
| Bayes unconditional | 0.0 / 10.0 | 0.0 / 63.0 | 0.0 / 61.5 | 0.0 / 100 | 0.5 / 1.5 |

Overdispersion flags were at most 2.5 % in all variants. With the pop reference, the test is conservative for unconditional simulations (mean p 0.51–0.77). Bayesian draws show the parameter-uncertainty effect of #341: dispersion ratio with conditional draws 0.83 (Poisson 50 × 4) and 0.88 (binomial 50 × 4, 12.5 % underdispersion flags); with unconditional draws 0.80 (Poisson 10 × 20) and 0.84 (random slope), without flags. With few data the Bayesian conditional ratio is 1.12 (2.5 % overdispersion flags); this direction is not explained.

**Spread along the predicted value** (part `spread`; Poisson 50 × 4, glmer, 60 data sets). Share of residuals outside 0.25–0.75 per third of the predicted values; 0.5 is expected:

| Simulations | lowest third | middle third | highest third | KS test rejections |
|---|---|---|---|---|
| conditional | 0.48 | 0.48 | 0.42 | 0 % |
| unconditional | 0.49 | 0.51 | 0.50 | 0 % |

## Interpretation

1. **x-axis: pop (= marginal median).** It was never worse than any other choice beyond Monte Carlo error. margMean and margMedian give the same results, also with random slopes and with few data. The marginal median that includes parameter uncertainty did not differ from the posterior median of the population-level prediction, also with few data (n = 30; posterior skewness not measured). A distinction between median and mean is not needed for the x-axis.
2. **cond: never for the dispersion test** (underdispersion flags up to 100 %). For `testQuantiles()` (and hence presumably the plots, which were not drawn) it adds strong artefacts with unconditional simulations, which confirms #43 (63–100 % rejections; 9–12 % with few data, presumably because the fitted random effects are strongly shrunk there, not measured). With conditional simulations it adds no artefact in `testQuantiles()` beyond pop, but it has no advantage either.
3. **simMean** (`createDHARMa()` without `fittedPredictedResponse`) is suitable only for unconditional simulations; for conditional simulations it acts like cond.
4. **Known pattern, here independent of the x-axis: with conditional simulations, `testQuantiles()` flags correct models with few observations per group.** This is already described in #185 (`185.R`, sections 2, 3 and 8) and in `?simulateResiduals` ("With conditional simulations and few observations per RE level, residuals of correct models concentrate around 0.5"). New here: it appears whatever the x-axis, and it is stronger for Bayesian conditional draws. Rates with 4 observations per group (n = 200): 15–19 % (ML) and 31–50 % (Bayes); with random slopes and 10 per group: 8 % (ML) and 17 % (Bayes); with 20 per group (10 × 20) and with very few data (5 × 6, possibly too little power, not tested): 2–5 %. Unconditional simulations with any x-axis except cond stayed at 2–6.5 % in all scenarios. In the ML Poisson 50 × 4 case (60 data sets), the KS test did not reject, and the residuals in the highest third of the predicted values tended to be more concentrated around 0.5 than in the other thirds (spread table; no standard errors; not checked for other scenarios). This fits the explanation given in 663.md for the dispersion test, that conditional simulations do not account for the random effects being fitted to the same data; for Bayesian draws, parameter uncertainty adds to it (for Poisson, its variance grows with μ² against the Poisson variance μ). Both are hypotheses, not tested here.

## Consequences (proposals, not implemented)

- Help: a table of which x-axis gives residuals without spurious patterns, by type of simulation. Unconditional: pop (= marginal median) or margMean, not cond. Conditional: pop, but with few observations per group the quantile test can flag correct models whatever the x-axis (#185). Dispersion test: pass pop as `fittedPredictedResponse`; with Bayesian conditional draws some underdispersion bias remains (see 341_inlaSimulation.md).
- `?createDHARMa`: as in 341_inlaSimulation.md (Q3); in addition, the default (mean of the simulations) suits unconditional simulations only.
- Place: the shared help tables from #672 and the vignette section "Conditional vs. unconditional simulations" (which does not yet say what to plot against; its advice on dispersion tests should be checked against these results: unconditional simulations with pop gave no false flags but were conservative).
- Finding 4 adds to #185; no new issue.

Not covered: other families, correlated random slopes, crossed or nested random effects, `refit = TRUE`, sample sizes between the tested ones.
