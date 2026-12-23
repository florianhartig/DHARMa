# Issue 341: how a response simulation for INLA / inlabru could be implemented

Script: `341_inlaImplementation.R` (seeds and versions in its header; output in `341_inlaImplementation.log`, not committed). Run on 2026-12-17 with R 4.6.2, INLA 26.08.07 (compact mode), inlabru 2.15.0. Related: inlabru-org/inlabru#319; correctness of the simulations and the choice of fitted values: `341_inlaSimulation.md`.

## Question

In #341, the INLA maintainers asked which likelihoods, with which parametrisations, a response simulation should cover first. Is it a set of single functions per likelihood, or does it need machinery per model class? Two parts: (A) the observation noise per likelihood; (B) choosing per latent component whether to keep its posterior draw (conditional) or re-draw it from its prior given the drawn hyperparameters (unconditional).

## A) Observation noise

Generic, from INLA's model table (`inla.models()$likelihood`, 114 likelihoods, 38 marked discrete, 12 survival) and the fit:

- the links per family (`$link`, first entry after `"default"` is the default link) and their inverse functions (`inla.link.inv<link>`);
- the hyperparameters with names and `to.theta` / `from.theta`; `inla.posterior.sample()` returns them on the user scale, likelihood hyperparameters first;
- E, Ntrials and scale are arguments of `inla()`; inlabru keeps them per observation model in `response_data` (`BRU_E`, `BRU_Ntrials`, `BRU_scale`) of the `bru_obs` object (reached via `as_bru_obs_list()`).

Not found in INLA (namespace searched): a random-number or quantile function per likelihood; the parametrisations are only in the documentation (`inla.doc()`). The family-specific part is therefore one line per family with an R random-number function in INLA's parametrisation (n = number of observations; mean `E * mu` or `Ntrials * mu`):

| INLA family | default link | simulation (mu = inverse link of the predictor) | hyperparameter |
|---|---|---|---|
| poisson | log | `rpois(n, E * mu)` | – |
| binomial | logit | `rbinom(n, Ntrials, mu)` | – |
| nbinomial (default variant 0) | log | `rnbinom(n, mu = E * mu, size = size)` | size (1/overdispersion) |
| gaussian | identity | `rnorm(n, mu, 1 / sqrt(prec * scale))` | precision (precision offset at its fixed default) |
| zeroinflatedpoisson1 | log | `rpois(n, E * mu) * rbinom(n, 1, 1 - p0)` | zero probability p0 |
| gamma | log | `rgamma(n, shape = phi * scale, rate = phi * scale / mu)` | precision phi |
| beta | logit | `rbeta(n, mu * phi * scale, (1 - mu) * phi * scale)` | precision phi |

Check: the lines agree with INLA's likelihood documentation (gamma, beta, gaussian, nbinomial, zeroinflated; poisson and binomial are standard). In addition, part A of the script simulates data with these lines (n = 2000, E, Ntrials or scale varying between observations, 5 seeds per family) and fits INLA. Intercept, slope and hyperparameter were recovered without visible bias (means over 5 seeds, e.g. nbinomial size 1.96 for 2, Gaussian precision 3.96 for 4, zero probability 0.31 for 0.3, Gamma precision 3.00 for 3, beta precision 9.74 for 10). The true values were inside the 95 % credible intervals in 88 of 95 cases; this is slightly below 95 %, with the misses spread over the families (documentation check by reading the PDFs; not part of the script). The posterior predictive mean and variance matched the data (seed 1; e.g. nbinomial variance 5.87 vs 5.77, Gamma 1.26 vs 1.29). This check detects gross errors: a wrong use of scale shifts the hyperparameter, and a wrong use of E or Ntrials shifts the intercept. Subtle errors would need more replicates. The PIT check (KS p 0.54–0.97) uses the same lines and is therefore not independent.

Limits:

- Families with several likelihood hyperparameters, or with fixed ones before free ones, need the positions of the free hyperparameters (fixed ones are not returned by `inla.posterior.sample()`); the prototype takes the first ones.
- Survival likelihoods (censoring) and models with several likelihoods (`inla.stack()`, several `bru_obs`) need extra information about which observation belongs to which likelihood and how it was censored.
- Non-default links are generic via `inla.link.inv<link>`, but links with their own parameters (e.g. `quantile`, `sslogit`) are not.

## B) Conditioning per latent component

INLA stores, for each hyperparameter configuration of the integration grid (`fit$misc$configs$config`), the prior precision matrix of the latent field (`Qprior`, upper triangle, without the predictor), and the observation matrix `A` (predictor = `A %*% latent`; `fit$misc$configs`). `inla.posterior.sample()` takes the hyperparameters of each draw from these configurations (largest L1 distance on INLA's internal scale between a draw's hyperparameters and its configuration: 4e-16). This gives one mechanism for all `f()` models:

1. for each draw, find its configuration from the drawn hyperparameters;
2. for each component to be re-drawn, sample from N(0, Qprior block of that component);
3. rebuild the predictor with `A`.

Check (part B of the script, 500 draws each):

- Rebuilding the predictor with `A` without re-drawing reproduced INLA's `Predictor` exactly (maximum difference 0).
- iid (10 groups) and ar1 (30 time points): standardised re-drawn values had SD 1.02 and 1.00 (expected 1); the lag-1 autocorrelation of the re-drawn ar1 fields was 0.38, against 0.40 for the same estimator on AR(1) series with the drawn ρ (mean ρ 0.425; the estimator is biased low for 30 points).
- besag (line graph of 25 areas) and rw2 (20 points): standardised neighbour differences and second differences had SD 1.00 (expected 1), and the sum-to-zero constraints held.

What is not generic:

- Intrinsic models (besag, rw1, rw2, and the structured part of bym2) have an improper prior. INLA stores their `Qprior` with 1e-4 added to the diagonal, so the null space has eigenvalue 1e-4 (one for besag, two for rw2), and the default constraint is only sum-to-zero. An unconditional draw is therefore only defined for the proper part; the prototype keeps the posterior draw on the null space (e.g. the linear trend of an rw2). The rank deficiency is not in INLA's model table (`inla.models()$latent$<model>$constr` only says that a constraint is used), so the prototype finds it from the eigenvalues, with a fixed threshold of 1e-3. This fails when the precision is so small that proper eigenvalues fall below it, and needs a better rule.
- The dense eigen decomposition of the prototype is only fine for small components; large spatial components (spde, besag on many areas) would need sparse sampling, e.g. `inla.qsample()` with constraints.
- bym2 is an augmented component (`inla.models()$latent$bym2`: augmented, factor 2; combined and structured part according to its documentation), so re-drawing it needs to know that structure. bym2 and spde were not fitted here.
- With `inla.stack()` the observations are not the first rows of the predictor, so the mapping from observations to rows is needed (inlabru knows it).

So the mechanism is generic for proper models; intrinsic and augmented models need extra information per model type, which INLA or inlabru would know better than a downstream package.

## Consequences (proposals)

- A response simulation in inlabru would be the table above, with inverse link, hyperparameters and E / Ntrials / scale taken from the fit; it covers the families of #341 and inlabru-org/inlabru#319, plus gamma.
- Conditioning per component could use the stored `Qprior` and `A`; the user would choose the components to re-draw (default: none, i.e. conditional on all latent components, as tested in `341_inlaSimulation.md`). Intrinsic models need a rule for their null space.
- DHARMa would then need only a thin method that calls this and sets the population-level fitted values.

## DHARMa support: design decision (2026-12-18)

Question: should DHARMa support INLA and inlabru fits directly now, before inlabru offers a response simulation (inlabru-org/inlabru#319), or only document the `createDHARMa()` recipe? Three independent design proposals were collected; all three recommended direct but narrow support. The decisive argument: with documentation only, users still have to choose the fitted values themselves, and the obvious choice (INLA's fitted values, conditional on the random effects) flags correct models as underdispersed (`341_inlaSimulation.md`).

Decision:

- `simulateResiduals()` works on `inla` objects; `bru` objects inherit these methods (class `c("bru", "iinla", "inla")`). One internal helper (`getInlaInfo()`) reads family, link, response, E / Ntrials / scale and the observed rows, and stops for everything not supported: missing `config = TRUE`, several likelihoods, likelihoods outside the table, nbinomial variants other than 0, links with parameters, weights, E / Ntrials / scale for families that do not use them, non-additive inlabru predictors, and fixed likelihood hyperparameters (found by name, not by position).
- Simulations: joint posterior draws, conditional on all latent effects; `simulateREs = "unconditional"` stops (the re-drawing above is not yet generic for intrinsic, augmented and large spatial models). The seed of `inla.posterior.sample()` is drawn from DHARMa's random stream, so `simulateResiduals(seed = )` is reproducible.
- Observed rows: rows with a non-NA response, of `APredictor` (with `inla.stack()` or inlabru) or `Predictor`. As a safety net, the predictor of the first draw is rebuilt from its latent field with INLA's `A` / `pA` matrices and offsets; if it does not match, DHARMa stops.
- Fitted values: population level, built with the same `A` / `pA`: fixed effects at their posterior means, zero-mean random effects (iid, ar1, ar, ou, besag, besagproper, bym2, SPDE) set to 0, rw1 / rw2 smooths at their posterior means (as smooth terms of gam models); other latent models stop.
- Not now: unconditional simulations, refit (`refit = TRUE`, `simulateLRT()`), Pearson residuals, several likelihoods, survival likelihoods. INLA (not on CRAN) and inlabru are in Suggests, with `Additional_repositories`; the tests are skipped on CRAN and without INLA.
- Once inlabru offers a response simulation, `getSimulations()` can call it for `bru` objects; fitted values, checks and tests stay.

## DHARMa support: calibration (2026-12-18)

Script `341_inlaSupport.R` (log not committed): `simulateResiduals()` on correctly specified GLMMs (random intercept, 20 groups of 10, n = 200; E, Ntrials or scale varying between observations), 100 data sets per likelihood; share of p < 0.05 (two-sided dispersion test):

| likelihood | uniformity | dispersion | mean dispersion ratio | quantiles | outliers |
|---|---|---|---|---|---|
| poisson (inla) | 0.00 | 0.01 | 0.93 | 0.08 | 0.00 |
| poisson (bru) | 0.00 | 0.01 | 0.93 | 0.08 | 0.00 |
| binomial | 0.02 | 0.06 | 0.96 | 0.05 | 0.00 |
| nbinomial | 0.00 | 0.00 | 0.99 | 0.01 | 0.00 |
| gaussian | 0.00 | 0.00 | 0.94 | 0.03 | 0.00 |
| zeroinflatedpoisson1 | 0.00 | 0.00 | 0.97 | 0.03 | 0.00 |
| gamma | 0.00 | 0.01 | 0.92 | 0.00 | 0.00 |
| beta | 0.00 | 0.00 | 0.94 | 0.03 | 0.00 |

No false alarms beyond the 5 % level within Monte Carlo error (100 data sets: about ±4 percentage points), and inla and bru gave identical rates. As expected for posterior predictive simulations (#59), the tests are conservative (dispersion ratio 0.92–0.99, uniformity rarely rejected). Power: negative binomial data (size 2) fitted as Poisson were flagged by the dispersion test in 99 %, the uniformity test in 78 %, the quantile test in 65 % and the outlier test in 84 % of 100 data sets (dispersion ratio 2.34).
