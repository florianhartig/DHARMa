# Issue 663: calibration and power of the default dispersion test of 0.6.0 (squared standard error of the predictions), compared with earlier versions on the same data
# Rscript 663_standardError.R <library with DHARMa> <label> <data sets per setting> <workers>; writes 663_standardError_<label>.csv. Seeds 1 to <data sets> in each setting
# Libraries: this version, master before the change (e77954b) and 0.5.1 (CRAN). R 4.6.2, glmmTMB 1.1.15.2, lme4 2.1.0, spaMM 4.7.17, mgcv 1.9.4, GLMMadaptive 0.9.9
# Columns of the settings: response family, groups (0: no random effects), observations per group, intercept, SD of the random effect (link scale), dispersion parameter,
# model (package and formula), SD of additional noise per observation (link scale) for overdispersed data, or -1 for underdispersed data
a = commandArgs(TRUE); lib = normalizePath(a[1]); nData = as.integer(a[3]); workers = as.integer(a[4]); Sys.setenv(OMP_NUM_THREADS = "1")
settings = read.table(header = TRUE, text = "
name                   fam     G    m  b0  sd  par  model     noise
GLM_n20                pois    0    20  1  0   0    glm       0
GLM_n60_9predictors    pois    0    60  1  0   0    glm9      0
GLM_n60_9predictors    pois    0    60  1  0   0    glm9      0.3
GLMgamma_inverse       gammai  0   100  1  0   2    glmi      0
GLMbin_n100_16pred     bin5    0   100  0  0   0    glm16     0
LM_n30_9predictors     gauss   0    30  1  0   0    lm9       0
LM_weights             gaussw  0   100  1  0   0    lmw       0
GAM_smooths            pois    0   200  1  0   0    gam       0
GAM_smooths            pois    0   200  1  0   0    gam       0.2
GAM_randomEffect       pois    100  4   1  0.7 0    gamRE     0
GAM_randomEffect       pois    100  4   1  0.7 0    gamRE     0.2
spaMM                  pois    100  4   1  0.7 0    spaMM     0
spaMM                  pois    100  4   1  0.7 0    spaMM     0.2
GLMMadaptive           pois    100  4   1  0.7 0    MixMod    0
GLMMadaptive           pois    100  4   1  0.7 0    MixMod    0.2
lme4                   pois    100  4   1  0.7 0    lme4      0
lme4                   pois    100  4   1  0.7 0    lme4      0.2
pois_5x10              pois    5    10  1  0.7 0    tmb       0
pois_10x50             pois    10   50  1  0.7 0    tmb       0
pois_100x3             pois    100  3   1  0.7 0    tmb       0
pois_100x3             pois    100  3   1  0.7 0    tmb       0.3
pois_100x3             pois    100  3   1  0.7 0    tmb      -1
pois_1000x3            pois    1000 3   1  0.7 0    tmb       0
pois_olre              pois    200  1   1  0.7 0    tmb       0
pois_noVariance        pois    30   4   1  0   0    tmb       0
pois_crossed           pois    100  5   1  0.7 0    crossed   0
pois_crossed           pois    100  5   1  0.7 0    crossed   0.2
pois_slopes            pois    100  5   1  0.7 0    slopes    0
pois_slopes            pois    100  5   1  0.7 0    slopes    0.2
pois_rare_300x2        pois    300  2  -3  0.7 0    tmb       0
pois_rare_1000x2       pois    1000 2  -3  0.7 0    tmb       0
pois_rare_300x5        pois    300  5  -3  0.7 0    tmb       0
pois_rare_300x5        pois    300  5  -3  0.7 0    tmb       0.8
pois_low_1000x2        pois    1000 2  -1.6 0.7 0   tmb       0
bin1_100x10            bin1    100  10  0  0.7 0    tmb       0
bin2_1000x2            bin2    1000 2   0  0.7 0    tmb       0
bin2_rare_300x2        bin2    300  2  -3  0.7 0    tmb       0
bin2_rare_1000x2       bin2    1000 2  -3  0.7 0    tmb       0
bin10_200x3            bin10   200  3   0  0.7 0    tmb       0
bin10_200x3            bin10   200  3   0  0.7 0    tmb       0.3
bin10_200x3            bin10   200  3   0  0.7 0    tmb      -1
betabin_200x4          bbin5   200  4   0  0.7 3    tmb       0
gauss_100x3            gauss   100  3   1  0.7 0    tmb       0
beta_200x4             beta    200  4   0  0.7 6    tmb       0
nbinom1_200x4          nb1     200  4   1  0.7 2    tmb       0
nbinom1_200x4          nb1     200  4   1  0.7 2    tmb       0.6
nbinom2_300x3          nb2     300  3   1  0.7 2    tmb       0
nbinom2_300x3          nb2     300  3   1  0.7 2    tmb       0.8
nbinom2_1000x3         nb2     1000 3   1  0.7 2    tmb       0
nbinom2_1000x3         nb2     1000 3   1  0.7 2    tmb       0.6
nbinom2_3000x5         nb2     3000 5   1  0.7 2    tmb       0
nbinom2_strong_300x3   nb2     300  3   1  0.7 0.3  tmb       0
nbinom2_dispformula    nb2     100  5   1  0.7 1    tmbdisp   0
Gamma_300x3            gamma   300  3   1  0.7 2    tmb       0
Gamma_300x3            gamma   300  3   1  0.7 2    tmb       0.8
Gamma_1000x3           gamma   1000 3   1  0.7 2    tmb       0
Gamma_strong_500x3     gamma   500  3   1  0.7 0.5  tmb       0
Gamma_lme4_200x5       gamma   200  5   1  0.7 2    lme4      0
lognormal_200x3        lnorm   200  3   1  0.7 2    tmb       0
tweedie_150x4          tweedie 150  4   1  0.7 2    tmb       0
ziPois_100x5           zip     100  5   1  0.7 0    tmbzi     0
ziPois_100x5           zip     100  5   1  0.7 0    tmbzi     0.4
ziRE_200x5             zire    200  5   1  0.7 0    tmbziRE   0
ziRE_500x4             zire    500  4   1  0.7 0    tmbziRE   0
ziPois_ziformula_200x5 zipx    200  5   1  0.7 0    tmbzix    0
truncPois_100x5        tpois   100  5   1  0.7 0    tmb       0
truncPois_low_200x5    tpois   200  5   0  0.7 0    tmb       0
grouped_pois_20x20     pois    20   20  1  0.7 0    grouped   0
grouped_bin1_20x40     bin1    20   40  0  0.7 0    grouped   0
grouped_bin1_20x40     bin1    20   40  0  0.7 0    grouped   0.7
")

run = function(i, s, lib) tryCatch({
  suppressMessages({library(DHARMa, lib.loc = lib); library(glmmTMB)}); quiet = function(e) suppressMessages(suppressWarnings(e))
  set.seed(i); glmm = s$G > 0; n = max(s$G, 1) * s$m; g = rep(seq_len(max(s$G, 1)), s$m); x = runif(n, -1, 1)
  K = if(grepl("^b?bin", s$fam)) as.integer(sub("^b?bin", "", s$fam)) else 1L
  d = data.frame(x, g = factor(g), h = factor(sample(20, n, TRUE)), z = factor(rep_len(seq_len(n / 10), n)), w = sample(5, n, TRUE), matrix(rnorm(n * 15), n, dimnames = list(NULL, paste0("p", 1:15))))
  eta = s$b0 + x + rnorm(max(s$G, 1), sd = s$sd)[g]
  if(s$model == "crossed") eta = eta + rnorm(20, sd = 0.5)[d$h]
  if(s$model == "slopes") eta = eta + rnorm(s$G, sd = 0.5)[g] * x
  if(s$noise > 0) eta = eta + if(s$model == "grouped") rnorm(n, sd = s$noise)[d$z] else rnorm(n, sd = s$noise) # grouped: noise shared within the groups of the residuals
  mu = exp(eta); p = plogis(eta); u = if(s$noise < 0) runif(n, 0.15, 0.85) else runif(n); par = s$par
  sdlog = sqrt(log(1 + par^2 / mu^2))
  d$y = switch(sub("[0-9]+$", "", s$fam), pois = qpois(u, mu), tpois = qpois(dpois(0, mu) + u * (1 - dpois(0, mu)), mu), bin = qbinom(u, K, p), bbin = rbinom(n, K, rbeta(n, p * par, (1 - p) * par)), gauss = rnorm(n, eta),
    gaussw = rnorm(n, eta, 1 / sqrt(d$w)), beta = pmin(pmax(rbeta(n, p * par, (1 - p) * par), 1e-4), 1 - 1e-4), nb = rnbinom(n, mu = mu, size = if(s$fam == "nb1") mu / par else if(s$model == "tmbdisp") exp(par * (1 + x)) else par),
    gamma = rgamma(n, par, par / mu), gammai = rgamma(n, par, par * (1 + 0.3 * x)), lnorm = rlnorm(n, log(mu) - sdlog^2 / 2, sdlog), tweedie = rgamma(n, rpois(n, sqrt(mu) / (par * 0.5)), 1 / (par * 0.5 * sqrt(mu))),
    zip = rpois(n, mu) * rbinom(n, 1, 0.7), zipx = rpois(n, mu) * rbinom(n, 1, plogis(1 - d$p1)), zire = rpois(n, mu) * rbinom(n, 1, plogis(1 + rnorm(s$G)[g])))
  d$f = K - d$y; response = if(K > 1) "cbind(y, f)" else "y"; form = function(terms) as.formula(paste(response, "~", terms), environment())
  family = switch(sub("[0-9]+$", "", s$fam), bin = binomial(), bbin = glmmTMB::betabinomial(), gauss = gaussian(), beta = glmmTMB::beta_family(), nb = if(s$fam == "nb1") glmmTMB::nbinom1() else glmmTMB::nbinom2(), gamma = Gamma("log"),
    lnorm = glmmTMB::lognormal(), tweedie = glmmTMB::tweedie(), tpois = glmmTMB::truncated_poisson(), poisson())
  tmb = function(terms, ...) glmmTMB(form(terms), data = d, family = family, ...)
  m = quiet(switch(s$model, glm = glm(y ~ x, family, d), glm9 = glm(form(paste(c("x", paste0("p", 1:8)), collapse = "+")), family, d), glmi = glm(y ~ x + z, Gamma(), d), glm16 = glm(form(paste(c("x", paste0("p", 1:15)), collapse = "+")), family, d),
    lm9 = lm(form(paste(c("x", paste0("p", 1:8)), collapse = "+")), d), lmw = lm(y ~ x, d, weights = w), gam = mgcv::gam(y ~ s(x) + s(p1) + s(p2), family, d, method = "REML"), gamRE = mgcv::gam(y ~ x + s(g, bs = "re"), family, d, method = "REML"),
    spaMM = spaMM::fitme(y ~ x + (1 | g), data = d, family = poisson()), MixMod = GLMMadaptive::mixed_model(y ~ x, ~ 1 | g, d, poisson()), lme4 = lme4::glmer(y ~ x + (1 | g), d, family),
    crossed = tmb("x + (1 | g) + (1 | h)"), slopes = tmb("x + (x | g)"), tmbdisp = tmb("x + (1 | g)", dispformula = ~x), tmbzi = tmb("x + (1 | g)", ziformula = ~1), tmbzix = tmb("x + (1 | g)", ziformula = ~p1), tmbziRE = tmb("x + (1 | g)", ziformula = ~(1 | g)), tmb("x + (1 | g)")))
  r = quiet(simulateResiduals(m)); if(s$model == "grouped") r = quiet(recalculateResiduals(r, group = d$z))
  t = quiet(testDispersion(r, plot = FALSE)); c(unname(t$statistic), t$p.value)
}, error = function(e) conditionMessage(e))

cl = parallel::makePSOCKcluster(workers); jobs = expand.grid(i = seq_len(nData), j = seq_len(nrow(settings))); set.seed(1); jobs = jobs[sample(nrow(jobs)), ]; start = Sys.time()
res = parallel::clusterApplyLB(cl, seq_len(nrow(jobs)), function(k, run, jobs, settings, lib) run(jobs$i[k], settings[jobs$j[k], ], lib), run, jobs, settings, lib); parallel::stopCluster(cl); print(Sys.time() - start)
ok = vapply(res, is.numeric, TRUE); if(any(!ok)) print(table(substr(unlist(res[!ok]), 1, 80), settings$name[jobs$j[!ok]]))
out = do.call(rbind, lapply(seq_len(nrow(settings)), function(j){ z = do.call(rbind, res[ok & jobs$j == j]); if(is.null(z)) return(NULL); p = z[, 2]; r = z[, 1]
  data.frame(settings[j, c("name", "noise")], fits = sum(!is.na(p)), missing = sum(is.na(p)), ratio = round(median(r, na.rm = TRUE), 2), over = round(100 * mean(p <= 0.05 & r > 1, na.rm = TRUE), 1), under = round(100 * mean(p <= 0.05 & r < 1, na.rm = TRUE), 1)) }))
write.csv(out, paste0("663_standardError_", a[2], ".csv"), row.names = FALSE); print(out, row.names = FALSE)
for(p in c("DHARMa", "glmmTMB", "lme4", "spaMM", "mgcv", "GLMMadaptive")) cat(p, as.character(packageVersion(p, lib.loc = if(p == "DHARMa") lib)), "")
