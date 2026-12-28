# Residuals of brms models with censored responses, cens() (#687)
# Run from the repository root: Rscript Code/DHARMaIssues/687.R [number of data sets per case] [number of R processes] [seed offset]
# Results in 687.md: 200 data sets per case with seed offset 0 (table) and 5000000 (repeat)
# Needs brms with a working Stan compiler. Parallel R processes (default 4) with 1 chain each. Results and conclusions: 687.md
#
# Compares ways of treating the censored observations, for correct models and for one Poisson
# model fitted to overdispersed data (power). posterior_predict() returns uncensored simulations.
# brms likelihoods: right P(Y > y), left P(Y <= y), interval P(y < Y <= y2).
#   raw:    observations as they are (DHARMa without this change)
#   cut:    simulations of the censored observations that fall in the censoring region are set to the bound
#   impute: censored observations are replaced by simulations from their censoring region, imputeCensored()
#   uncensored: the same data without censoring, for comparison

args = as.integer(commandArgs(TRUE))
reps = c(args[1], 200)[1 + is.na(args[1])]
cores = c(args[2], 4)[1 + is.na(args[2])]
seedOffset = c(args[3], 0)[1 + is.na(args[3])]
n = 200
nSim = 250
cases = expand.grid(type = c("right", "left", "interval"), family = c("gaussian", "poisson"), stringsAsFactors = FALSE)
cases$data = "correct"
cases = rbind(cases, data.frame(type = "right", family = "poisson", data = "overdispersed"))

oneCase = function(case, cases, reps, n, nSim, seedOffset) {
  pkgload::load_all("DHARMa", quiet = TRUE)
  suppressPackageStartupMessages(library(brms))
  grDevices::pdf(NULL)
  type = cases$type[case]
  gauss = cases$family[case] == "gaussian"

  createCensored = function(seed) {
    set.seed(seed)
    d = data.frame(x = runif(n, -1, 1), g = rep(1:20, length.out = n))
    re = rnorm(20, sd = 0.5)[d$g]
    y = if (gauss) rnorm(n, d$x + re) else rnbinom(n, mu = exp(1 + d$x + re), size = if (cases$data[case] == "correct") Inf else 2)
    d$y = y; d$yTrue = y; d$y2 = y; d$c = "none"
    if (type == "right") { # random censoring times, unknown for the uncensored observations
      limit = if (gauss) rnorm(n, 0.7) else rpois(n, 4)
      d$c = ifelse(y > limit, "right", "none"); d$y = pmin(y, limit)
    }
    if (type == "left") { # fixed detection limit
      limit = if (gauss) -0.5 else 1
      d$c = ifelse(y <= limit, "left", "none"); d$y = pmax(y, limit)
    }
    if (type == "interval") {
      width = if (gauss) 1 else 3
      d$c = "interval"; d$y2 = ceiling(y / width) * width; d$y = d$y2 - width
      if (!gauss) { d$c = ifelse(d$y < 0, "left", "interval"); d$y = pmax(d$y, 0) } # brms needs bounds >= 0: count 0 is P(Y <= 0)
    }
    d
  }

  inRegion = function(sim, s) {
    y = as.vector(s$Y); cens = as.vector(s$cens)
    (cens == 1 & sim > y) | (cens == -1 & sim <= y) | (cens == 2 & sim > y & sim <= as.vector(s$rcens))
  }

  grouping = rep(1:(n / 5), each = 5)
  tests = function(sim, obs, fitted) {
    r = suppressMessages(createDHARMa(sim, obs, fitted, seed = FALSE))
    grouped = suppressMessages(createDHARMa(rowsum(sim, grouping), drop(rowsum(obs, grouping)), seed = FALSE))
    c(uniformity = testUniformity(r, plot = FALSE)$p.value,
      dispersion = testDispersion(r, plot = FALSE)$p.value,
      outliers = testOutliers(r, plot = FALSE)$p.value,
      zeros = if (gauss) NA else testZeroInflation(r, plot = FALSE)$p.value,
      groupSums = testUniformity(grouped, plot = FALSE)$p.value)
  }

  fit = function(formula) brm(formula, data = createCensored(1), family = if (gauss) gaussian() else poisson(),
                              chains = 1, iter = 1500, warmup = 500, refresh = 0, seed = 1)
  base = fit(y | cens(c, y2) ~ x + (1 | g))
  base0 = fit(y ~ x + (1 | g))

  out = lapply(seq_len(reps), function(i) {
    d = createCensored(seedOffset + 1000 * case + i)
    m = suppressWarnings(suppressMessages(update(base, newdata = d, refresh = 0, seed = i, recompile = FALSE)))
    s = suppressMessages(standata(m))
    predict = function(draws) t(suppressWarnings(posterior_predict(m, draw_ids = draws)))
    sim = predict(sample(ndraws(m), nSim))
    fitted = getFittedResponse(m)
    obs = as.vector(s$Y)
    region = inRegion(sim, s)
    cut = sim
    cut[region] = matrix(obs, n, nSim)[region]
    imputed = suppressMessages(imputeCensored(m, obs))
    d$y = d$yTrue
    m0 = suppressWarnings(suppressMessages(update(base0, newdata = d, refresh = 0, seed = i, recompile = FALSE)))
    sim0 = t(posterior_predict(m0, draw_ids = sample(ndraws(m0), nSim)))
    rbind(raw = tests(sim, obs, fitted), cut = tests(cut, obs, fitted), impute = tests(sim, imputed, fitted),
          uncensored = tests(sim0, d$yTrue, getFittedResponse(m0)))
  })
  out = simplify2array(out)
  data.frame(cases[case, ], censored = round(mean(createCensored(1)$c != "none"), 2), treatment = dimnames(out)[[1]], round(apply(out < 0.05, 1:2, mean), 3), row.names = NULL)
}

cl = parallel::makeCluster(cores)
res = parallel::parLapplyLB(cl, seq_len(nrow(cases)), oneCase, cases, reps, n, nSim, seedOffset)
parallel::stopCluster(cl)

cat("Share of p < 0.05 of", reps, "data sets per case\n")
options(width = 150)
print(do.call(rbind, res), row.names = FALSE)
print(sapply(c("brms", "rstan"), function(p) as.character(packageVersion(p))))
