# DHARMa support for mmrm: checks behind the statements in README.md
# Run from the repository root: source("Code/DHARMaPackageSupport/mmrm/checks.R")
# Each section ends with stopifnot() for the statements in the README.

source("Code/DHARMaPackageSupport/supportChecks.R")
library(mmrm)
set.seed(123)

# 60 subjects, 4 visits, missing visits and covariates, rows in random order
dat = expand.grid(visit = factor(1:4), id = factor(1:60))
dat$time = as.numeric(dat$visit)
dat$trt = factor(ifelse(as.integer(dat$id) %% 2, "A", "B"))
dat$base = rep(rnorm(60), each = 4)
dat$w = runif(240, 0.5, 2)
dat$y = 10 + dat$base + 0.3 * dat$time + rep(rnorm(60), each = 4) + rnorm(240)
dat$pos = exp(dat$y / 5)
dat$y[dat$time > 1 & runif(240) < 0.15] = NA
dat$base[c(5, 17)] = NA
dat = dat[sample(240), ]

# TRUE if the covariance agrees with the normalized residuals of mmrm, the simulations with mean and covariance
# (sampling error of the covariance about 0.04), and the refit to the observed response with the fit
agrees <- function(m, nsim = 10000){
  V = getResponseCovariance(m)
  s = getSimulations(m, nsim)
  z = (rowMeans(s) - fitted(m)) / sqrt(diag(V) / nsim)
  isTRUE(all.equal(forwardsolve(t(chol(V)), residuals(m)), residuals(m, type = "normalized"), check.attributes = FALSE)) &&
    max(abs(z)) < 5 && max(abs(cov(t(s)) - V)) / max(V) < 0.1 &&
    isTRUE(all.equal(as.numeric(logLik(getRefit(m, getObservedResponse(m)))), as.numeric(logLik(m)), tolerance = 1e-5))
}

# Covariance structures ----

types = c("us", "toep", "toeph", "ar1", "ar1h", "ad", "adh", "cs", "csh")
formulas = lapply(c(paste0(types, "(visit | id)"), "us(visit | trt / id)", "sp_exp(time | id)", "sp_gau(time | id)"),
                  function(x) as.formula(paste("y ~ base + trt + time +", x)))
ok = sapply(formulas, function(f) c(agrees(mmrm(f, data = dat)), weights = agrees(mmrm(f, data = dat, weights = dat$w))))
colnames(ok) = sapply(formulas, function(f) sub(".*\\+ ", "", deparse1(f)))
print(t(ok))
stopifnot(ok)

# Interface ----

m = mmrm(y ~ base + trt * visit + us(visit | id), data = dat)
interface = as.matrix(checkInterface(m, nRefit = 10))
print(interface)
stopifnot(interface[1:5, ] == "ok", !startsWith(interface, "error")) # simulateResiduals() gives the message below
set.seed(1); s1 = getSimulations(m, 5)
set.seed(1); s2 = getSimulations(m, 5, simulateREs = "unconditional")
stopifnot(identical(s1, s2))
stopifnot(class(m)[1] %in% DHARMa:::getPossibleModels())
stopifnot(is_outcome(outcome(simulateResiduals(m)), "message", "use rotation = \"fitted\""))
stopifnot(outcome(simulateResiduals(m, rotation = "fitted")) == "ok")

# Order of residuals ----

# sorted by subject and visit (spatial structures: only by subject); formula predictors are in this order
res = simulateResiduals(m, rotation = "fitted")
used = dat[order(dat$id, dat$visit), ]; used = used[!is.na(used$y) & !is.na(used$base), ]
stopifnot(all.equal(DHARMa:::getPredictor(res, ~base), used$base, check.attributes = FALSE))
stopifnot(is_outcome(outcome(DHARMa:::getPredictor(res, ~dat$base)), "error", "mmrm sorts the rows"))

# Special cases ----

special = list(
  transformed = mmrm(log(pos) ~ base + visit + us(visit | id), data = dat),
  change = mmrm(I(y - base) ~ base + visit + us(visit | id), data = dat),
  poly = mmrm(y ~ poly(time, 2) + us(visit | id), data = dat),
  covarianceArgument = mmrm(y ~ base + visit, covariance = cov_struct("ar1", "visit", "id"), data = dat),
  ML = mmrm(y ~ base + visit + us(visit | id), data = dat, reml = FALSE),
  KenwardRoger = mmrm(y ~ base + visit + us(visit | id), data = dat, method = "Kenward-Roger"),
  collinear = mmrm(y ~ base + I(2 * base) + visit + us(visit | id), data = dat),
  noData = with(dat, mmrm(y ~ base + visit + us(visit | id))))
ok = sapply(special, agrees)
print(ok)
stopifnot(ok)
# a function as start is not found in refits, unless given in mmrm_control()
f = y ~ base + visit + us(visit | id)
stopifnot(is_outcome(outcome(simulateResiduals(mmrm(f, data = dat, start = emp_start), n = 5, refit = TRUE)), "error", "argument start"))
stopifnot(agrees(mmrm(f, data = dat, control = mmrm_control(start = emp_start))))

# Tests ----

stopifnot(outcome(simulateLRT(mmrm(y ~ base + trt * visit + cs(visit | id), data = dat), m, n = 20, plot = FALSE)) == "ok")
stopifnot(is_outcome(outcome(testDispersion(res, type = "PearsonChisq", plot = FALSE)), "error", "residual degrees of freedom"))

# simulate() of mmrm ----

# returns the observed responses unchanged and ignores the weights, so DHARMa does not use it
s = simulate(m, 2)
stopifnot(all(s[[1]] == dat$y, na.rm = TRUE))
newdat = dat; newdat$y = NA
m4 = mmrm(y ~ trt * visit + us(visit | id), data = dat, weights = rep(4, 240))
s = simulate(m4, 2000, newdata = newdat)[as.integer(match(rownames(model.frame(m4)), rownames(newdat))), ]
print(ratio <- mean(apply(s, 1, sd) / sqrt(diag(getResponseCovariance(m4)))))
stopifnot(abs(ratio - 2) < 0.1)
