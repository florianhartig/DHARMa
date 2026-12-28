# ISSUE 675: calibration of DHARMa residuals for glmmTMB combinomial() models
# Results and decision: 675.md
# R 4.6.2, glmmTMB 1.1.15.2, DHARMa 0.6.0 (master 6352767) with "combinomial" added to isBinomialFamily()
# Run from the repository root; single thread; about 40 min (combinomial fits are slow)

devtools::load_all("DHARMa", quiet = TRUE)
library(glmmTMB)

R = 100 # data sets per scenario

# Conway-Maxwell-binomial draws with mean mu (count scale)
rcmb = function(N, mu, nu) mapply(function(N, mu) sample(0:N, 1, prob = dcombinom(0:N, size = N, mu = mu, nu = nu)), N, mu)

sim = function(nu, n = 200){
  d = data.frame(x = runif(n), g = factor(rep(1:20, length.out = n)), N = sample(5:15, n, TRUE))
  eta = -0.5 + d$x + rnorm(20, sd = 0.5)[d$g]
  d$k = if(nu == 1) rbinom(n, d$N, plogis(eta)) else rcmb(d$N, d$N * plogis(eta), nu)
  d$f = d$N - d$k
  d
}

one = function(nu, fam){
  d = sim(nu)
  m = suppressWarnings(glmmTMB(cbind(k, f) ~ x + (1|g), family = fam, data = d))
  r = simulateResiduals(m, n = 250)
  c(unif = testUniformity(r, plot = FALSE)$p.value, disp = testDispersion(r, plot = FALSE)$p.value)
}

set.seed(675)
out = list(
  binomData_combFit = t(replicate(R, one(1, combinomial()))),
  under_nu3_combFit = t(replicate(R, one(3, combinomial()))),
  under_nu3_binomFit = t(replicate(R, one(3, binomial()))),
  over_nu0.5_combFit = t(replicate(R, one(0.5, combinomial())))
)
set.seed(675)
out$binomData_binomFit = t(replicate(R, one(1, binomial()))) # baseline

for(nm in names(out)) cat(nm, ": share p < 0.05 =", round(colMeans(out[[nm]] < 0.05), 2), " mean p =", round(colMeans(out[[nm]]), 2), "\n")
