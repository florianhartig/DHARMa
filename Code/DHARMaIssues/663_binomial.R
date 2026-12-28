# Default and partialRefit dispersion test (#663) for correct binomial GLMMs that are not rare-event data (10 trials, probabilities around 0.5), 3 observations per group.
# Run from the repository root: Rscript Code/DHARMaIssues/663_binomial.R <package folder> [workers] [rows of settings]
# DHARMa 0.6.0, glmmTMB 1.1.15.2, lme4 2.1.0, R 4.6.2, Windows 11; seeds 1 to nSets; about 20 minutes with 8 workers
#
# Flagged as over- / underdispersed in % (alpha = 0.05; 200 data sets, standard error 1.5 at a rate of 5 %, 2.6 at 15.5 %; partialRefit: 2.2 at 5 %)
#               package  groups  RE sd  mean ratio  mean p  over  under
# default       glmmTMB     300    0.5       0.984    0.56     0    2.0
# default       glmmTMB    1000    0.5       0.981    0.44     0    7.0
# default       glmmTMB    2000    0.5       0.984    0.41     0    6.0
# default       glmmTMB     300    1.0       0.980    0.59     0    1.5
# default       glmmTMB    1000    1.0       0.978    0.39     0    4.5
# default       glmmTMB    2000    1.0       0.980    0.27     0   15.5
# default       lme4: the same results as glmmTMB for RE sd 1 (same data sets)
# partialRefit  glmmTMB    2000    1.0       1.000    0.49   3.0    4.0  (100 data sets, 100 simulations)
#
# Result: the statistic of the default test is about 2 % too small for these binomial models, which becomes significant with many groups; partialRefit is not biased.

args = commandArgs(TRUE)
library(parallel)
settings = expand.grid(groups = c(300, 1000, 2000), sd = c(0.5, 1), package = "glmmTMB", stringsAsFactors = FALSE)
settings = rbind(settings, data.frame(groups = c(300, 1000, 2000), sd = 1, package = "lme4"))
settings = cbind(settings, type = "DHARMa", nSets = 200, n = 250)
settings = rbind(settings, data.frame(groups = 2000, sd = 1, package = "glmmTMB", type = "partialRefit", nSets = 100, n = 100))
if(length(args) > 2) settings = settings[eval(parse(text = args[3])), ]

run = function(i, s) {
  set.seed(i)
  d = data.frame(g = factor(rep(seq_len(s$groups), each = 3)), x = runif(3 * s$groups, -1, 1))
  d$k = rbinom(nrow(d), 10, plogis(d$x + rnorm(s$groups, sd = s$sd)[d$g]))
  f = cbind(k, 10 - k) ~ x + (1 | g)
  m = if(s$package == "lme4") lme4::glmer(f, data = d, family = binomial) else glmmTMB::glmmTMB(f, data = d, family = binomial)
  t = testDispersion(simulateResiduals(m, n = s$n), type = s$type, plot = FALSE)
  c(unname(t$statistic), t$p.value)
}

cl = makeCluster(if(length(args) > 1) as.integer(args[2]) else 6)
clusterExport(cl, "args")
invisible(clusterEvalQ(cl, {Sys.setenv(OMP_NUM_THREADS = 1); suppressMessages(pkgload::load_all(args[1], quiet = TRUE))}))
for(j in seq_len(nrow(settings))) {
  r = parSapplyLB(cl, seq_len(settings$nSets[j]), run, s = settings[j, ])
  cat(sprintf("%-12s %-8s groups %4d sd %.1f: ratio %.3f, mean p %.2f, flagged over %.1f %%, under %.1f %%\n", settings$type[j], settings$package[j], settings$groups[j], settings$sd[j],
              mean(r[1, ]), mean(r[2, ]), 100 * mean(r[2, ] < 0.05 & r[1, ] > 1), 100 * mean(r[2, ] < 0.05 & r[1, ] < 1)))
}
stopCluster(cl)
