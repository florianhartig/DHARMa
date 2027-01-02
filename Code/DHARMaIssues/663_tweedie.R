# 663: default dispersion test for correct Tweedie mixed models with a power near 2 (and 1.6). Results in 663.md.
# DHARMa 0.6.0 (development version), glmmTMB 1.1.15.2, R 4.6.2; about one hour per setting.
# For single data sets, the simulation in glmmTMB does not end: run with a time limit and in parts (argument: first seed - 1)

library(DHARMa)
library(glmmTMB)
first = c(as.integer(commandArgs(TRUE)), 0)[1]

pValue = function(x) min(1, 2 * (1 + min(sum(x[-1] >= x[1]), sum(x[-1] <= x[1]))) / length(x))

for(s in list(c(500, 2, 1.9), c(300, 5, 1.9), c(500, 2, 1.6))) for(i in first + 1:25){ # groups, group size, power
  set.seed(i)
  g = rep(seq_len(s[1]), s[2])
  x = runif(length(g), -1, 1)
  y = mgcv::rTweedie(exp(1 + x + rnorm(s[1], sd = 0.7)[g]), p = s[3], phi = 0.5)
  res = simulateResiduals(glmmTMB(y ~ x + (1 | g), data.frame(x, y, g = factor(g)), family = tweedie), seed = i)
  test = suppressMessages(testDispersion(res, plot = FALSE))
  plain = apply(cbind(y, res$simulatedResponse) - res$fittedPredictedResponse, 2, var) # test of DHARMa 0.5.1
  cat(s, i, test$statistic, test$p.value, pValue(plain), "\n")
}
