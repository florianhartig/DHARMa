# 663: default dispersion test for correct negative binomial mixed models (quadratic variance) with strong dispersion.
# True parameters, random intercepts estimated by their posterior mode (as in lme4 and glmmTMB) or posterior mean, to find
# the cause of false underdispersion. 150 data sets per setting, results in 663.md.
# DHARMa 0.6.0 (development version), R 4.6.2; argument: number of the setting (2 to 10 minutes each); with "fitted" as second
# argument, the models are fitted with glmmTMB instead (200 data sets)

library(DHARMa)

settings = data.frame(groups = c(50, 50, 50, 20, 50, 300), size = c(5, 5, 2, 2, 5, 5), sd = c(1, 1, 1, 2, 1, 1),
                      intercept = c(3, 3, 0, 1, 3, 3), theta = c(0.3, 1, 1, 0.3, 5, 0.3))
s = settings[as.integer(commandArgs(TRUE)[1]), ]
n = s$groups * s$size
g = rep(seq_len(s$groups), s$size)
grid = seq(-6 * s$sd, 6 * s$sd, length.out = 401) # random intercepts for the numerical posterior
carrier = mgcv::gam(y ~ x, data = data.frame(x = rnorm(20), y = rnorm(20))) # only for the class of the model, the next line marks it as a model with random effects
carrier$smooth = list(structure(list(bs.dim = s$groups), class = "random.effect"))

direction = function(x){ # significant under- or overdispersion of the first value
  significant = min(1, 2 * (1 + min(sum(x[-1] >= x[1]), sum(x[-1] <= x[1]))) / length(x)) <= 0.05
  c(under = significant && x[1] < mean(x[-1]), over = significant && x[1] > mean(x[-1]))
}
if(isTRUE(commandArgs(TRUE)[2] == "fitted")){
  out = sapply(1:200, function(i){
    set.seed(i)
    data = data.frame(x = runif(n, -1, 1), g = factor(g))
    data$y = rnbinom(n, mu = exp(s$intercept + data$x + rnorm(s$groups, sd = s$sd)[g]), size = s$theta)
    fittedModel = suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | g), data = data, family = glmmTMB::nbinom2))
    direction(DHARMa:::getSpread(suppressWarnings(simulateResiduals(fittedModel))))
  })
  print(s)
  print(round(100 * rowMeans(out), 1))
  quit()
}
package = function(y, sim, fitted) DHARMa:::getSpread(list(observedResponse = y, simulatedResponse = sim, fittedPredictedResponse = fitted,
                                                           fittedModel = carrier, simulateREs = "conditional", nObs = n))
midpoint = function(y, sim, fitted){
  data = cbind(y, sim)
  colSums((data - (fitted + rowMeans(data)) / 2)^2)
}
exact = function(y, sim, fitted){ # with the true variance function mean + mean^2 / theta
  data = cbind(y, sim)
  average = rowMeans(data)
  centre = (fitted + average) / 2
  colSums((data - centre)^2) - colSums((1 + 2 * centre / s$theta) * (data - average)) - colSums(data - average)^2 / n / s$theta
}

out = sapply(1:150, function(i){
  set.seed(i)
  eta = s$intercept + runif(n, -1, 1)
  y = rnbinom(n, mu = exp(eta + rnorm(s$groups, sd = s$sd)[g]), size = s$theta)
  logPosterior = rowsum(sapply(grid, function(b) dnbinom(y, mu = exp(eta + b), size = s$theta, log = TRUE)), g) +
    rep(dnorm(grid, sd = s$sd, log = TRUE), each = s$groups)
  posterior = exp(logPosterior - apply(logPosterior, 1, max))
  posterior = posterior / rowSums(posterior)
  simulate = function(mean) matrix(rnbinom(n * 250, mu = mean, size = s$theta), n)
  fitted = exp(eta)
  simMode = simulate(exp(eta + grid[max.col(posterior, "first")][g]))
  simMean = simulate(fitted * (posterior %*% exp(grid))[g])
  draws = replicate(250, rnbinom(n, mu = exp(eta + grid[apply(posterior, 1, function(p) sample.int(401, 1, prob = p))][g]), size = s$theta))
  c(midpoint = direction(midpoint(y, simMode, fitted)), final = direction(package(y, simMode, fitted)),
    finalMean = direction(package(y, simMean, fitted)), exactMode = direction(exact(y, simMode, fitted)),
    exactMean = direction(exact(y, simMean, fitted)), draws = direction(colSums((cbind(y, draws) - fitted)^2)))
})
print(s)
print(round(100 * rowMeans(out)))
