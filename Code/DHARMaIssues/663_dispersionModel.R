# 663: default dispersion test if the variance depends on a predictor that also changes the mean (dispersion model).
# Compares getSpread() with and without the fitted terms in the estimate of the variance function, for correct
# linear mixed models with known parameters and the exact conditional means of the observations.
# DHARMa 0.6.0 (development version), R 4.6.2; about 2 minutes per setting, results in 663.md

library(DHARMa)

withTerms = DHARMa:::getSpread
withoutTerms = withTerms
code = paste(deparse(body(withTerms)), collapse = "\n")
changed = sub("> 2 \\* mean\\(variance\\)/ncol\\(sim\\)", "> Inf", code)
stopifnot(changed != code)
body(withoutTerms) = parse(text = changed)[[1]]

carrier = mgcv::gam(y ~ x, data = data.frame(x = rnorm(20), y = rnorm(20))) # only for the class of the model, the next line marks it as a model with random effects
carrier$smooth = list(structure(list(bs.dim = 1), class = "random.effect"))
pValue = function(x) min(1, 2 * (1 + min(sum(x[-1] >= x[1]), sum(x[-1] <= x[1]))) / length(x))

settings = data.frame(groups = c(300, 1000, 1000, 300, 1000, 1000, 1000, 1000), size = c(5, 3, 5, 10, 5, 5, 5, 5),
                      slope = c(1, 1, 2, 1, 1, 0.5, 4, 1), dispersionSlope = c(1, 1, 1, 1, -2, 1, 1.5, 2),
                      nRep = rep(c(200, 100), each = 4))

for(k in seq_len(nrow(settings))){
  s = settings[k, ]
  out = t(sapply(seq_len(s$nRep), function(i){
    set.seed(i)
    n = s$groups * s$size
    g = rep(seq_len(s$groups), s$size)
    x = runif(n, -1, 1)
    fitted = s$slope * x
    sigma = exp(s$dispersionSlope * x)
    y = rnorm(n, fitted + rnorm(s$groups)[g], sigma)
    w = 1 / sigma^2
    conditionalMean = fitted + (tapply(w * (y - fitted), g, sum) / (1 + tapply(w, g, sum)))[g]
    res = list(observedResponse = y, simulatedResponse = matrix(rnorm(n * 250, conditionalMean, sigma), n),
               fittedPredictedResponse = fitted, fittedModel = carrier, simulateREs = "conditional", nObs = n)
    a = withTerms(res)
    b = withoutTerms(res)
    c(ratioWith = a[1], flaggedWith = pValue(a) <= 0.05, ratioWithout = b[1], flaggedWithout = pValue(b) <= 0.05)
  }))
  print(cbind(s, round(t(colMeans(out)), 3)))
}
