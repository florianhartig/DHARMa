# Simulations for dispersionTests.qmd: default test for objects created with createDHARMa(), which contain no fitted model and therefore no standard errors of the predictions.
# The same models and data are tested after simulateResiduals() and after createDHARMa() with simulations with new or fixed REs.
# Result: dispersionTests_createDHARMa.csv (percentages of data sets flagged as over- and underdispersed). Run time: about 1 minute with 8 cores.
# DHARMa 0.6.0 (with the current default test), glmmTMB 1.1.15.2, R 4.6.2; seeds: 1 to 300 per setting
# usage: Rscript dispersionTests_createDHARMa.R [cores]

library(DHARMa); library(glmmTMB)
args = commandArgs(TRUE); cores = if(length(args) > 0) as.integer(args[1]) else 1
nData = 300; nSim = 250

getTest = function(simulationOutput) {
  test = testDispersion(simulationOutput, plot = FALSE)
  ratio = unname(test$statistic)
  c(over = test$p.value <= 0.05 && ratio > 1, under = test$p.value <= 0.05 && ratio < 1)
}

oneDataset = function(seed, groups, size, predictors, noise) {
  set.seed(seed)
  n = groups * size
  e = rnorm(n, 0, noise)
  if(predictors > 0) { # Poisson GLM
    X = matrix(rnorm(n * predictors), n)
    y = rpois(n, exp(1 + e))
    fit = glm(y ~ X, family = poisson)
    sim = matrix(rpois(n * nSim, fitted(fit)), n)
    return(rbind(model = getTest(simulateResiduals(fit, n = nSim)), glm = getTest(createDHARMa(sim, y, fitted(fit)))))
  }
  g = factor(rep(seq_len(groups), each = size))
  y = rpois(n, exp(1 + rnorm(groups, 0, 0.7)[g] + e))
  fit = glmmTMB(y ~ 1 + (1 | g), family = poisson)
  m = predict(fit, type = "response") # with REs
  f = rep(exp(fixef(fit)$cond), n)    # without REs
  sd = sqrt(VarCorr(fit)$cond$g[1])
  fixed = matrix(rpois(n * nSim, m), n)
  new = replicate(nSim, rpois(n, f * exp(rnorm(groups, 0, sd)[g])))
  create = function(sim, fitted) getTest(createDHARMa(sim, y, fitted))
  rbind(model = getTest(simulateResiduals(fit, n = nSim)), new = create(new, f), fixedWithout = create(fixed, f), fixedWith = create(fixed, m))
}

settings = expand.grid(noise = c(0, 0.3), design = 1:4)
designs = data.frame(groups = c(100, 100, 100, 300), size = c(1, 1, 3, 3), predictors = c(2, 16, 0, 0),
                     name = c("GLM, 2 predictors", "GLM, 16 predictors", "100 groups x 3", "300 groups x 3"))

cl = parallel::makeCluster(cores)
parallel::clusterExport(cl, c("nSim", "getTest", "oneDataset"))
invisible(parallel::clusterEvalQ(cl, suppressMessages({library(DHARMa); library(glmmTMB)})))
results = do.call(rbind, lapply(seq_len(nrow(settings)), function(i) {
  d = designs[settings$design[i], ]
  r = parallel::parLapply(cl, seq_len(nData), oneDataset, groups = d$groups, size = d$size, predictors = d$predictors, noise = settings$noise[i])
  percent = Reduce(`+`, r) / nData * 100
  data.frame(design = d$name, data = if(settings$noise[i] == 0) "correct" else "overdispersed", test = rownames(percent), round(percent, 1), row.names = NULL)
}))
parallel::stopCluster(cl)
write.csv(results, "dispersionTests_createDHARMa.csv", row.names = FALSE)
print(results)
