#' Bootstrap-calibrated test on rotated residuals (experimental)
#'
#' Experimental, not exported. Calibrates a residual test on rotated residuals by a parametric bootstrap of the whole procedure: simulate new data from the fitted model, refit the model, rotate the residuals of each refit with its own fitted covariance, and compare the observed test statistic with the bootstrap distribution. This addresses the conservativeness of tests on rotated residuals (see [getQuantile]), which arises because the covariance used for the rotation was estimated from the same data.
#'
#' @param fittedModel a fitted model for which [getResponseCovariance] is available.
#' @param test a function that takes a DHARMa object and returns an object of class `htest`, e.g. `function(res) testTemporalAutocorrelation(res, time = data$time, plot = FALSE)`. Only the first element of its `statistic` is used.
#' @param nBoot number of bootstrap data sets (simulate, refit, rotate, test).
#' @param n number of simulations per residual calculation (see [simulateResiduals]).
#' @param alternative direction in which the statistic indicates a problem: "two.sided" (e.g. the Durbin-Watson statistic or Moran's I), "greater" (e.g. the KS statistic D) or "less".
#' @param rotation the rotation used for the observed data and for each refit; "fitted" or "estimated".
#' @param seed seed, as in [simulateResiduals].
#'
#' @return an object of class `htest` with the observed statistic, the bootstrap p-value (counting the observed statistic as one of the bootstrap draws), the bootstrap statistics (`bootStatistics`), the number of failed refits (`failedRefits`) and the runtime.
#'
#' @details The p-value is \eqn{(1 + \#\{T_b \ge T\}) / (1 + B)} for alternative = "greater" (correspondingly for "less"), and twice the smaller one-sided value (at most 1) for "two.sided". Refits that fail or give an error in the residual calculation are dropped. The runtime is roughly nBoot times (one refit plus one call of [simulateResiduals]).
#'
#' @keywords internal
testRotatedBootstrap <- function(fittedModel, test, nBoot = 99, n = 250,
                                 alternative = c("two.sided", "greater", "less"),
                                 rotation = c("fitted", "estimated"), seed = 123){

  alternative = match.arg(alternative)
  rotation = match.arg(rotation)
  randomState <- getRandomState(seed)
  on.exit(randomState$restoreCurrent())
  ptm = proc.time()

  statistic = function(model){
    res = suppressMessages(simulateResiduals(model, n = n, simulateREs = "unconditional", rotation = rotation, seed = FALSE))
    unname(test(res)$statistic[1])
  }

  observed = statistic(fittedModel)
  newResponses = getSimulations(fittedModel, nsim = nBoot, simulateREs = "unconditional", type = "refit")
  errors = character(0)
  boot = vapply(seq_len(nBoot), function(b){
    out = tryCatch(suppressWarnings(suppressMessages(statistic(getRefit(fittedModel, newResponses[[b]])))),
                   error = function(e) {errors <<- c(errors, conditionMessage(e)); NA_real_})
    out
  }, numeric(1))
  boot = boot[is.finite(boot)]
  if(length(boot) < 2) stop("DHARMa::testRotatedBootstrap: fewer than 2 refits succeeded. First error: ", errors[1])

  pGreater = (1 + sum(boot >= observed)) / (1 + length(boot))
  pLess = (1 + sum(boot <= observed)) / (1 + length(boot))
  p = switch(alternative, greater = pGreater, less = pLess, two.sided = min(1, 2 * min(pGreater, pLess)))

  out = list(statistic = c(statistic = observed), p.value = p, alternative = alternative,
             method = paste0("Parametric bootstrap of a test on rotated residuals (rotation = \"", rotation, "\", ", length(boot), " refits)"),
             data.name = deparse(substitute(fittedModel)),
             bootStatistics = boot, failedRefits = nBoot - length(boot), errors = unique(errors),
             time = proc.time() - ptm)
  class(out) = "htest"
  return(out)
}
