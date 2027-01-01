#' Covariance of the response implied by a fitted model
#'
#' Calculates the covariance matrix of the response that a fitted model implies: for `glmmTMB` models if all random effects are re-simulated, i.e. the covariance of unconditional simulations; for models with correlated errors (`mgcv::bam` with AR1 errors, `mmrm`), the covariance of these errors. The main purpose is the rotation of residuals for models with temporal, spatial or phylogenetic correlation structures, via `simulateResiduals(fittedModel, rotation = "fitted")` (for `glmmTMB` models with `simulateREs = "unconditional"`), which calls this function, or by passing the matrix to the `rotation` argument of [simulateResiduals], [recalculateResiduals] or [createDHARMa].
#'
#' @param fittedModel a fitted model. Currently supported: `glmmTMB` models, `mgcv::bam` models with AR1 errors and `mmrm` models (see details).
#' @param ... further arguments, currently not used.
#'
#' @details For `glmmTMB` models, the function returns the marginal covariance of the response (observations in the order of the residuals), including all random effects of the conditional model, e.g. an `ar1()`, `ou()`, `exp()`, `gau()`, `mat()` or `propto()` term together with random intercepts. The random effects are taken with their fitted (co)variances (`VarCorr()`), the fixed effects with their estimates. Random effects in `dispformula` are not integrated out, but enter with their fitted values, so that the covariance is then only approximate.
#'
#' Let \eqn{\Sigma = Z G Z'} be the covariance of the random effects on the link scale, and \eqn{\eta} the linear predictor without random effects (including offsets). The covariance of the response is
#'
#' * Gaussian family with identity link: \eqn{\Sigma + \mathrm{diag}(\sigma_i^2)}{Sigma + diag(sigma_i^2)}, where \eqn{\sigma_i} is the residual standard deviation (which can vary with `dispformula`). This is exact.
#' * Poisson, negative binomial (`nbinom1`, `nbinom2`) and Gaussian families with log link: the moments of the log-normal distribution give \eqn{\mathrm{Cov}(y_i, y_j) = m_i m_j (e^{\Sigma_{ij}} - 1) + \delta_{ij} E[\mathrm{Var}(y_i | \eta_i + b_i)]}{Cov(y_i, y_j) = m_i m_j (exp(Sigma_ij) - 1) + delta_ij E[Var(y_i | eta_i + b_i)]} with \eqn{m_i = e^{\eta_i + \Sigma_{ii}/2}}{m_i = exp(eta_i + Sigma_ii / 2)}. This is exact as well.
#'
#' For `glmmTMB` models, other families and links, zero-inflation and prior weights are not supported. Use `rotation = "estimated"` instead (see [getQuantile]), which estimates the covariance from the observed and simulated data.
#'
#' For Gaussian `mgcv::bam` models with identity link and AR1 errors (argument `rho`), the function returns the covariance of the errors, \eqn{\sigma^2 \rho^{|i - j|} / \sqrt{w_i w_j}}{sigma^2 rho^|i - j| / sqrt(w_i w_j)} for observations \eqn{i} and \eqn{j} (rows used in the fit, in the order of the data) of the same series (series start at `AR.start`) and 0 otherwise, with the marginal error variance \eqn{\sigma^2} and the prior weights \eqn{w}. Smooth terms, including random effects (`bs = "re"`), are kept fixed, as in the simulations for these models, so `simulateREs = "unconditional"` is not needed. If the first row of a series is not used in the fit (e.g. because of a missing value), mgcv joins this series with the previous one; to avoid this, remove such rows and set `AR.start` before fitting. The matrix has one row and column per observation, so the rotation can be slow and need much memory for large data sets (10000 observations: 0.8 GB for the matrix alone). As `rho` is not estimated by `bam`, [testTemporalAutocorrelation] on rotated residuals is conservative (see below) only if `rho` was estimated from the same data.
#'
#' For `mmrm` models, the function returns the covariance of the errors, for all covariance structures of the package, including covariances per group and prior weights: the fitted covariance of the visits of a subject, and 0 between subjects. The rotation is the same transformation as in `residuals(fittedModel, type = "normalized")`. The observations are in the order of `model.frame(fittedModel)`, i.e. sorted by subject and, except for `sp_exp()` and `sp_gau()`, by visit. `simulateREs` has no effect for these models. As for `bam`, large data sets need much time and memory.
#'
#' Note that the covariance on the link scale (\eqn{\Sigma}, e.g. extracted with `VarCorr()`) is not a substitute for the covariance of the response in non-Gaussian models: it implies too strong correlations, because the observation-level variance is missing, and rotating with it over-corrects, i.e. creates negative residual autocorrelation.
#'
#' Two limitations apply to any rotation, also with this matrix. First, the covariance is calculated with the estimated parameters, which were fitted to the same data; for Gaussian models, this makes residual tests conservative, in the same way as for all DHARMa residuals that use estimated parameters. Second, for non-Gaussian responses the rotation removes the correlation of the rotated responses, but the quantile residuals calculated from them are not independent and can remain negatively correlated. In simulations with correct Poisson AR1 models with an SD of 0.7 on the log scale and a correlation of 0.7 between time steps (mean counts of 1 to 5), [testTemporalAutocorrelation] on rotated residuals rejected in 2-8 % of the data sets with rotation = "fitted", in 3-6 % with rotation = "estimated", and in 8-14 % with known parameters, instead of 5 % (see [Code/DHARMaIssues/664.R](https://github.com/florianhartig/DHARMa/blob/master/Code/DHARMaIssues/664.R)). In simulations with correct phylogenetic Poisson models (100 species, mean counts of 1 to 50, ML and REML fits), [testPhylogeneticAutocorrelation] rejected in 6-13 % of the data sets and [testUniformity] in 5-14 % ([Code/DHARMaIssues/664_rotationPoisson.R](https://github.com/florianhartig/DHARMa/blob/master/Code/DHARMaIssues/664_rotationPoisson.R)). The rates are higher if the random effect has a large variance, and more so with strong correlation. With an SD of 1 and a correlation of 0.9, the temporal test with rotation = "fitted" rejected in 14-17 % of the data sets with 150 observations and in 31-39 % with 300 (rotation = "estimated": 5-8 % with 250 and 8-17 % with 1000 simulations; mean counts of 1 and 5). With known parameters, it rejected in 10-28 % with 100 and in 16-55 % with 300 observations, and [testUniformity] in up to 20 % (mean counts of 0.2 to 50, [Code/DHARMaIssues/664_rotationTies.R](https://github.com/florianhartig/DHARMa/blob/master/Code/DHARMaIssues/664_rotationTies.R)). Treat test results for non-Gaussian models therefore as approximate.
#'
#' @return a dense covariance matrix with one row and column per observation.
#'
#' @seealso [getQuantile] for the rotation, [simulateResiduals]
#' @example inst/examples/getResponseCovarianceHelp.R
#' @export
getResponseCovariance <- function(fittedModel, ...){
  UseMethod("getResponseCovariance")
}

#' @rdname getResponseCovariance
#' @export
getResponseCovariance.default <- function(fittedModel, ...){
  stop("DHARMa::getResponseCovariance: not implemented for models of class ", class(fittedModel)[1], ". Use rotation = \"estimated\" instead.")
}

#' @rdname getResponseCovariance
#' @export
getResponseCovariance.glmmTMB <- function(fittedModel, ...){

  fam = family(fittedModel)
  famName = fam$family
  link = fam$link

  if(!identical(deparse(fittedModel$modelInfo$allForm$ziformula), "~0")) stop("DHARMa::getResponseCovariance: models with zero-inflation are not supported. Use rotation = \"estimated\" instead.")
  if(hasWeights(fittedModel)) stop("DHARMa::getResponseCovariance: models with prior weights are not supported. Use rotation = \"estimated\" instead.")

  supported = (famName == "gaussian" && link %in% c("identity", "log")) ||
    (famName %in% c("poisson", "nbinom1", "nbinom2") && link == "log")
  if(!supported) stop("DHARMa::getResponseCovariance: family ", famName, " with link ", link, " is not supported. Use rotation = \"estimated\" instead.")

  # fixed effects and offset; not predict(re.form = NA), which differs from them for REML = TRUE (glmmTMB issue 983)
  X = glmmTMB::getME(fittedModel, "X")
  beta = glmmTMB::getME(fittedModel, "beta")[seq_len(ncol(X))] # not fixef(), which can be 0 if a dropped column has the name of another one
  eta = as.vector(X %*% beta) + fittedModel$obj$env$data$offset

  # covariance of the random effects on the link scale: Sigma = Z G Z'
  n = length(eta)
  Sigma = latentCovarianceGlmmTMB(fittedModel)
  if(is.null(Sigma)) Sigma = matrix(0, n, n)
  if(nrow(Sigma) != n) securityAssertion("getResponseCovariance: dimensions of the random-effect covariance and the data differ.", stop = TRUE)

  # predict() pads observations with NA for na.action = na.exclude; residuals exclude them
  disp = as.vector(predict(fittedModel, type = "disp"))
  disp = disp[!is.na(disp)]

  if(famName == "gaussian" && link == "identity"){
    out = Sigma + diag(disp^2, n)
  } else {
    # log link: moments of the log-normal distribution
    v = diag(Sigma)
    m = exp(eta + v / 2)
    condVar = switch(famName,
                     gaussian = disp^2,                         # Var(y | b) = sigma^2
                     poisson = m,                               # E[mu]
                     nbinom1 = m * (1 + disp),                  # E[mu (1 + phi)]
                     nbinom2 = m + m^2 * exp(v) / disp)         # E[mu + mu^2 / theta]
    out = outer(m, m) * (exp(Sigma) - 1) + diag(condVar, n)
  }
  out = (out + t(out)) / 2
  dimnames(out) = NULL
  return(out)
}


#' @rdname getResponseCovariance
#' @export
getResponseCovariance.bam <- function(fittedModel, ...){
  if(!hasAR1Errors(fittedModel)) stop("DHARMa::getResponseCovariance: for mgcv models, only Gaussian bam models with identity link and AR1 errors (argument rho) are supported.")
  series = getAR1Series(fittedModel)
  sd = sqrt(fittedModel$sig2 / fittedModel$prior.weights)
  toeplitz(fittedModel$AR1.rho^(seq_along(series) - 1)) * outer(series, series, "==") * outer(sd, sd)
}


#' @rdname getResponseCovariance
#' @export
getResponseCovariance.mmrm <- function(fittedModel, ...){
  out = matrix(0, nobs(fittedModel), nobs(fittedModel))
  for(s in getMmrmCovariances(fittedModel)) out[s$i, s$i] = s$V
  out
}


#' Covariance of the conditional-model random effects of a glmmTMB model
#'
#' @param fittedModel a glmmTMB model.
#' @return the matrix Z G Z' (link scale), or NULL if the model has no random effects.
#' @keywords internal
latentCovarianceGlmmTMB <- function(fittedModel){
  reStruc = fittedModel$modelInfo$reStruc$condReStruc
  if(length(reStruc) == 0) return(NULL)
  vc = glmmTMB::VarCorr(fittedModel)$cond
  if(length(vc) != length(reStruc)) securityAssertion("getResponseCovariance: number of random-effect terms and VarCorr() entries differ.", stop = TRUE)
  # Z has one block of columns per term; within a term, columns are ordered by level, and within a level by component
  blocks = lapply(seq_along(reStruc), function(i){
    C = matrix(as.numeric(vc[[i]]), nrow = nrow(vc[[i]]))
    if(nrow(C) != reStruc[[i]]$blockSize) stop("DHARMa::getResponseCovariance: covariance structure of the term ", names(reStruc)[i], " is not supported. Use rotation = \"estimated\" instead.")
    Matrix::kronecker(Matrix::Diagonal(reStruc[[i]]$blockReps), C)
  })
  G = Matrix::bdiag(blocks)
  Z = glmmTMB::getME(fittedModel, "Z")
  if(ncol(Z) != ncol(G)) securityAssertion("getResponseCovariance: dimensions of Z and of the random-effect covariance differ.", stop = TRUE)
  as.matrix(Z %*% G %*% Matrix::t(Z))
}
