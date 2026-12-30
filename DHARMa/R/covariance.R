#' Covariance of the response implied by a fitted model
#'
#' Calculates the covariance matrix of the response that a fitted model implies: for `glmmTMB`, `lme4` and `spaMM` models if all random effects are re-simulated, i.e. the covariance of unconditional simulations; for `phylolm` models, the phylogenetic covariance; for models with correlated errors (`mgcv::bam` with AR1 errors, `mmrm`), the covariance of these errors. The main purpose is the rotation of residuals for models with temporal, spatial or phylogenetic correlation structures, via `simulateResiduals(fittedModel, rotation = "fitted")` (for `glmmTMB`, `lme4` and `spaMM` models with `simulateREs = "unconditional"`), which calls this function, or by passing the matrix to the `rotation` argument of [simulateResiduals], [recalculateResiduals] or [createDHARMa].
#'
#' @param fittedModel a fitted model. Currently supported: `glmmTMB`, `lme4` (`lmer`, `glmer`, `glmer.nb`), `spaMM` (`HLfit`) and `phylolm` models, `mgcv::bam` models with AR1 errors and `mmrm` models (see details).
#' @param ... further arguments, currently not used.
#'
#' @details For `glmmTMB`, `lme4` and `spaMM` models, the function returns the marginal covariance of the response (observations in the order of the residuals), including all random effects of the conditional model, e.g. an `ar1()`, `ou()`, `exp()`, `gau()`, `mat()` or `propto()` term (`glmmTMB`), an `ar1()` term (`lme4` >= 2.0), an `AR1()`, `Matern()`, `corrMatrix()` or other correlated random effect (`spaMM`), together with random intercepts. The random effects are taken with their fitted (co)variances, the fixed effects with their estimates. For `glmmTMB`, random effects in `dispformula` are not integrated out, but enter with their fitted values, so that the covariance is then only approximate.
#'
#' Let \eqn{\Sigma = Z G Z'} be the covariance of the random effects on the link scale, and \eqn{\eta} the linear predictor without random effects (including offsets). The covariance of the response is
#'
#' * Gaussian family with identity link: \eqn{\Sigma + \mathrm{diag}(\sigma_i^2)}{Sigma + diag(sigma_i^2)}, where \eqn{\sigma_i^2} is the residual variance (which can vary between observations, e.g. with `dispformula` in `glmmTMB`). This is exact.
#' * Poisson, negative binomial (`glmmTMB`: `nbinom1`, `nbinom2`; `lme4`: `glmer.nb`) and Gaussian families with log link: the moments of the log-normal distribution give \eqn{\mathrm{Cov}(y_i, y_j) = m_i m_j (e^{\Sigma_{ij}} - 1) + \delta_{ij} E[\mathrm{Var}(y_i | \eta_i + b_i)]}{Cov(y_i, y_j) = m_i m_j (exp(Sigma_ij) - 1) + delta_ij E[Var(y_i | eta_i + b_i)]} with \eqn{m_i = e^{\eta_i + \Sigma_{ii}/2}}{m_i = exp(eta_i + Sigma_ii / 2)}. This is exact as well.
#'
#' For `phylolm` models, the covariance is \eqn{\sigma^2 V} plus the measurement-error variance, where \eqn{V} is the phylogenetic covariance under the evolutionary model with the fitted parameters: for BM, lambda, kappa, delta and EB the covariance of the transformed tree (see [phylolm::transf.branch.lengths]), for OU \eqn{e^{-\alpha(d_i + d_j - 2 t_{ij})} / (2\alpha)} (random root), minus \eqn{e^{-\alpha(d_i + d_j)} / (2\alpha)} for a fixed root, with root-to-tip distances \eqn{d_i} and shared path lengths \eqn{t_{ij}}. Note that `phylolm` simulates both OU models with a fixed root, so for `OUrandomRoot` the simulations used for the residuals have a smaller variance than this covariance. The tree is located as for the simulations of the model.
#'
#' For `glmmTMB`, `lme4`, `spaMM` and `phylolm` models, other families and links, zero-inflation, zero-truncation, prior weights, `spaMM` random-coefficient terms and non-Gaussian random effects (`rand.family`), and the `phylolm` model "trend" are not supported. Use `rotation = "estimated"` instead (see [getQuantile]), which estimates the covariance from the observed and simulated data.
#'
#' For Gaussian `mgcv::bam` models with identity link and AR1 errors (argument `rho`), the function returns the covariance of the errors, \eqn{\sigma^2 \rho^{|i - j|} / \sqrt{w_i w_j}}{sigma^2 rho^|i - j| / sqrt(w_i w_j)} for observations \eqn{i} and \eqn{j} (rows used in the fit, in the order of the data) of the same series (series start at `AR.start`) and 0 otherwise, with the marginal error variance \eqn{\sigma^2} and the prior weights \eqn{w}. Smooth terms, including random effects (`bs = "re"`), are kept fixed, as in the simulations for these models, so `simulateREs = "unconditional"` is not needed. If the first row of a series is not used in the fit (e.g. because of a missing value), mgcv joins this series with the previous one; to avoid this, remove such rows and set `AR.start` before fitting. The matrix has one row and column per observation, so the rotation can be slow and need much memory for large data sets (10000 observations: 0.8 GB for the matrix alone). As `rho` is not estimated by `bam`, [testTemporalAutocorrelation] on rotated residuals is conservative (see below) only if `rho` was estimated from the same data.
#'
#' For `mmrm` models, the function returns the covariance of the errors, for all covariance structures of the package, including covariances per group and prior weights: the fitted covariance of the visits of a subject, and 0 between subjects. The rotation is the same transformation as in `residuals(fittedModel, type = "normalized")`. The observations are in the order of `model.frame(fittedModel)`, i.e. sorted by subject and, except for `sp_exp()` and `sp_gau()`, by visit. `simulateREs` has no effect for these models. As for `bam`, large data sets need much time and memory.
#'
#' Note that the covariance on the link scale (\eqn{\Sigma}, e.g. extracted with `VarCorr()`) is not a substitute for the covariance of the response in non-Gaussian models: it implies too strong correlations, because the observation-level variance is missing, and rotating with it over-corrects, i.e. creates negative residual autocorrelation.
#'
#' Two limitations apply to any rotation, also with this matrix. First, the covariance is calculated with the estimated parameters, which were fitted to the same data; for Gaussian models, this makes residual tests conservative, in the same way as for all DHARMa residuals that use estimated parameters. Second, for non-Gaussian responses the rotation removes the correlation of the rotated responses, but the quantile residuals calculated from them are not independent and can remain weakly negatively correlated. In simulations with correct Poisson AR1 models, [testTemporalAutocorrelation] on rotated residuals rejected in 2-9 % of the data sets with rotation = "fitted" for mean counts of 2.5 and 5, but in 13-26 % for a mean count of 1 (rotation = "estimated": 3-6 %), and in 12-21 % with known parameters, instead of 5 % (see [Code/DHARMaIssues/664.R](https://github.com/florianhartig/DHARMa/blob/master/Code/DHARMaIssues/664.R)). In simulations with correct phylogenetic Poisson models (100 species, ML and REML fits), [testPhylogeneticAutocorrelation] on rotated residuals rejected in 8-12 % of the data sets instead of 5 %, and [testUniformity] in 8-13 % for mean counts of 5 and 50, but in 32-42 % for a mean count of 1 ([Code/DHARMaIssues/664_rotationPoisson.R](https://github.com/florianhartig/DHARMa/blob/master/Code/DHARMaIssues/664_rotationPoisson.R)). Treat test results for non-Gaussian models therefore as approximate; for phylogenetic Poisson models with small counts, even a clearly significant uniformity test on rotated residuals can occur for a correct model (in simulations of Poisson AR1 models, the uniformity test did not reject too often).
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
  if(!identical(deparse(fittedModel$modelInfo$allForm$ziformula), "~0")) stop("DHARMa::getResponseCovariance: models with zero-inflation are not supported. Use rotation = \"estimated\" instead.")
  if(hasWeights(fittedModel)) stop("DHARMa::getResponseCovariance: models with prior weights are not supported. Use rotation = \"estimated\" instead.")
  checkCovarianceFamily(fam$family, fam$link, c("gaussian", "poisson", "nbinom1", "nbinom2"))

  # fixed effects and offset; not predict(re.form = NA), which differs from them for REML = TRUE (glmmTMB issue 983)
  X = glmmTMB::getME(fittedModel, "X")
  beta = glmmTMB::getME(fittedModel, "beta")[seq_len(ncol(X))] # not fixef(), which can be 0 if a dropped column has the name of another one
  eta = as.vector(X %*% beta) + fittedModel$obj$env$data$offset

  # predict() pads observations with NA for na.action = na.exclude; residuals exclude them
  disp = as.vector(predict(fittedModel, type = "disp"))
  disp = disp[!is.na(disp)]
  responseCovariance(eta, Sigma = latentCovarianceGlmmTMB(fittedModel), family = fam$family, link = fam$link,
                     residualVariance = disp^2, dispersion = disp)
}

#' @rdname getResponseCovariance
#' @export
getResponseCovariance.merMod <- function(fittedModel, ...){

  fam = family(fittedModel)
  famName = if(startsWith(fam$family, "Negative Binomial")) "nbinom2" else fam$family
  if(hasWeights(fittedModel)) stop("DHARMa::getResponseCovariance: models with prior weights are not supported. Use rotation = \"estimated\" instead.")
  checkCovarianceFamily(famName, fam$link, c("gaussian", "poisson", "nbinom2"))

  # random effects: Z Lambda Lambda' Z', only for linear mixed models relative to the residual variance
  residualVariance = stats::sigma(fittedModel)^2
  ZL = lme4::getME(fittedModel, "Z") %*% lme4::getME(fittedModel, "Lambda")
  Sigma = as.matrix(Matrix::tcrossprod(ZL)) * (if(lme4::isLMM(fittedModel)) residualVariance else 1)
  eta = as.vector(predict(fittedModel, re.form = NA, type = "link"))
  eta = eta[!is.na(eta)] # padded with NA for na.action = na.exclude
  responseCovariance(eta, Sigma = Sigma, family = famName, link = fam$link, residualVariance = residualVariance,
                     dispersion = if(famName == "nbinom2") lme4::getME(fittedModel, "glmer.nb.theta") else NULL)
}

#' @rdname getResponseCovariance
#' @export
getResponseCovariance.HLfit <- function(fittedModel, ...){

  fam = family(fittedModel)
  checkCovarianceFamily(fam$family, fam$link, c("gaussian", "poisson"))
  if(isTRUE(fam$zero_truncated)) stop("DHARMa::getResponseCovariance: zero-truncated models are not supported. Use rotation = \"estimated\" instead.")
  if(any(vapply(fittedModel$rand.families, function(x) x$family != "gaussian", logical(1)))) stop("DHARMa::getResponseCovariance: spaMM models with non-Gaussian random effects are not supported. Use rotation = \"estimated\" instead.")
  if(hasWeights(fittedModel)) stop("DHARMa::getResponseCovariance: models with prior weights are not supported. Use rotation = \"estimated\" instead.")

  eta = as.vector(predict(fittedModel, re.form = NA, type = "link"))
  n = length(eta)
  Sigma = matrix(0, n, n)
  nRanef = length(fittedModel$ZAlist)
  if(nRanef > 0){
    lambda = fittedModel$lambda
    # one variance per random effect; random-coefficient terms have several
    if(length(lambda) != nRanef || anyNA(lambda)) stop("DHARMa::getResponseCovariance: spaMM models with random-coefficient terms are not supported. Use rotation = \"estimated\" instead.")
    # ZAL = Z L with L L' the correlation matrix of each random effect; columns in blocks per random effect
    ZAL = as.matrix(spaMM::get_ZALMatrix(fittedModel, force_bind = TRUE))
    cols = attr(lambda, "cum_n_u_h")
    for(k in seq_len(nRanef)){
      idx = (cols[k] + 1):cols[k + 1]
      Sigma = Sigma + lambda[k] * tcrossprod(ZAL[, idx, drop = FALSE])
    }
  }
  residualVariance = if(fam$family == "gaussian") as.vector(spaMM::residVar(fittedModel, which = "var")) else NULL
  responseCovariance(eta, Sigma = Sigma, family = fam$family, link = fam$link, residualVariance = residualVariance)
}

#' @rdname getResponseCovariance
#' @export
getResponseCovariance.phylolm <- function(fittedModel, ...){

  model = fittedModel$model
  parName = c(BM = NA, OUrandomRoot = "alpha", OUfixedRoot = "alpha", lambda = "lambda", kappa = "kappa", delta = "delta", EB = "rate")
  if(!model %in% names(parName)) stop("DHARMa::getResponseCovariance: phylolm model \"", model, "\" is not supported. Use rotation = \"estimated\" instead.")

  parameters = list()
  if(!is.na(parName[[model]])) parameters[[parName[[model]]]] = fittedModel$optpar
  tr = phylolm::transf.branch.lengths(getPhylo(fittedModel), model = model, parameters = parameters)
  V = ape::vcv(tr$tree) + tr$tree$root.edge
  # for the OU models, phylolm scales the tree by 2 alpha and stores a weight per tip
  if(startsWith(model, "OU")) V = V * outer(tr$diagWeight, tr$diagWeight) / (2 * fittedModel$optpar)
  tips = names(fittedModel$y)
  if(is.null(tips) || !all(tips %in% rownames(V))) securityAssertion("getResponseCovariance: tip labels of the tree and names of the response differ.", stop = TRUE)
  out = fittedModel$sigma2 * V[tips, tips] + fittedModel$sigma2_error * diag(length(tips))
  dimnames(out) = NULL
  return(out)
}


#' Detect temporal, spatial or phylogenetic covariance structures
#'
#' Internal helper that lists the temporal, spatial or phylogenetic covariance structures of a fitted model: `glmmTMB` terms `ar1`, `hetar1`, `ou`, `exp`, `gau`, `mat`, `toep`, `homtoep`, `propto`; `lme4` `ar1` terms; `spaMM` random effects `AR1`, `ARp`, `ARMA`, `Matern`, `Cauchy`, `IMRF`, `corrMatrix`, `adjacency`; and the phylogenetic covariance of `phylolm` and `phyloglm` models.
#'
#' @param fittedModel a fitted model.
#' @return a character vector with the names of the structures (empty if there are none).
#' @keywords internal
getCovarianceStructures <- function(fittedModel){
  out = tryCatch({
    if(inherits(fittedModel, "glmmTMB")){
      types = vapply(fittedModel$modelInfo$reStruc$condReStruc, function(x) x$blockName, character(1))
      types[types %in% c("ar1", "hetar1", "ou", "exp", "gau", "mat", "toep", "homtoep", "propto")]
    } else if(inherits(fittedModel, "merMod")){
      # lme4 >= 2.0 stores the covariance structure of each term (Covariance.us, Covariance.ar1, ...)
      types = vapply(fittedModel@reCovs, function(x) sub("^Covariance\\.", "", class(x)[1]), character(1))
      types[types %in% c("ar1")]
    } else if(inherits(fittedModel, "HLfit")){
      types = attr(fittedModel$ZAlist, "exp_ranef_types")
      types[types %in% c("AR1", "ARp", "ARMA", "Matern", "Cauchy", "IMRF", "corrMatrix", "adjacency")]
    } else if(inherits(fittedModel, c("phylolm", "phyloglm"))){
      "phylogenetic"
    } else character(0)
  }, error = function(e) character(0))
  unname(as.character(out))
}

# state of the one-time message in simulateResiduals() about models with covariance structures (#664)
covarianceMessageState = new.env()
covarianceMessageState$shown = FALSE

#' Message for models with covariance structures
#'
#' Internal helper called by [simulateResiduals]: once per R session, gives a message if the model has a temporal, spatial or phylogenetic covariance structure (see [getCovarianceStructures]) and residuals are not rotated.
#'
#' @param fittedModel a fitted model.
#' @keywords internal
messageCovarianceStructure <- function(fittedModel){
  if(isTRUE(covarianceMessageState$shown)) return(invisible(NULL))
  structures = getCovarianceStructures(fittedModel)
  if(length(structures) == 0) return(invisible(NULL))
  covarianceMessageState$shown = TRUE
  fitted = !inherits(fittedModel, "phyloglm")
  message("DHARMa: the model has a temporal, spatial or phylogenetic covariance structure (", paste(unique(structures), collapse = ", "), "). For such models, residuals from conditional simulations are typically too narrow and negatively autocorrelated, and residuals from unconditional simulations without rotation contain the fitted correlation; both can flag correct models in autocorrelation and uniformity tests. Consider simulateResiduals(..., simulateREs = \"unconditional\", rotation = ",
          if(fitted) "\"fitted\") or, if this is not available for the model (see ?getResponseCovariance), rotation = \"estimated\"" else "\"estimated\")",
          ". See vignette(\"DHARMaForCovarianceStructures\", package = \"DHARMa\"). This message is shown once per session.")
  invisible(NULL)
}


#' Covariance of the response from the random-effect covariance on the link scale
#'
#' @param eta linear predictor without random effects (including offsets).
#' @param Sigma covariance of the random effects on the link scale (NULL if none).
#' @param family,link family name (gaussian, poisson, nbinom1, nbinom2) and link (identity, log).
#' @param residualVariance residual variance of the Gaussian family (scalar or one value per observation).
#' @param dispersion dispersion parameter of nbinom1 (phi, Var = mu (1 + phi)) or nbinom2 (theta, Var = mu + mu^2 / theta).
#' @keywords internal
responseCovariance <- function(eta, Sigma, family, link, residualVariance = NULL, dispersion = NULL){
  n = length(eta)
  if(is.null(Sigma)) Sigma = matrix(0, n, n)
  if(any(dim(Sigma) != n)) securityAssertion("getResponseCovariance: dimensions of the random-effect covariance and the data differ.", stop = TRUE)
  if(family == "gaussian" && link == "identity"){
    out = Sigma + diag(residualVariance, n)
  } else {
    # log link: moments of the log-normal distribution
    v = diag(Sigma)
    m = exp(eta + v / 2)
    condVar = switch(family,
                     gaussian = residualVariance,               # Var(y | b) = sigma^2
                     poisson = m,                               # E[mu]
                     nbinom1 = m * (1 + dispersion),            # E[mu (1 + phi)]
                     nbinom2 = m + m^2 * exp(v) / dispersion)   # E[mu + mu^2 / theta]
    out = outer(m, m) * (exp(Sigma) - 1) + diag(condVar, n)
  }
  out = (out + t(out)) / 2
  dimnames(out) = NULL
  return(out)
}

checkCovarianceFamily <- function(family, link, families){
  supported = family %in% families && ((family == "gaussian" && link %in% c("identity", "log")) || (family != "gaussian" && link == "log"))
  if(!supported) stop("DHARMa::getResponseCovariance: family ", family, " with link ", link, " is not supported. Use rotation = \"estimated\" instead.")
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
