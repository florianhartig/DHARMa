# ISSUES 88, 134: missing values, model class x NA case x function
# Prints the lengths of residuals, fitted values and response residuals, the number of NA residuals, p-values, and errors.
# Results and decision: 88.md. R 4.6.2, lme4 2.1-0, glmmTMB 1.1.15.2, mgcv 1.9-4, seed 1, single thread, a few minutes. Run from the repository root:
#   Rscript Code/DHARMaIssues/88.R [package folder, default DHARMa] (e.g. a checkout of 8be81c0 for the behaviour before the change)
args = commandArgs(TRUE)
pkg = if(length(args)) args[1] else "DHARMa"
suppressMessages({pkgload::load_all(pkg, quiet = TRUE); library(lme4); library(glmmTMB); library(mgcv); library(MASS)})
suppressMessages({library(spaMM); library(GLMMadaptive); library(phylolm)})
pdf(NULL)
set.seed(1)
n = 200
d = data.frame(x = rnorm(n), z = runif(n), g = factor(rep(1:20, 10)), time = 1:n, sx = runif(n), sy = runif(n), cat = factor(sample(letters[1:3], n, TRUE)))
re = rnorm(20, 0, 0.5)
d$yp = rpois(n, exp(1 + 0.5 * d$x + re[d$g]))
d$yg = 1 + d$x + re[d$g] + rnorm(n)
naX = c(3, 50, 120)
fits = list(
  lm = function(d, a) lm(yg ~ x, data = d, na.action = a),
  glm = function(d, a) glm(yp ~ x, poisson, data = d, na.action = a),
  glm.nb = function(d, a) suppressWarnings(glm.nb(yp ~ x, data = d, na.action = a)),
  gam = function(d, a) gam(yp ~ s(x), family = poisson, data = d, na.action = a),
  bam = function(d, a) bam(yp ~ s(x), family = poisson, data = d, na.action = a),
  lmer = function(d, a) lmer(yg ~ x + (1 | g), data = d, na.action = a),
  glmer = function(d, a) glmer(yp ~ x + (1 | g), poisson, data = d, na.action = a),
  glmmTMB = function(d, a) glmmTMB(yp ~ x + (1 | g), family = poisson, data = d, na.action = a),
  spaMM = function(d, a) fitme(yp ~ x + (1 | g), family = poisson(), data = d, na.action = a),
  MixMod = function(d, a) mixed_model(yp ~ x, ~ 1 | g, family = poisson(), data = d, na.action = a))
for(nm in names(fits)) environment(fits[[nm]]) = globalenv()
tr = function(e){
  w = character()
  r = withCallingHandlers(tryCatch({force(e)}, error = function(err) paste("ERR:", substr(gsub("\n", " ", conditionMessage(err)), 1, 90))),
     warning = function(ww){w <<- c(w, conditionMessage(ww)); invokeRestart("muffleWarning")}, message = function(m) invokeRestart("muffleMessage"))
  if(is.numeric(r)) r = signif(r, 3)
  paste0(paste(r, collapse = "/"), if(length(w)) paste0(" [", length(w), "w: ", substr(gsub("\n", " ", w[1]), 1, 50), "]"))
}
pv = function(t) if(is.null(t$p.value)) "noP" else t$p.value
rowOf = function(m, dd){
  c(length = tr({s <<- NULL; s <<- simulateResiduals(m); paste(length(s$scaledResiduals), length(s$fittedPredictedResponse), length(s$fittedResiduals), sum(is.na(s$scaledResiduals)), sep = ",")}),
    if(!is.null(s)) c(
    uniformity = tr(pv(testUniformity(s, plot = FALSE))), dispersion = tr(pv(testDispersion(s, plot = FALSE))),
    outliers = tr(pv(testOutliers(s, plot = FALSE))), zero = tr(pv(testZeroInflation(s, plot = FALSE))),
    quantiles = tr(pv(testQuantiles(s, plot = FALSE))), pearson = tr(pv(testDispersion(s, type = "PearsonChisq", alternative = "greater"))),
    plot = tr({plot(s); "ok"}), plotZ = tr({plotResiduals(s, ~z); "ok"}), plotVecFull = tr({plotResiduals(s, dd$z); "ok"}),
    cat = tr({testCategorical(s, ~cat)$homogeneity$`Pr(>F)`[1]}), temporal = tr(pv(testTemporalAutocorrelation(s, ~time))),
    spatial = tr(pv(testSpatialAutocorrelation(s, ~sx, ~sy))),
    recalc = tr({r = recalculateResiduals(s, ~g); paste(length(r$scaledResiduals), sum(is.na(r$scaledResiduals)), pv(testDispersion(r, plot = FALSE)))})),
    refit = tr({s2 <<- NULL; s2 <<- simulateResiduals(m, n = 10, refit = TRUE); paste(length(s2$scaledResiduals), length(s2$fittedPredictedResponse), sum(is.na(s2$scaledResiduals)))}),
    if(!is.null(s2)) c(refitDisp = tr(pv(testDispersion(s2, plot = FALSE))), refitPlot = tr({plot(s2); "ok"})),
    partial = tr({if(is.null(s)) "-" else pv(testDispersion(simulateResiduals(m, n = 5), type = "partialRefit", plot = FALSE))}))
}
s = s2 = NULL
d0 = d
for(case in c("omit", "excludeX", "excludeY")) for(nm in names(fits)){
  dd = d0; if(case == "excludeY") dd[naX, c("yp", "yg")] = NA else dd$x[naX] = NA
  s = s2 = NULL
  assign("dd", dd, globalenv()); aa <- if(case == "omit") na.omit else na.exclude; assign("a", aa, globalenv()); assign("d", dd, globalenv()); d = dd
  cat("\n##", case, nm, "\n")
  m = tryCatch(suppressWarnings(fits[[nm]](dd, aa)), error = function(e) {cat("FIT ERR", conditionMessage(e), "\n"); NULL})
  if(is.null(m)) next
  r = rowOf(m, dd)
  cat(paste0("  ", names(r), ": ", r), sep = "\n")
}
# phylolm
cat("\n## phylo\n")
for(case in c("omit", "exclude")){
  tree = ape::rtree(60); set.seed(2)
  ph = data.frame(x = rnorm(60), row.names = tree$tip.label); ph$y = ph$x + phylolm::rTrait(1, tree); ph$x[c(3, 7)] = NA
  cat(case, tr({m = suppressWarnings(if(case == "omit") phylolm(y ~ x, data = ph, phy = tree) else phylolm(y ~ x, data = ph, phy = tree, na.action = na.exclude)); s = simulateResiduals(m); paste(length(s$scaledResiduals), sum(is.na(s$scaledResiduals)))}), "\n")
}
# NA response in createDHARMa
cat("\n## createDHARMa NA response\n")
d = d0; y = d$yp; y[1:10] = NA; mu = exp(1 + .5 * d$x)
sim = replicate(250, rpois(n, mu))
for(meth in c("PIT", "traditional")){
s = suppressMessages(createDHARMa(sim, y, mu, integerResponse = TRUE, method = meth))
r = c(n = tr(paste(s$nObs, sum(is.na(s$scaledResiduals)))), uniformity = tr(pv(testUniformity(s, plot = FALSE))), uniformityPlot = tr(pv(testUniformity(s))), dispersion = tr(pv(testDispersion(s, plot = FALSE))),
  outliers = tr(pv(testOutliers(s, plot = FALSE))), boot = tr(pv(testOutliers(s, type = "bootstrap", plot = FALSE))), zero = tr(pv(testZeroInflation(s, plot = FALSE))), quantiles = tr(pv(testQuantiles(s, plot = FALSE))),
  plot = tr({plot(s); "ok"}), resid = tr({plotResiduals(s, d$z); "ok"}), catNoPlot = tr(testCategorical(s, d$cat, plot = FALSE)$uniformity$p.value), cat = tr(testCategorical(s, d$cat)$uniformity$p.value),
  temporal = tr(pv(testTemporalAutocorrelation(s, d$time, plot = FALSE))), spatial = tr(pv(testSpatialAutocorrelation(s, d$sx, d$sy, plot = FALSE))), spatialPlot = tr(pv(testSpatialAutocorrelation(s, d$sx, d$sy))),
  recalc = tr({r = recalculateResiduals(s, d$g); paste(length(r$scaledResiduals), sum(is.na(r$scaledResiduals)))}), sel = tr({r = recalculateResiduals(s, sel = 11:200); paste(length(r$scaledResiduals), sum(is.na(r$scaledResiduals)))}),
  hist = tr({hist(s); "ok"}), rotEst = tr({r = createDHARMa(sim[1:20, ], y[1:20], mu[1:20], rotation = "estimated"); sum(is.na(r$scaledResiduals))}))
cat(meth, paste0("  ", names(r), ": ", r), sep = "\n")
}
