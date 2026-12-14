# ISSUE 672: figures for the help pages
#
# Draws into DHARMa/man/figures/:
# - residualCalculation.png (?getQuantile): how a residual is calculated from the
#   simulations; drawn with the code of chunk residualCalculation of the vignette
#   DHARMa.Rmd, so that both figures stay the same.
# - plotDHARMa.png (?plot.DHARMa): the standard residual plot with numbered
#   elements, which the help text explains.
# The figure of ?testQuantiles is drawn by 185_helpFigure.R.
#
# Run from the repository root with R 4.6.2 and the development version of DHARMa
# (0.6.0) loaded, e.g. via pkgload::load_all("DHARMa"). Base R graphics; fixed seed.

# residual calculation, as in the vignette (fixed values, no random numbers)
png("DHARMa/man/figures/residualCalculation.png", width = 800, height = 720, res = 96)
rmd = readLines("DHARMa/vignettes/DHARMa.Rmd")
start = grep("^```\\{r residualCalculation", rmd)
end = start + grep("^```$", rmd[-(1:start)])[1]
eval(parse(text = rmd[(start + 1):(end - 1)]))
dev.off()

# standard residual plot with numbered elements: an overdispersed Poisson
# response with a quadratic effect, fitted by a Poisson GLM without the quadratic
# term; with this seed, only the quantile test is significant
set.seed(4)
testData = createData(sampleSize = 250, fixedEffects = 1, quadraticFixedEffects = -1.5,
                      overdispersion = 0.3, randomEffectVariance = 0, family = poisson())
fittedModel = glm(observedResponse ~ Environment1, family = "poisson", data = testData)
res = simulateResiduals(fittedModel)

# numbered label at (x, y), optionally with an arrow to the element at 'to'
label = function(x, y, n, to = NULL){
  if(!is.null(to)) arrows(x, y, to[1], to[2], length = 0.07, lwd = 1.5, xpd = NA)
  points(x, y, pch = 21, cex = 2.8, bg = "white", col = "black", lwd = 1.5, xpd = NA)
  text(x, y, n, font = 2, cex = 0.9, xpd = NA)
}

# positions of the outliers in the residual plot (predictions rank transformed to 0-1)
pred = rank(res$fittedPredictedResponse, ties.method = "average")
pred = (pred - min(pred)) / (max(pred) - min(pred))
out = outliers(res)

png("DHARMa/man/figures/plotDHARMa.png", width = 1000, height = 520, res = 96)
# same layout as plot.DHARMa(), which calls plotQQunif() and plotResiduals()
oldPar = par(mfrow = c(1, 2), oma = c(0, 1, 2, 1))
plotQQunif(res)
label(0.66, 0.30, 1, to = c(0.52, 0.47))  # residuals: observed vs. expected quantiles
label(0.30, 0.55, 2, to = c(0.44, 0.45))  # 1:1 line
label(-0.03, 0.88, 3)                     # test results
label(0.44, 0.07, 3)
plotResiduals(res)
label(0.20, 0.95, 4, to = c(pred[order(abs(pred - 0.2))[1]], res$scaledResiduals[order(abs(pred - 0.2))[1]]))
label(1.06, 0.60, 5)                      # fitted quantile lines (red if the test is significant)
label(1.06, 0.25, 6)                      # expected quantiles 0.25, 0.5, 0.75 (dashed)
for(i in out) label(pred[i] + 0.09, res$scaledResiduals[i] + ifelse(res$scaledResiduals[i] > 0.5, 0.08, 0.12), 7, to = c(pred[i], res$scaledResiduals[i]))
label(-0.04, 1.17, 8)                     # combined quantile test
mtext("DHARMa residual", outer = TRUE)
par(oldPar)
dev.off()
