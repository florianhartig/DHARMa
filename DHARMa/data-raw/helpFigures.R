# Figures of the help pages (#185, #672)
#
# Draws the PNG files in man/figures/ that the help pages include:
# - testQuantiles.png (?testQuantiles): the two parts of the quantile test for
#   the 0.25 quantile, with simulated residuals whose spread increases along the
#   predictor.
# - residualCalculation.png (?getQuantile): how a residual is calculated from the
#   simulations; drawn with the code of chunk residualCalculation of the vignette
#   DHARMa.Rmd, so that both figures stay the same.
# - plotDHARMa.png (?plot.DHARMa): the standard residual plot with numbered
#   elements, which the help text explains.
#
# Run from the package folder (DHARMa/) with the development version loaded,
# e.g. pkgload::load_all("."); last run with R 4.6.2 and DHARMa 0.6.0. Base R
# graphics; fixed seeds. data-raw/ is excluded from the package build.
# The committed PNGs were then compressed losslessly (Python, Pillow:
# Image.open(f).save(f, optimize=True)), which makes them about 15% smaller.

# ?testQuantiles: the two parts of the quantile test
set.seed(1)
n = 200
q = 0.25
x = sort(runif(n))
res = pnorm(qnorm(runif(n)) * (0.5 + 1.2 * x)) # spread increases with x
below = res <= q
signal = "red"

png("man/figures/testQuantiles.png", width = 1200, height = 413, res = 114) # small file size
par(mfrow = c(1, 3), mar = c(4, 4, 3.5, 1), oma = c(0, 0, 0, 0), cex.main = 1.05)

# 1. level part
plot(x, res, pch = ifelse(below, 16, 1), col = ifelse(below, signal, "grey40"), cex = 0.8,
     xlab = "Predictor", ylab = "Residual", ylim = c(0, 1), las = 1,
     main = "1. Level part\nIs the share of residuals <= q equal to q?")
abline(h = q, lty = 2)
legend("topleft", bty = "n", cex = 0.9,
       legend = c(paste0("q = ", q), paste0("share <= q: ", round(mean(below), 2))))

# 2. shape part
fit = fitted(lm(below ~ poly(x, 2)))
plot(x, below + runif(n, -0.04, 0.04), pch = 16, cex = 0.6, col = ifelse(below, signal, "grey40"),
     xlab = "Predictor", ylab = "Indicator residual <= q", ylim = c(-0.1, 1.1), las = 1, yaxt = "n",
     main = "2. Shape part\nDoes this share change along the predictor?")
axis(2, at = c(0, q, 1), las = 1)
abline(h = q, lty = 2)
lines(x, fit, lwd = 2)
legend(0, 0.85, bty = "n", cex = 0.9, lty = c(2, 1), lwd = c(1, 2),
       legend = c("expected share q", "polynomial fit (the test uses degrees 1 to 10)"))

# 3. combination
plot.new()
title(main = "3. Combination\n(per quantile and for all quantiles)")
box3 = function(x, y, label, w = 0.36, h = 0.12, col = "grey95"){
  rect(x - w, y - h, x + w, y + h, col = col, border = "grey30")
  text(x, y, label, cex = 0.95)
}
box3(0.26, 0.85, "p-value of\nlevel part", w = 0.2)
box3(0.74, 0.85, "p-value of\nshape part", w = 0.2)
arrows(c(0.26, 0.74), 0.72, 0.5, 0.6, length = 0.08)
box3(0.5, 0.48, "p = min(1, 2 * smaller p-value)\n(Bonferroni)", w = 0.45)
arrows(0.5, 0.35, 0.5, 0.27, length = 0.08)
box3(0.5, 0.13, "Line red in the plot if its own p\nand the overall p are < 0.05", w = 0.45)
dev.off()

# ?getQuantile: residual calculation, as in the vignette (fixed values, no random numbers)
png("man/figures/residualCalculation.png", width = 800, height = 720, res = 96)
rmd = readLines("vignettes/DHARMa.Rmd")
start = grep("^```\\{r residualCalculation", rmd)
end = start + grep("^```$", rmd[-(1:start)])[1]
eval(parse(text = rmd[(start + 1):(end - 1)]))
dev.off()

# ?plot.DHARMa: standard residual plot with numbered elements: an overdispersed Poisson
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

png("man/figures/plotDHARMa.png", width = 1000, height = 520, res = 96)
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
