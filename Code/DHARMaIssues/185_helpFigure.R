# ISSUE 185: figure for the help of testQuantiles() (PR #654)
#
# Draws DHARMa/man/figures/testQuantiles.png, which illustrates the two parts of
# the quantile test for the 0.25 quantile with simulated residuals whose spread
# increases along the predictor. Only base R graphics; fixed seed. Run from the
# repository root with R >= 4.0.

set.seed(1)
n = 200
q = 0.25
x = sort(runif(n))
res = pnorm(qnorm(runif(n)) * (0.5 + 1.2 * x)) # spread increases with x
below = res <= q
signal = "red"

png("DHARMa/man/figures/testQuantiles.png", width = 1200, height = 413, res = 114) # small file size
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
