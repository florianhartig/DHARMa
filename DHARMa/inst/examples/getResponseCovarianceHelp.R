\donttest{
if (requireNamespace("glmmTMB", quietly = TRUE)) {
library(glmmTMB)

# temporal autocorrelation: 4 time series with 50 time steps
set.seed(1)
d = data.frame(group = factor(rep(1:4, each = 50)), time = factor(rep(1:50, 4)),
               x = runif(200))
latent = unlist(lapply(1:4, function(i) arima.sim(list(ar = 0.7), 50, sd = sqrt(1 - 0.7^2))))
d$y = rpois(200, exp(1 + d$x + latent))
fit = glmmTMB(y ~ x + ar1(time + 0 | group), family = poisson, data = d)

# unconditional simulations, rotated with the fitted covariance of the response
res = simulateResiduals(fit, simulateREs = "unconditional", rotation = "fitted")
# rotated residuals of different series are uncorrelated, so one test over
# all 200 residuals (unique time values) is possible; see the vignette for
# per-series tests
testTemporalAutocorrelation(res, time = 1:200)

# the same with the matrix
V = getResponseCovariance(fit)
res = simulateResiduals(fit, simulateREs = "unconditional", rotation = V)
}
}
