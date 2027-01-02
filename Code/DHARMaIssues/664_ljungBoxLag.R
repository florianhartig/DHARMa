# Issue #664: default number of lags of testTemporalAutocorrelation(type = "Ljung-Box")
#
# Question: how often does the test reject for independent residuals in short series?
# Options: 10 lags for any length (n - 1 if n <= 10), or min(10, floor(n / 5)) lags.
# Result (R 4.6.2, 20000 data sets per n, rejection rates at 5 %):
#
#   n                      8    10    15    20    30    50   100
#   10 lags              7.6   9.3  10.1  10.2   8.8   7.3   6.1
#   min(10, floor(n/5))  6.4   5.4   6.7   6.7   7.1   7.3   6.1
#
# Decision: min(10, floor(n / 5)). The rates are closer to 5 %, and the number of lags is always
# smaller than n. The test remains slightly too liberal, because the chi-squared distribution
# of the statistic is an approximation.

set.seed(1)
sizes = c(8, 10, 15, 20, 30, 50, 100)
rates = sapply(sizes, function(n) rowMeans(replicate(20000, {
  u = runif(n)
  c(lag10 = Box.test(u, lag = min(10, n - 1), type = "Ljung-Box")$p.value,
    default = Box.test(u, lag = max(min(10, floor(n / 5)), 1), type = "Ljung-Box")$p.value)
}) < 0.05))
colnames(rates) = sizes
print(round(100 * rates, 1))
