# Issue #664: rotated residuals of integer responses, calibration with known parameters
#
# Question: how should ties of counts be handled in the rotation? The rotation subtracts a weighted mean of the preceding
# observations, which breaks the ties between observed and simulated counts, but not at random (e.g. after high values, the
# observation is ranked low among its ties). getQuantile() therefore adds U(-0.5, 0.5) to integer responses before the
# rotation, and the variance of this noise (1/12) to the diagonal of a supplied covariance matrix.
#
# Run from the repository root, for each version installed in its own library:
#   Rscript Code/DHARMaIssues/664_rotationTies.R <library> <data sets> <workers> <output csv>
# Correct model = observed and simulated data from the same process: log-normal (binary: threshold) latent AR1 process with SD
# sd and lag-1 correlation phi, exact covariance of the response. phiObs differs from phi: wrong model (power).
#
# Results (run 2027-01-01, 1000 data sets per setting, standard error 0.7 at 5 %; R 4.6.2 on macOS, 10 minutes with 4 workers per version).
# Rejected at 5 % by testTemporalAutocorrelation() / testUniformity(), rotation with the exact covariance; "before" = e77954b (0.5.1 is the same):
#
#                                 n = 100                      n = 300
#   mean  sd   phi          before      noise            before      noise
# Poisson
#   0.2   0.3  0.3        22.1 / 16.0   4.7 /  4.3     35.4 / 15.5   5.6 /  4.6
#   0.2   1    0.9        54.8 / 45.9  10.3 /  3.1     86.9 / 50.3  17.3 /  1.9
#   1     0.3  0.3        55.7 /  1.7   4.6 /  4.3     97.0 /  1.0   4.8 /  5.2
#   1     0.3  0.9         6.8 /  4.5   4.8 /  3.6      8.9 /  5.1   5.7 /  5.4
#   1     1    0.3        27.1 /  2.6   8.1 /  3.9     65.4 /  2.6  18.5 /  3.4
#   1     1    0.6        15.2 /  3.7  18.1 /  3.5     35.8 /  3.8  43.0 /  2.9
#   1     1    0.9        17.2 / 11.1  22.4 /  6.2     31.3 / 12.4  44.4 /  6.3
#   5     0.3  0.3         5.6 /  4.4   4.7 /  4.7      6.0 /  4.4   5.1 /  4.2
#   5     1    0.9        27.5 / 11.2  28.0 / 11.3     55.9 / 13.7  54.7 / 13.1
#   50    1    0.9        10.0 / 17.4  10.3 / 18.0     15.4 / 20.2  15.5 / 19.8
# negative binomial (size 1)
#   1     0.3  0.3        52.3 /  0.8   5.3 /  4.9     95.4 /  1.6   5.9 /  4.9
# binary (p = 0.5)
#         1    0.3        11.0 /  2.1   4.4 /  5.5     31.2 /  2.6   4.8 /  5.6
#         1    0.9        96.8 / 69.8   6.9 / 10.5      100 / 70.4   6.0 / 10.2
#
# - Poisson with phi = 0 and Gaussian: 3-7 % before and with noise (Gaussian residuals do not change).
# - rotation = "estimated", n = 50: with 5000 simulations, Poisson (mean 1, phi 0.3) 10.1 (sd 0.3) and 15.5 (sd 1) before, 5.6 and 7.3 with noise, binary
#   20.4 before, 4.9 with noise. With 250 simulations, 5-9 before, 5-7 with noise: the noise of the estimated covariance hid the problem.
# - Remaining errors: with a large variance and strong correlation, the rotated values are uncorrelated but not independent. Breaking ties does not
#   change this; for a mean of 1, sd 1 and phi 0.6-0.9 the rate of the temporal test even increases, because the two errors had opposite signs.
# - Wrong models (phi 0.3 instead of 0.9 and 0.9 instead of 0): power similar to before, except testUniformity() for a mean of 1 (phi 0.9
#   instead of 0: 60 % before, 30 % with noise).
# - pool: means of counts still have non-integer ties (mean 1: 20-32 % before and with noise); use sums.
#
# Conclusion: noise for integer responses, in all types of rotation (help of getQuantile()). Integers are detected from the data, because
# createDHARMa() does not detect them. Not done: noise for ties at other values (its width would depend on the data); smaller noise (it would not
# break the ties at random, because the rotated values of tied counts differ by more than the noise).

a = commandArgs(TRUE); lib = a[1]; nData = as.integer(a[2]); workers = as.integer(a[3]); out = a[4]
Sys.setenv(OMP_NUM_THREADS = "1")

one = function(seed, s) with(s, {
  set.seed(seed)
  n = n * pool   # pool > 1: means of pool neighbouring observations (ties at non-integer values)
  R = function(phi) phi^abs(outer(1:n, 1:n, "-"))
  latent = function(k, phi) crossprod(chol(sd^2 * R(phi) + diag(1e-10, n)), matrix(rnorm(n * k), n))
  draw = function(k, phi){ z = latent(k, phi); m = exp(log(mu) - sd^2 / 2 + z)
    matrix(switch(family, poisson = rpois(n * k, m), nbinom = rnbinom(n * k, mu = m, size = 1),
                  binary = as.numeric(z > 0), gaussian = mu + z + rnorm(n * k)), n) }
  C = sd^2 * R(phi)
  V = switch(family, poisson = mu^2 * (exp(C) - 1) + diag(mu, n), nbinom = mu^2 * (exp(C) - 1) + diag(mu + mu^2 * exp(sd^2), n),
             binary = asin(R(phi)) / (2 * pi), gaussian = C + diag(n))
  y = draw(1, phiObs); sims = draw(nSim, phi)
  if(pool > 1){ A = t(model.matrix(~ factor(rep(1:(n / pool), each = pool)) - 1)) / pool
    y = A %*% y; sims = A %*% sims; V = A %*% V %*% t(A); n = n / pool }
  res = suppressMessages(DHARMa::createDHARMa(sims, as.vector(y), rotation = if(rotation == "matrix") V else "estimated", seed = FALSE))
  r = residuals(res)
  c(temporal = DHARMa::testTemporalAutocorrelation(res, time = 1:n, plot = FALSE)$p.value,
    uniformity = suppressWarnings(DHARMa::testUniformity(res, plot = FALSE)$p.value),
    outliers = suppressMessages(DHARMa::testOutliers(res, plot = FALSE, type = "binomial")$p.value), r1 = cor(r[-1], r[-n]))
})

setting = function(family, n, mu, sd, phi, phiObs = phi, rotation = "matrix", nSim = 250, pool = 1)
  expand.grid(family = family, n = n, mu = mu, sd = sd, phi = phi, phiObs = phiObs, rotation = rotation, nSim = nSim, pool = pool, stringsAsFactors = FALSE)
settings = rbind(
  do.call(rbind, lapply(c(0, 0.3, 0.6, 0.9), function(phi) setting("poisson", c(100, 300), c(0.2, 1, 5, 50), c(0.3, 1), phi))),
  do.call(rbind, lapply(c(0.3, 0.9), function(phi) rbind(setting("nbinom", c(100, 300), c(1, 5), 0.3, phi), setting(c("binary", "gaussian"), c(100, 300), 1, 1, phi)))),
  setting("poisson", 50, c(1, 5), c(0.3, 1), 0.3, rotation = "estimated", nSim = c(250, 1000, 5000)),
  setting(c("binary", "gaussian"), 50, 1, 1, 0.3, rotation = "estimated", nSim = c(250, 5000)),
  setting("poisson", 100, c(1, 5), 0.3, 0.3, pool = c(2, 5)),
  # wrong model: too weak or too strong autocorrelation
  setting(c("poisson", "gaussian"), 100, c(1, 5, 50), 1, 0.3, phiObs = 0.9), setting(c("poisson", "gaussian"), 100, c(1, 5, 50), 1, 0.9, phiObs = 0))

cl = parallel::makeCluster(workers)
invisible(parallel::clusterCall(cl, function(lib) { Sys.setenv(OMP_NUM_THREADS = "1"); library(DHARMa, lib.loc = lib); NULL }, lib))
parallel::clusterExport(cl, "one")
res = lapply(seq_len(nrow(settings)), function(i){
  p = do.call(rbind, parallel::parLapplyLB(cl, seq_len(nData), function(seed, s) one(seed, s), s = settings[i, ]))
  cbind(settings[i, ], round(100 * t(colMeans(p[, 1:3] <= 0.05)), 1), r1 = round(mean(p[, 4]), 3))
})
parallel::stopCluster(cl)
res = do.call(rbind, res)
write.csv(res, out, row.names = FALSE)
options(width = 200); print(res, row.names = FALSE); print(sessionInfo())
