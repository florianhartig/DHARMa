# glmmTMB: random effects in ziformula and dispformula in conditional simulations (#700)
#
# Rejection rates (p < 0.05, in %) of DHARMa tests for correct models with random
# intercepts in the zero-inflation or dispersion model. Results: 700.md
#
# Usage: Rscript 700.R [cores] [library with the DHARMa version to test] [pattern to select settings, e.g. "400 x 6 zi"]
# Seeds: 1 to nRep per setting (100 for 400 groups; testDispersion(type = "partialRefit"): 1 to nRefit).
# The last two parts (rr(), equalto()) are short checks that run for any pattern.
# About 30 minutes with 8 cores, without the settings with 400 groups (to leave them out: pattern "^[^4]").

args <- commandArgs(TRUE)
cores <- if (length(args) > 0) as.integer(args[1]) else 1
libDir <- if (length(args) > 1) args[2] else NULL
pattern <- if (length(args) > 2) args[3] else "."
nRep <- 300
nRefit <- 60

one <- function(seed, model, sdRE, nGroups, nPerGroup, simulateREs, refit) {
  set.seed(seed)
  n <- nGroups * nPerGroup
  d <- data.frame(g = factor(rep(seq_len(nGroups), each = nPerGroup)), x = rnorm(n))
  re <- rnorm(nGroups, sd = sdRE)[d$g]
  mu <- 1 + 0.3 * d$x
  p <- function(x) x$p.value
  tryCatch({
    m <- suppressWarnings(switch(model,
      cond = { # random intercept in the conditional model, for comparison
        d$y <- rpois(n, exp(mu + re))
        glmmTMB::glmmTMB(y ~ x + (1 | g), family = poisson, data = d)
      },
      zi = {
        d$y <- rpois(n, exp(mu)) * rbinom(n, 1, plogis(0.5 - re))
        glmmTMB::glmmTMB(y ~ x, ziformula = ~ 1 + (1 | g), family = poisson, data = d)
      },
      dispEnv = { # as disp, but the predictor varies only between groups
        d$x <- rnorm(nGroups)[d$g]
        d$y <- rnorm(n, 1 + 0.3 * d$x, exp(re))
        glmmTMB::glmmTMB(y ~ x, dispformula = ~ 1 + (1 | g), data = d)
      },
      disp = {
        d$y <- rnorm(n, mu, exp(re))
        glmmTMB::glmmTMB(y ~ x, dispformula = ~ 1 + (1 | g), data = d)
      }))
    res <- DHARMa::simulateResiduals(m, seed = seed + 1e5, simulateREs = simulateREs)
    r <- residuals(res)
    c(groups = if (!grepl("disp", model)) p(kruskal.test(r, d$g)) else p(fligner.test(r, d$g)),
      uniformity = p(DHARMa::testUniformity(res, plot = FALSE)),
      dispersion = p(DHARMa::testDispersion(res, plot = FALSE)),
      dispGreater = p(DHARMa::testDispersion(res, plot = FALSE, alternative = "greater")),
      outliers = p(DHARMa::testOutliers(res, plot = FALSE)),
      zeroInfl = if (!grepl("disp", model)) p(DHARMa::testZeroInflation(res, plot = FALSE)) else NA,
      quantiles = if (model == "dispEnv") p(DHARMa::testQuantiles(res, plot = FALSE)) else NA,
      partialRefit = if (refit && seed <= nRefit) p(DHARMa::testDispersion(res, plot = FALSE, type = "partialRefit")) else NA)
  }, error = function(e) rep(NA_real_, 8))
}

cl <- parallel::makePSOCKcluster(cores)
parallel::clusterExport(cl, c("libDir", "nRefit"))
invisible(parallel::clusterEvalQ(cl, {
  .libPaths(c(libDir, .libPaths()))
  options(glmmTMB.cores = 1)
}))
sizes <- c("100 x 6", "50 x 12", "30 x 20", "15 x 40", "100 x 40", "400 x 6", "400 x 12", "400 x 40")
settings <- rbind(
  expand.grid(size = sizes, sdRE = c(0.3, 0.7), model = "disp", stringsAsFactors = FALSE),
  expand.grid(size = c("15 x 40", "30 x 20", "100 x 6", "100 x 40"), sdRE = 0.7, model = "dispEnv", stringsAsFactors = FALSE),
  expand.grid(size = sizes, sdRE = 1, model = c("zi", "cond"), stringsAsFactors = FALSE))
settings <- settings[grepl(pattern, paste(settings$size, settings$model)), ]
settings <- merge(settings, data.frame(simulateREs = c("conditional", "unconditional")))
out <- NULL
for (i in seq_len(nrow(settings))) {
  s <- settings[i, ]
  size <- as.integer(strsplit(s$size, " x ")[[1]])
  refit <- s$simulateREs == "conditional" && s$size %in% c("100 x 6", "15 x 40") && s$sdRE > 0.5
  p <- do.call(cbind, parallel::parLapplyLB(cl, seq_len(if (size[1] == 400) 100 else nRep), one, s$model, s$sdRE, size[1], size[2], s$simulateREs, refit))
  out <- rbind(out, data.frame(s, as.list(round(100 * rowMeans(p < 0.05, na.rm = TRUE), 1)), fits = sum(!is.na(p[2, ])), row.names = NULL))
}
options(width = 200)
print(out, row.names = FALSE)
cat("DHARMa", unlist(parallel::clusterEvalQ(cl[1], paste(packageVersion("DHARMa"), dirname(find.package("DHARMa")), "glmmTMB", packageVersion("glmmTMB")))), R.version.string, "\n")
parallel::stopCluster(cl)

# rr() in the conditional model of a correct Gaussian model: p-values of testDispersion() for three data sets
suppressMessages(for (seed in 1:3) {
  library(DHARMa, lib.loc = c(libDir, .libPaths()))
  set.seed(seed)
  d <- expand.grid(rep = 1:5, t = factor(1:4), g = factor(1:40))
  d$y <- rnorm(nrow(d), 1 + rnorm(40)[d$g] * c(1, 0.8, -0.6, 0.5)[d$t], 0.5)
  m <- glmmTMB::glmmTMB(y ~ t + rr(t + 0 | g, 1), data = d)
  cat("rr:", testDispersion(simulateResiduals(m), plot = FALSE)$p.value, "\n")
})
# equalto() in a meta-analysis (known sampling error V, random study effects), 20 correct models:
# number of p-values < 0.05 for differences between studies. The sampling error is re-simulated in
# both cases, the study effects only in unconditional simulations.
meta <- sapply(1:20, function(seed) {
  set.seed(seed)
  v <- runif(100, 0.1, 0.5)
  d <- data.frame(study = factor(rep(1:20, each = 5)), obs = factor(1:100), h = 1, x = rnorm(100))
  d$y <- 0.3 * d$x + rnorm(20)[d$study] + rnorm(100, sd = sqrt(v))
  V <- diag(v)
  dimnames(V) <- list(1:100, 1:100)
  m <- suppressWarnings(glmmTMB::glmmTMB(y ~ x + (1 | study) + equalto(0 + obs | h, V), dispformula = ~0, data = d))
  sapply(c(conditional = "conditional", unconditional = "unconditional"), function(s)
    kruskal.test(residuals(DHARMa::simulateResiduals(m, simulateREs = s)), d$study)$p.value)
})
cat("equalto:\n")
print(rowSums(meta < 0.05))
