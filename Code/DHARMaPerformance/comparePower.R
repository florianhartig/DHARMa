# Comparison of tests, or of versions of a test, at equal rates of significant results for correct models (size-power curves)
#
# A test with more power is not necessarily better: it may be significant more often in all models, also in correct ones. This script therefore
# compares the power at the same error rate, for all error rates up to 20 %. "Error rate" means here: rate of significant results for correct models.
#   1. Simulate data from a correct and from a misspecified model and save the p-values of all tests, on the same data sets for all tests.
#   2. For each test, use the 5 % quantile of its p-values for the correct model as threshold, instead of 0.05. The power with this threshold is the
#      size-adjusted power. The thresholds for all error rates together give the size-power curve (= ROC curve). The higher curve is better.
# Method: Davidson & MacKinnon (1998), doi:10.1111/1467-9957.00086, section 6.
#
# Output and interpretation: two separate measures, because changing the threshold changes the first, but not the second
#   - calibration (error): % significant at 0.05 for the correct model, should be close to 5 %; lower is not better, because it costs power.
#   - size-adjusted power (power): power at an error rate of 5 %, i.e. how well the test separates the two models.
#   - flagged: % significant at 0.05 for the misspecified model, i.e. the power that users get. It results from both measures.
#   - auc: area under the curve, 0.5 = no separation on average. Additional information that does not depend on a threshold, but it includes error
#     rates that are too high to be relevant, and it can hide that curves cross.
#   - result: "better" or "worse" if the power differs by more than 3 standard errors and 2 percentage points at an error rate of 1, 2, 5, 10, 15
#     or 20 % (column at), "curves cross" if it also differs by more than 2 points in the other direction at another rate, "no power" if no test
#     has twice as much power as the error rate of 5 %, even if the curves differ at higher rates. "no clear difference" does not
#     mean that the tests are equal: with 100 or 200 data sets, only large differences are found. About 1 to 5 % of the comparisons of equally good tests are "better" or "worse" by chance.
#   - common threshold (only use 1): one threshold for all models, with a mean error rate of 5 %. If the error rates of the models still differ
#     much more than by chance (1 to 10 % for a perfect test with 100 data sets and 33 models, 4 to 7 % with 1000;
#     tests with a direction, see use 1: mean 2.5 %, 0 to 6 and 1.5 to 4 %), another threshold cannot correct the test.
#   - Do not compare tests by the difference of flagged and error: like the power at 0.05, it depends on the calibration.
# The models are fitted, so correct models can be flagged because of real deviations of the fit (see STATISTICAL_PRINCIPLES.md). "Worse" then only
# means that the test separates these two models less well, not that it is wrong. The result depends on the correct model: it should differ from
# the misspecified one only in the problem (calibrationCheck.R: same parameters; the correct model closest to the misspecified data would be better).
#
# Use 1: results of calibrationCheck.R, the last version is compared with the others
#   Rscript Code/DHARMaPerformance/comparePower.R <calibrationCheck.rds> [output folder] [tests] [settings] (regular expressions, default all)
#   Writes comparePower.csv and comparePower.pdf (curves) and prints an overview. Each misspecified setting is compared with the correct setting
#   with the same model, size and parameters; misspecified settings without one are listed. Tests with a direction (dispersion, zeros, outliers):
#   only results in the direction of the problem count, with half of the error rates (2.5 instead of 5 %).
# Use 2: other simulations
#   source("Code/DHARMaPerformance/comparePower.R")
#   comparePower(correct, wrong) # p-values, one row per data set and one column per test; the last column is compared with the others
#   plotPower(correct, wrong)

errorRates = c(0.05, 0.01, 0.02, 0.1, 0.15, 0.2) # the first one is used for the output

# power of a test if the threshold is the quantile of the p-values of the correct model; of p-values equal to the threshold, only the share needed
# to reach the error rate is significant
powerAt = function(correct, wrong, rate = errorRates){
  correct = sort(correct); wrong = sort(wrong)
  threshold = correct[pmax(ceiling(rate * length(correct) - 1e-9), 1)]
  below = function(x) findInterval(threshold, x, left.open = TRUE) / length(x)
  equal = function(x) findInterval(threshold, x) / length(x) - below(x)
  below(wrong) + equal(wrong) * (rate - below(correct)) / equal(correct)
}

auc = function(correct, wrong) 1 - (mean(rank(c(wrong, correct))[seq_along(wrong)]) - (length(wrong) + 1) / 2) / length(correct)

completeRows = function(x) { x = as.matrix(x); x[complete.cases(x), , drop = FALSE] } # all tests on the same data sets

comparePower = function(correct, wrong, rates = errorRates, nBoot = 200){
  stopifnot(identical(colnames(correct), colnames(wrong)), NCOL(correct) == NCOL(wrong), NCOL(correct) > 1)
  missing = max(colMeans(is.na(correct)), colMeans(is.na(wrong)))
  correct = completeRows(correct); wrong = completeRows(wrong); last = ncol(correct)
  if(min(nrow(correct), nrow(wrong)) < 50) stop("at least 50 data sets without missing values are needed")
  curves = function(i, j) sapply(seq_len(last), function(t) powerAt(correct[i, t], wrong[j, t], rates))
  power = curves(TRUE, TRUE)
  boot = replicate(nBoot, curves(sample(nrow(correct), replace = TRUE), sample(nrow(wrong), replace = TRUE))) # same data sets for all tests (paired)
  names = if(is.null(colnames(correct))) paste("test", seq_len(last)) else colnames(correct)
  do.call(rbind, lapply(seq_len(last - 1), function(t){
    difference = power[, last] - power[, t]
    se = apply(boot[, last, ] - boot[, t, ], 1, sd)
    clear = abs(difference) > pmax(3 * se, 0.02) # as in calibrationCheck.R
    direction = sign(difference[clear])
    result = if(max(power[1, c(t, last)]) < 2 * rates[1]) "no power" else if(!any(clear)) "no clear difference" else
      if(any(difference * direction[1] < -0.02)) "curves cross" else if(direction[1] > 0) "better" else "worse"
    percent = function(x) round(100 * x, 1)
    data.frame(new = names[last], old = names[t], errorNew = percent(mean(correct[, last] < 0.05)), errorOld = percent(mean(correct[, t] < 0.05)),
      flaggedNew = percent(mean(wrong[, last] < 0.05)), flaggedOld = percent(mean(wrong[, t] < 0.05)),
      powerNew = percent(power[1, last]), powerOld = percent(power[1, t]), se = percent(se[1]),
      aucNew = round(auc(correct[, last], wrong[, last]), 2), aucOld = round(auc(correct[, t], wrong[, t]), 2),
      result = result, at = paste(sort(100 * rates[clear]), collapse = " "), nCorrect = nrow(correct), nWrong = nrow(wrong), missing = percent(missing))
  }))
}

plotPower = function(correct, wrong, main = "", rate = errorRates[1]){
  names = if(is.null(colnames(correct))) paste("test", seq_len(ncol(correct))) else colnames(correct)
  correct = completeRows(correct); wrong = completeRows(wrong); x = seq(0.005, 1, 0.005); col = seq_len(ncol(correct))
  matplot(c(0, x), rbind(0, sapply(col, function(t) powerAt(correct[, t], wrong[, t], x))), type = "l", lty = 1, lwd = 2, col = col, xlim = 0:1, ylim = 0:1,
    main = main, cex.main = 0.8, xlab = "significant, correct model", ylab = "significant, misspecified model")
  abline(0, 1, v = rate, lty = 3, col = "grey50")
  points(colMeans(correct < 0.05), colMeans(wrong < 0.05), pch = 19, col = col)
  legend("bottomright", names, col = col, lty = 1, lwd = 2, pch = 19, bty = "n", cex = 0.8, title = "point: threshold 0.05")
}

# one threshold for all models: correct, wrong = lists with the p-values of one test, one element per model
commonThreshold = function(correct, wrong, rate = errorRates[1]){
  p = unlist(correct, use.names = FALSE); weight = rep(1 / lengths(correct), lengths(correct)) / length(correct)
  threshold = sort(p)[which(cumsum(weight[order(p)]) >= rate - 1e-9)[1]]
  share = (rate - sum(weight[p < threshold])) / sum(weight[p == threshold]) # as in powerAt()
  significant = function(x) 100 * sapply(x, function(p) mean(p < threshold) + share * mean(p == threshold))
  data.frame(threshold = signif(threshold, 2), power = round(mean(significant(wrong)), 1), minError = round(min(significant(correct)), 1),
    maxError = round(max(significant(correct)), 1), models = length(wrong), minData = min(lengths(correct)), 
    note = if(threshold == 0) "error rate not attainable, too many p = 0" else if(threshold >= 1) "error rate only attainable with p = 1" else "")
}

# ---- use 1: results of calibrationCheck.R ----

if(sys.nframe() == 0){
  args = commandArgs(TRUE)
  arg = function(i, default) if(length(args) >= i) args[i] else default
  if(!length(args)) stop("path of calibrationCheck.rds is missing")
  outDir = arg(2, dirname(args[1])); dir.create(outDir, showWarnings = FALSE, recursive = TRUE)
  r = readRDS(args[1]); settings = r$settings; versions = r$versions; last = length(versions)
  index = sapply(r$results, `[[`, "setting")
  dataSet = sapply(r$results, `[[`, "data")
  values = simplify2array(lapply(r$results, `[[`, "out")) # version x statistic x data set
  model = do.call(paste, settings[c("package", "type", "family", "G", "m", "b0", "sd", "simulateREs")])
  label = with(settings, paste0(trimws(paste(package, type, family)), " ", G, "x", m, ifelse(b0 == 0, "", paste0(" b0=", b0)), " [", wrong, "]"))
  allWrong = intersect(which(settings$wrong != "none"), index)
  allWrong = allWrong[grepl(arg(4, ""), label[allWrong])]
  allCorrect = intersect(which(settings$wrong == "none"), index)
  partner = allCorrect[match(model[allWrong], model[allCorrect])]
  # tests with a direction and the expected values of their statistics, as in calibrationCheck.R
  center = c(dispersion = "dispersion", partialRefit = "partialRefit", zeros = "zeros", outliers = "outliers")
  tests = sub("^p[.]", "", grep("^p[.]", dimnames(values)[[2]], value = TRUE))
  tests = grep(arg(3, ""), tests, value = TRUE)
  if(!length(tests) || all(is.na(partner))) stop("no test or no misspecified setting with a matching correct setting selected")

  # p-values of all versions (columns); tests with a direction: 2 - p for results in the other direction, so that these are never significant
  pValues = function(k, test, low){
    p = matrix(values[, paste0("p.", test), index == k], last)
    if(test %in% names(center)){
      x = matrix(values[, center[[test]], index == k], last) - if(test == "outliers") 2 / (settings$nSim[k] + 1) else 1
      p = ifelse(if(low) x < 0 else x > 0, p, 2 - p)
    }
    p = t(p); colnames(p) = versions
    p[dataSet[index == k] <= max(0, dataSet[index == k][rowSums(!is.na(p)) > 0]), , drop = FALSE] # slow tests were only run for the first data sets
  }

  failed = Filter(function(k) all(is.na(values[, , index == k])), c(allWrong, partner[!is.na(partner)]))
  skipped = paste0(label[failed], rep(": no results at all", length(failed)))
  set.seed(1); out = list(); pool = list()
  pdf(file.path(outDir, "comparePower.pdf"), width = 12, height = 9); par(mfrow = c(3, 4), mar = c(4, 4, 2, 1))
  for(i in which(!is.na(partner))) for(test in tests){
    k = allWrong[i]; directed = test %in% names(center); low = settings$wrong[k] == "underdispersion"
    rates = errorRates / if(directed) 2 else 1
    name = paste0(test, if(directed && low) " (low)")
    correct = pValues(partner[i], test, low); wrong = pValues(k, test, low)
    if(!nrow(correct) && !nrow(wrong)) next # test not used for this model
    available = colSums(!is.na(correct)) > 0 & colSums(!is.na(wrong)) > 0
    correct = correct[, available, drop = FALSE]; wrong = wrong[, available, drop = FALSE]
    if(any(available) && any(!available)) skipped = c(skipped, paste0(label[k], ", ", name, ": no results of ", paste(versions[!available], collapse = ", ")))
    if(sum(available) < 2 || !available[last]) next
    if(min(nrow(completeRows(correct)), nrow(completeRows(wrong))) < 50){ skipped = c(skipped, paste0(label[k], ", ", name, ": too few complete data sets")); next }
    out[[length(out) + 1]] = cbind(setting = label[k], test = name, comparePower(correct, wrong, rates))
    plotPower(correct, wrong, paste(label[k], name), rates[1])
    group = paste0(name, if(any(!available)) paste0(", only ", paste(versions[available], collapse = ", ")))
    pool[[group]]$correct[[as.character(partner[i])]] = completeRows(correct)
    pool[[group]]$wrong[[as.character(k)]] = completeRows(wrong)
  }
  invisible(dev.off())
  if(length(skipped)){ cat("Settings, versions or tests left out:\n"); writeLines(unique(skipped)); cat("\n") }
  if(!length(out)) stop("no results to compare")
  out = do.call(rbind, out)
  write.csv(out, file.path(outDir, "comparePower.csv"), row.names = FALSE)
  options(width = 220, max.print = 1e5)
  cat(sum(!is.na(partner)), "of", length(allWrong), "misspecified settings have a matching correct setting and are compared. Version", versions[last], "= new; for the columns, see the header of the script\n")
  cat("\nNumber of settings per test:\n"); print(table(paste(out$test, "vs", out$old), out$result))
  cat("\nOne common threshold for all models: mean power, lowest and highest error rate of a model (%), smallest number of data sets\n")
  print(do.call(rbind, lapply(names(pool), function(g) do.call(rbind, lapply(colnames(pool[[g]]$wrong[[1]]), function(v)
    cbind(test = g, version = v, commonThreshold(lapply(pool[[g]]$correct, function(p) p[, v]), lapply(pool[[g]]$wrong, function(p) p[, v]), errorRates[1] / if(sub("( [(]low[)])?(, only.*)?$", "", g) %in% names(center)) 2 else 1)))))), row.names = FALSE)
  for(i in c("worse", "curves cross", "better")){ cat("\n", i, ":\n", sep = ""); x = out[out$result == i, ]; if(nrow(x)) print(x[setdiff(names(x), c("new", "result", "missing"))], row.names = FALSE) else cat("none\n") }
  x = out[out$missing > 1, ]
  if(nrow(x)){ cat("\nMore than 1 % missing results; these data sets are left out for all versions, which can bias the comparison:\n"); print(x[c("setting", "test", "old", "nCorrect", "nWrong", "missing")], row.names = FALSE) }
  if(anyNA(partner)){ cat("\nNot compared, because there is no matching correct setting:\n"); print(label[allWrong[is.na(partner)]]) }
}
