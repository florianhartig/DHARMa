#' DHARMa standard residual plots
#'
#' This S3 function creates standard plots for the simulated residuals contained in an object of class DHARMa, using [plotQQunif] (left panel) and [plotResiduals] (right panel).
#'
#' @param x an object of class DHARMa with simulated residuals created by [simulateResiduals].
#' @param ... further options for [plotResiduals]. Consider in particular parameters quantreg, rank and asFactor. xlab, ylab and main passed here only change the right panel (the residual plot); use [plotResiduals] and [plotQQunif] to fully control the labels of the individual plots.
#' @param title the title for both panels (plotted via mtext, outer = TRUE).
#'
#' @details The function creates a plot with two panels. The left panel is a uniform qq plot (calling [plotQQunif]), and the right panel shows residuals against predicted values (calling [plotResiduals]), with outliers (observations outside the range of all simulations) as a star/asterisk and highlighted in red if the outlier test is significant (default color but see Note).
#'
#' \if{html}{\figure{plotDHARMa.png}{options: width="800" alt="Standard DHARMa residual plot with eight numbered elements"}}\if{latex}{\figure{plotDHARMa.png}{options: width=6in}}
#'
#' The figure shows the plot for a Poisson GLM fitted to slightly overdispersed data with a quadratic effect of the predictor that the model misses (data from [createData]). Its elements are:
#'
#' 1. the observed quantiles of the residuals against their expected quantiles under a correctly specified model (uniform distribution);
#' 2. the 1:1 line, on which the points lie for a correctly specified model;
#' 3. the results of [testUniformity] (KS test), [testDispersion] and [testOutliers], in red if significant;
#' 4. the residuals against the predictions of the model (rank transformed, see argument rank of [plotResiduals]);
#' 5. quantile regressions of the residuals for the quantiles 0.25, 0.5 and 0.75, with pointwise 95% confidence bands (gray), in red if the test for this quantile and the combined test of [testQuantiles] are significant (here, because the quadratic effect is missing);
#' 6. the expected locations of these quantiles (dashed lines);
#' 7. outliers (stars): observations outside the range of all simulations (for rotated residuals: the outliers counted by the outlier test), in red if the outlier test is significant;
#' 8. the result of the combined quantile test.
#'
#' Very briefly, we would expect that a correctly specified model shows:
#'
#' a) points on the straight 1:1 line, as well as non-significance of the displayed tests in the qq-plot (left) -> evidence for a correct overall residual distribution (for more details on the interpretation of this plot, see [plotQQunif])
#'
#' b) visual homogeneity of residuals in both vertical and horizontal direction, as well as non-significance of quantile tests in the res ~ predictor plot (for more details on the interpretation of this plot, see [plotResiduals])
#'
#' Deviations from these expectations can be interpreted similarly to a linear regression. See the vignette for detailed examples.
#'
#' @note The color for highlighting outliers and significant tests can be changed with e.g. \code{options(DHARMaSignalColor = "blue")}. See \code{getOption("DHARMaSignalColor")} for the current setting. This is convenient for a color-blind friendly display, since red and black are difficult for some people to separate.
#'
#' @return No return value, called for side effects (the plot).
#' @seealso [plotResiduals], [plotQQunif]
#' @example inst/examples/plotsHelp.R
#' @import graphics
#' @import utils
#' @export
plot.DHARMa <- function(x, title = "DHARMa residual", ...){

  oldpar <- par(mfrow = c(1,2), oma = c(0,1,2,1))
  on.exit(par(oldpar))

  x = omitNA(x) # one message for both plots
  onceManyREs({
    plotQQunif(x)
    plotResiduals(x, ...)
  })

  mtext(title, outer = TRUE)
}


#' Histogram of DHARMa residuals
#'
#' The function produces a histogram from a DHARMa output. Outliers are marked in red.
#'
#' @param x a DHARMa simulation output (class DHARMa).
#' @param breaks breaks for hist() function.
#' @param col color for histogram bars.
#' @param main plot title.
#' @param xlab plot x-axis label.
#' @param cex.main plot cex.main.
#' @param ... other arguments to be passed on to hist().
#' @details The function calls hist() to create a histogram of the scaled residuals. Outliers are marked red by default, which can be changed with e.g. \code{options(DHARMaSignalColor = "blue")}. See \code{getOption("DHARMaSignalColor")} for the current setting. Outliers (see [testOutliers]) are shown at the margins, and the other residuals are stretched linearly from the range 1/(nSim + 1) to nSim/(nSim + 1) to the range 0 to 1, so that their bins are flat under H0.
#' @return an object of class histogram of the transformed residuals (see [graphics::hist]), invisibly; called for the plot.
#' @seealso [plot.DHARMa], [plotResiduals]
#' @example inst/examples/plotsHelp.R
#' @export
hist.DHARMa <- function(x,
                        breaks = seq(-0.02, 1.02, len = 53),
                        col = c(.Options$DHARMaSignalColor,rep("lightgrey",50), .Options$DHARMaSignalColor),
                        main = "Hist of DHARMa residuals",
                        xlab = "Residuals (outliers are highlighted)",
                        cex.main = 1,
                        ...){

  x = ensureDHARMa(x, convert = TRUE)

  val = x$scaledResiduals
  lower = isOutlier(val, x$nSim, "lower")
  upper = isOutlier(val, x$nSim, "upper")
  # residuals between the outer cells are stretched to (0, 1), otherwise the bins next to the outliers are almost empty (#653)
  if(!is.null(x$nSim)) val = (val * (x$nSim + 1) - 1) / (x$nSim - 1)
  val[lower] = -0.01
  val[upper] = 1.01

  hist(val, breaks = breaks, col = col, main = main, xlab = xlab, cex.main = cex.main, ...)
}


#' DHARMa standard residual plots (deprecated)
#'
#' DEPRECATED, use plot() instead
#'
#' @param simulationOutput an object with simulated residuals created by [simulateResiduals]
#' @param ... further options for [plotResiduals]. Consider in particular parameters quantreg, rank and asFactor. xlab, ylab and main passed here only change the right panel (the residual plot); use [plotResiduals] and [plotQQunif] to fully control the labels of the individual plots.
#' @note This function is deprecated. Use [plot.DHARMa]
#'
#' @return No return value, called for side effects (the plot).
#'
#' @seealso [plotResiduals], [plotQQunif]
#' @export
plotSimulatedResiduals <- function(simulationOutput, ...){
  message("plotSimulatedResiduals is deprecated, please switch your code to simply using the plot() function")
  plot(simulationOutput, ...)
}


#' Quantile-quantile plot for a uniform distribution
#'
#' The function produces a uniform quantile-quantile plot from a DHARMa output. Optionally, tests for uniformity, outliers and dispersion can be added.
#'
#' @param simulationOutput a DHARMa simulation output (class DHARMa).
#' @param testUniformity if TRUE, the function [testUniformity] will be called and the result will be added to the plot.
#' @param testOutliers if TRUE, the function [testOutliers] will be called and the result will be added to the plot.
#' @param testDispersion if TRUE, the function [testDispersion] will be called and the result will be added to the plot.
#' @param ... graphical arguments passed on to [stats::qqplot], e.g. main, xlab, pch or col.
#'
#' @details The elements of this plot are labelled in the figure in [plot.DHARMa]. The function plots the sorted residuals against the expected quantiles (1:n)/(n+1) of a uniform distribution, with a 1:1 line, and overlays tests for particular distributional problems as specified. Until DHARMa 0.5.1, the plot was drawn with gap::qqunif(); its options logscale, type, base, ci and alpha are no longer available (lcol still sets the color of the 1:1 line).
#' When tests are displayed, significant p-values are highlighted in the color red by default. This can be changed with e.g. \code{options(DHARMaSignalColor = "blue")}. See \code{getOption("DHARMaSignalColor")} for the current setting.
#' @return No return value, called for side effects (the plot).
#' @seealso [plot.DHARMa], [plotResiduals]
#' @example inst/examples/plotsHelp.R
#' @export
plotQQunif <- function(simulationOutput, testUniformity = TRUE, testOutliers = TRUE, testDispersion = TRUE, ...){

  a <- list(...)
  a$pch = checkDots("pch", 2, ...)
  a$bty = checkDots("bty", "n", ...)
  a$col = checkDots("col", "black", ...)
  a$main = checkDots("main", "QQ plot residuals", ...)
  a$cex.main = checkDots("cex.main", 1, ...)
  a$xlim = checkDots("xlim", c(0,1), ...)
  a$ylim = checkDots("ylim", c(0,1), ...)
  a$xlab = checkDots("xlab", "Expected", ...)
  a$ylab = checkDots("ylab", "Observed", ...)
  gapArgs = c("logscale", "type", "base", "ci", "alpha") # options of gap::qqunif(), used until #648
  if(!(is.null(a$logscale) || isFALSE(a$logscale)) || any(names(a) %in% gapArgs[-1])) warning("DHARMa::plotQQunif: the gap::qqunif() options logscale, type, base, ci and alpha are no longer supported and are ignored.")
  a[c(gapArgs, "lcol")] = NULL

  simulationOutput = ensureDHARMa(simulationOutput, convert = "Model")

  u = sort(simulationOutput$scaledResiduals[!is.na(simulationOutput$scaledResiduals)])
  do.call(qqplot, append(list(seq_along(u)/(length(u) + 1), u), a))
  abline(0, 1, col = checkDots("lcol", palette()[2], ...))

  # p-value and interpretation after an arrow (#563); plotmath arrow, as Unicode arrows fail in pdf()
  testLegend = function(position, label, p, texts, above = TRUE, pad = NULL){
    testResult = interpretTest(p, texts, above)
    legend(position,
           as.expression(c(pad, paste0(label, "p=", round(p, digits = 5)),
                           bquote(symbol("\256") ~ "" ~ .(testResult$text)))), # ~ "" ~ keeps a space on cairo devices
           text.col = testResult$col, bty = "n")
  }

  onceManyREs({
    if(testUniformity == TRUE){
      temp = testUniformity(simulationOutput, plot = FALSE)
      testLegend("topleft", "KS test: ", temp$p.value, testTexts$uniformity)
    }

    if(testOutliers == TRUE){
      temp = testOutliers(simulationOutput, plot = FALSE)
      testLegend("bottomright", "Outlier test: ", temp$p.value, testTexts$outliers, moreOutliers(temp))
    }

    if(testDispersion == TRUE){
      temp = testDispersion(simulationOutput, plot = FALSE)
      testLegend("topleft", paste0("Dispersion ", round(temp$statistic, digits = 2), ", "), temp$p.value,
                 testTexts$dispersion, temp$statistic > 1,
                 pad = if(testUniformity == TRUE) rep("", 3)) # below the KS test legend
    }
  })

}



#' Generic res ~ pred scatter plot with spline or quantile regression on top
#'
#' The function creates a generic residual plot with either spline or quantile regression to highlight patterns in the residuals. Outliers are marked in star/asterisk form and highlighted in red if the outlier test is significant.
#'
#' @param simulationOutput an object, usually a DHARMa object, from which residual values can be extracted. Alternatively, a vector with residuals or a fitted model can be provided, which will then be transformed into a DHARMa object.
#' @param form optional predictor(s) against which the residuals should be plotted. Default is the fitted predicted response (fittedPredictedResponse; for binomial models with more than one trial, the expected number of successes). Recommended to specify as formula. Use \code{form = ~.} to plot against all predictors. See details.
#' @param quantreg whether to plot quantile regression lines with the quantile test of [testQuantiles], or a smooth spline around the mean (without test). Default NULL chooses TRUE for nObs <= 10000, and FALSE otherwise.
#' @param rank if TRUE, the values provided in form will be rank transformed. This will usually make patterns easier to spot visually, especially if the distribution of the predictor is skewed. If form is a factor, this has no effect.
#' @param asFactor should a numeric predictor provided in form be treated as a factor. Default (NULL) is to do this for predictors with fewer than 10 unique values and, on average, more than 10 observations per value.
#' @param smoothScatter if TRUE, individual residuals are not plotted: for numeric predictors, the scatter plot is replaced by a smooth scatter plot (graphics::smoothScatter()); for categorical predictors, only the boxplot and the outliers are shown. This makes sense when the number of residuals is very large. Default NULL chooses TRUE for nObs > 10000, and FALSE otherwise.
#' @param jitterPoints horizontal jitter of the plotted residuals, to separate residuals with identical predictor values. TRUE = random shift of up to 0.3 times the median distance between neighbouring (rank-transformed, if rank = TRUE) predictor values to either side; for categorical predictors, 0.3 times the distance between neighbouring boxes. A positive number replaces the 0.3; FALSE = no jitter. Default NULL chooses TRUE for categorical and FALSE for numeric predictors. Only the plotted points are jittered, not the values used for tests and quantile regressions. The jitter uses a fixed random seed and does not change the user's random state.
#' @param quantiles for a quantile regression, which quantiles should be plotted. Default is 0.25, 0.5, 0.75.
#' @param absoluteDeviation if TRUE, show the absolute deviation of the residuals from their expectation of 0.5 (calculated as 2 * abs(res - 0.5)) instead of the residuals. The purpose of this is to test explicitly for heteroskedasticity, see details.
#' @param ... additional arguments to plot / boxplot. Ignored if several panels are plotted.
#' @details The elements of this plot are labelled in the figure in [plot.DHARMa]. The function plots residuals against a predictor (by default against the fitted value, extracted from the DHARMa object, or any other predictor). The shaded gray areas indicate pointwise 95% confidence intervals of the quantile estimates (1.96 * standard error); they can exclude the expected line somewhere also for a correctly specified model, and the significance of the quantile lines is tested with [testQuantiles].
#'
#' Outliers are drawn if simulationOutput is a DHARMa object and highlighted in red if the outlier test is significant (for information on definition and interpretation of outliers, see [testOutliers]). Only observations strictly outside the range of all simulations are marked ([outliers] with strict = TRUE); for discrete responses, the outlier test also counts a random share of the observations tied with the most extreme simulations. For rotated residuals, the outliers counted by the outlier test are marked. See the note below to change the highlighting color of the outliers.
#'
#' To provide a visual aid for detecting deviations from uniformity in the y-direction, the plot function calculates an (optional) quantile regression of the residuals, by default for the 0.25, 0.5 and 0.75 quantiles. Since the residuals should be uniformly distributed for a correctly specified model, the theoretical expectations for these regressions are straight lines at 0.25, 0.5 and 0.75, shown as dashed black lines on the plot. However, even for a perfect model, some deviation from these expectations is to be expected by chance, especially if the sample size is small. The function therefore tests whether the quantiles of the residuals deviate from these expectations, in their level or along the predictor, using [testQuantiles] (the test does not use the fitted quantile regressions). The plot title shows the result of the combined test for all quantiles; if it is significant, the quantile regressions whose test is also significant are highlighted in red (as default). See the note below to change the color of significant quantile lines.
#'
#' Overdispersion typically manifests itself as Q1 (0.25) deviating towards 0 and Q3 (0.75) deviating towards 1. Heteroskedasticity manifests itself as non-parallel quantile lines. To diagnose heteroskedasticity and overdispersion, it can be helpful to additionally plot the absolute deviation of the residuals from the mean expectation of 0.5, using the option absoluteDeviation = TRUE. In this case, we would again expect Q1-Q3 quantile lines at 0.25, 0.5, 0.75, but greater dispersion (also locally in the case of heteroskedasticity) always manifests itself in deviations towards 1.
#'
#' The quantile regression can take some time to calculate, especially for larger datasets. For this reason, quantreg = FALSE can be set to generate a smooth spline instead (without test). This is the default for n > 10000.
#'
#' If form is specified as a formula, e.g. \code{form = ~ your_predictor}, NAs will be handled automatically (recommended). Transformations in the formula, e.g. \code{form = ~ log(your_predictor)}, are applied; terms with several columns, e.g. \code{poly(x, 2)}, are plotted against the untransformed variable. If \code{form = ~.}, separate plots for all predictors in the model are produced, using the untransformed variables. If \code{form = ~ predictor1 + predictor2}, a separate plot for each specified predictor is produced (e.g. two plots for \code{~ x + I(x^2)}; one plot per variable for interactions such as \code{x*f} or \code{x:f}). If an additional grouping variable is specified, e.g. \code{form = ~ predictor|group}, a separate plot for the predictor within each grouping level is produced. Be careful with this command: if you have many levels, the plot may not display nicely. If you are interested in a specific group, you can use \code{form = ~ predictor|group == "group_level"}, and for several groups \code{form = ~ predictor|group \%in\% c("level1", "level2")}, which produces a separate plot for each of these levels. If form is **not** a formula, e.g. \code{form = data$predictor}, it needs one value per residual or, for models whose data DHARMa can access, one value per row of the data (rows not used in the fit are then omitted, with a message). For phyr and gamm4$mer models, you need to specify form in this way.
#'
#' If the predictor is a factor, a boxplot will be plotted instead of a scatter plot. Individual residuals are added as jittered points (unless smoothScatter = TRUE). The distribution for each factor level should be uniformly distributed, so the box should go from 0.25 to 0.75, with the median line at 0.5 (within-group). To test if deviations from those expectations are significant, KS-tests per group and a Levene test for homogeneity of variances are performed. See [testCategorical] for details. For factor predictors, main, xlim, ylim and horizontal are ignored: the title shows the test results, and the y axis spans 0 to 1.
#'
#' @note If nObs > 10,000, the scatter plot is replaced by graphics::smoothScatter(); for categorical predictors, individual residuals are not plotted.
#'
#' The color for highlighting outliers and quantile lines with significant tests can be changed with e.g. \code{options(DHARMaSignalColor = "blue")}. See \code{getOption("DHARMaSignalColor")} for the current setting. This is convenient for a color-blind friendly display, since red and black are difficult for some people to distinguish.
#'
#' @return If quantile tests are performed, the function returns them invisibly. If several panels are plotted, the function returns NULL.
#'
#' @seealso [plotQQunif], [testQuantiles], [testOutliers]
#' @example inst/examples/plotResidualsHelp.R
#' @export
plotResiduals <- function(simulationOutput, form = NULL, quantreg = NULL,
                          rank = TRUE, asFactor = NULL, smoothScatter = NULL,
                          quantiles = c(0.25, 0.5, 0.75),
                          absoluteDeviation = FALSE, jitterPoints = NULL, ...){


  ##### Checks #####

  a <- list(...)
  yAxis = ifelse(absoluteDeviation == TRUE, "Residual spread [2*abs(res - 0.5)]", "DHARMa residual")
  a$ylab = checkDots("ylab", yAxis , ...)
  # for formulas, the predictor expression (without the group after |)
  if(inherits(form, "formula")) {
    predExpr = form[[2]]
    if(is.call(predExpr) && identical(predExpr[[1]], as.name("|"))) predExpr = predExpr[[2]]
  }
  a$xlab = checkDots("xlab", if(is.null(form)) "Model predictions"
                     else if(inherits(form, "formula")) paste(deparse(predExpr), collapse = "")
                     else gsub(".*[$]|^~","", paste(deparse(substitute(form)), collapse = "")), ...)
  a$main = checkDots("main", NULL, ...)

  simOut <- simulationOutput
  simulationOutput = ensureDHARMa(simulationOutput, convert = TRUE)
  res = simulationOutput$scaledResiduals
  outlier = plotOutlier(simulationOutput) # before the transformation to absolute deviations

  if(absoluteDeviation == TRUE){
    res = 2 * abs(res - 0.5)
  }

  if(inherits(form, "DHARMa"))stop("DHARMa::plotResiduals > argument form cannot be of class DHARMa. Note that the syntax of plotResiduals has changed since DHARMa 0.3.0. See ?plotResiduals.")

  ##### form #####
  checkForm = substitute(form)
  if(!is.null(checkForm)) {
    if (!inherits(form, "formula")) {
      predictor = form # go back to old default
      group = NULL
      if(is.null(predictor)) stop("DHARMA: unable to find specified predictor variable.")

    } else {

      if(identical(simulationOutput$modelClass, "communityPGLMM")) stop("DHARMa: to use plotResiduals with phyr models, please return to the old DHARMa default, e.g. form = your_data$your_predictor.")

      if(form == "~.") {
        predictorNames = getPredictorNames(simulationOutput$fittedModel)

        # drop model.frame() helper columns, e.g. "(weights)" (#536), "(offset)"
        predictorNames = predictorNames[!grepl("^[(].*[)]$", predictorNames)]
        return(plotResidualsPanels(
          simulationOutput = simulationOutput,
          predictorNames = predictorNames,
          predictorType = "predictor",
          form = form,
          quantreg = quantreg,
          rank = rank,
          asFactor = asFactor,
          smoothScatter = smoothScatter,
          jitterPoints = jitterPoints,
          quantiles = quantiles,
          absoluteDeviation = absoluteDeviation,
          ...
        ))}

      # form is specified either with "+" (plot residuals for multiple predictors in separate panels via plotResidualsPanels)
      # or with "|" (plot residuals within a certain group)
      if(!identical(predExpr, form[[2]]) && is.call(predExpr) && deparse(predExpr[[1]]) %in% c("+", "*", ":")) stop("DHARMa: Detected both + and | as operators. Please choose one or the other. See ?plotResiduals.")

      # for formulas with +, create a separate residual plot for each predictor (with transformations, #607)
      if(is.call(form[[2]]) && deparse(form[[2]][[1]]) %in% c("+", "*", ":")) {
        return(plotResidualsPanels(
          simulationOutput = simulationOutput,
          predictorNames = rownames(attr(terms(form), "factors")), # variables of all terms, e.g. x and f for ~x + x:f
          predictorType = "predictor",
          form = form,
          quantreg = quantreg,
          rank = rank,
          asFactor = asFactor,
          smoothScatter = smoothScatter,
          jitterPoints = jitterPoints,
          quantiles = quantiles,
          absoluteDeviation = absoluteDeviation,
          ...
        ))
      }

      # predictor and (for formulas with |) group as one-sided formulas, evaluated by ensurePredictor()
      predictor = form
      predictor[[2]] = predExpr
      group = NULL
      if(!identical(predExpr, form[[2]])) {
        group = form
        group[[2]] = form[[2]][[3]]
        if(is.call(group[[2]]) && deparse(group[[2]][[1]]) %in% c("==", "%in%")) group[[2]] = group[[2]][[2]]
      }
    }
  } else {
    predictor = NULL
    group = NULL
  }

  pred = ensurePredictor(simulationOutput, predictor)
  group = if(!is.null(group)) {ensurePredictor(simulationOutput, group)}

  # if group is not NULL, get predictor and residuals belonging to specified group level OR create residual plot for each group level
  if(!is.null(group)) {
    groupLevel = tryCatch(eval(form[[2]][[3]][[3]], environment(form)), error = function(e) NULL)
    if(!is.null(groupLevel) && !deparse(form[[2]][[3]][[1]]) %in% c("==", "%in%")) stop("DHARMa: to select group levels, use == or %in%, e.g. form = ~x | group %in% c(\"a\", \"b\").")
    if(!is.null(groupLevel) && (length(groupLevel) == 0 || !all(groupLevel %in% levels(factor(group))))) stop("DHARMa: Unable to find specified group level(s).")

    # one panel per group level, for all or for several selected levels (#596)
    if(length(groupLevel) != 1) {
      predictorNames = levels(factor(group))
      if(!is.null(groupLevel)) {
        predictorNames = predictorNames[predictorNames %in% groupLevel]
        form[[2]][[3]] = form[[2]][[3]][[2]] # ~x | group %in% c(...) -> ~x | group
      }

      return(plotResidualsPanels(
        simulationOutput = simulationOutput,
        predictorNames = predictorNames,
        predictorType = "groupLevel",
        form = form,
        quantreg = quantreg,
        rank = rank,
        asFactor = asFactor,
        smoothScatter = smoothScatter,
        jitterPoints = jitterPoints,
        quantiles = quantiles,
        absoluteDeviation = absoluteDeviation,
        ...
      ))
    }

    inGroup = which(group == groupLevel) # without NA groups
    pred = pred[inGroup]
    res = res[inGroup]
    outlier = outlier[inGroup]
  }




  ##### Rank transform and factor conversion#####

  if(!is.factor(pred)){

    if (rank == TRUE){
      pred = rankTransform(pred)
      a$xlim = checkDots("xlim", c(0,1), ...)
      a$xlab = paste(a$xlab, "(rank transformed)")
    }

    nuniq = length(unique(na.omit(pred)))
    ndata = sum(!is.na(pred))
    if(is.null(asFactor)) asFactor = (nuniq == 1) | (nuniq < 10 & ndata / nuniq > 10)
    if (asFactor) pred = factor(pred)
  }

  ##### Residual scatter plots #####

  if(is.null(quantreg)) {
    if (length(res) > 10000) {
      quantreg = FALSE
      if(!is.factor(pred)) message("plotResiduals() for datasets with more than 10,000 observations displays a spline instead of quantile regression lines for the sake of speed. To switch back to quantile regression lines, use the argument quantreg = TRUE and keep in mind that the function may take a while to compute and display the lines.")
    }
    else quantreg = TRUE
  }

  switchScatter = 10000
  if(is.null(smoothScatter)) if (length(res) > switchScatter) smoothScatter = TRUE else smoothScatter = FALSE

  blackcol = rgb(0,0,0, alpha = max(0.1, 1 - 3 * length(res) / switchScatter))

  # Note to self: wrapped in do.call because of the check dots, needs to be consolidate, e.g. for testCategorical

  # categorical plot
  if(is.factor(pred)){
    a$p.outliers = if(is.vector(simOut)) NA else testOutliers(simulationOutput, plot = FALSE)$p.value
    a$outlier = outlier
    simulationOutput$scaledResiduals = res
    do.call(testCategorical,
            append(list(simulationOutput = quote(simulationOutput), catPred = pred, # quote(): otherwise do.call() inserts the whole object and deparse() in testCategorical() builds a huge data.name (slow, PR #685)
                        quantiles = quantiles, smoothScatter = smoothScatter,
                        jitterPoints = if(is.null(jitterPoints)) TRUE else jitterPoints), a))

  } else{

    # color/shape outliers according to significance of outlier test, related to issue #453
    if(is.vector(simOut)) {
      message("Outliers will not be displayed in the plot when simulationOutput is not a DHARMa object.")
      defaultCol = blackcol
      defaultPch = 1
    } else {
      p.outliers <- testOutliers(simulationOutput, plot = FALSE)$p.value
      defaultPch = ifelse(outlier==TRUE, 8, 1)
      if(p.outliers < 0.05){
        defaultCol <- ifelse(outlier == TRUE, .Options$DHARMaSignalColor, blackcol)
      } else{defaultCol = blackcol}
    }

    xPlot = jitterPredictor(pred, jitterPoints) # only for the plotted points

    # smooth scatter
    if (smoothScatter == TRUE) {
      do.call(graphics::smoothScatter, append(list(x = xPlot, y = res ,
                                                   ylim = c(0,1), axes = FALSE,
                                                   colramp = colorRampPalette(c("white", "darkgrey"))),
                                              a[names(a) != "main"]))
      if(!is.vector(simOut)){
      points(xPlot[outlier], res[outlier], pch = 8, cex = 0.5,
             col = ifelse(p.outliers < 0.05, .Options$DHARMaSignalColor, "black"))
    }
      axis(1)
      axis(2, at=c(0, quantiles, 1))
    }
    # normal plot
    else{
      a$col = checkDots("col", defaultCol, ...)
      a$pch = checkDots("pch", defaultPch, ...)
      do.call(plot, append(list(res ~ xPlot, ylim = c(0,1), axes = FALSE), a[names(a) != "main"]))

      axis(1)
      axis(2, at=c(0, quantiles, 1))
    }
  }
  ##### Quantile regressions #####

  if(is.null(a$main)) {main = ifelse(is.null(form), paste(yAxis, "vs. predicted"), paste(yAxis, "vs. predictor"))} else {main = a$main}
  out = NULL

  if(is.numeric(pred)){
    if(quantreg == FALSE){
      title(main = main, cex.main = 0.8)
      abline(h = 0.5, col = "black", lwd = 0.5, lty = 2)
      try({
        ok = is.finite(pred) & is.finite(res) # NA predictor values (rank = TRUE keeps NA) would otherwise stop smooth.spline silently
        lines(smooth.spline(pred[ok], res[ok], df = 10), lty = 2, lwd = 2,
              col = "black")
      }, silent = TRUE)

    }else{

      out = testQuantiles(res, pred, quantiles = quantiles, plot = FALSE,
                          rank = rank)
      manyREsMessage(simulationOutput, out$p.value, "quantile test")

      testResult = interpretTest(out$p.value, testTexts$quantiles)
      main = paste(main, paste("Combined quantile test:", testResult$text), sep = "\n")
      maincol = testResult$col
      failed = sapply(seq_along(quantiles), function(i) all(is.na(out$predictions[, 2*i])))
      if(any(failed)) main = paste(main, if(all(failed)) "All quantile regressions failed" else "Some quantile regressions failed", sep = "\n")

      title(main = main, cex.main = 0.8,
            col.main = maincol, line = 1)

      for(i in 1:length(quantiles)){

        # red only if the combined test is significant as well, to keep the error rate of the plot at 5 % (#185)
        lineCol = interpretTest(max(out$p.value, out$pvals[i]), testTexts$quantiles)$col

        abline(h = quantiles[i], col = lineCol, lwd = 0.5, lty = 2)
        polygon(c(out$predictions$pred, rev(out$predictions$pred)),
                c(out$predictions[,2*i] - out$predictions[,2*i+1], rev(out$predictions[,2*i] + out$predictions[,2*i+1])),
                col = "#00000020", border = FALSE)
        lines(out$predictions$pred, out$predictions[,2*i], col = lineCol, lwd = 2)
      }

    }
  }
  invisible(out)
}


#plotConventionalResiduals(fittedModel)


#' Conventional residual plot
#'
#' Convenience function to draw conventional residual plots
#'
#' @param fittedModel a fitted model object
#' @return No return value, called for side effects (the plot).
#' @seealso [plotResiduals], [plot.DHARMa]
#' @examples
#' testData = createData(sampleSize = 200)
#' fittedModel <- lm(observedResponse ~ Environment1, data = testData)
#' plotConventionalResiduals(fittedModel)
#' @export
plotConventionalResiduals <- function(fittedModel){
  opar <- par(mfrow = c(1,3), oma = c(0,1,2,1))
  on.exit(par(opar))
  plot(predict(fittedModel), resid(fittedModel, type = "deviance"), main = "Deviance" , ylab = "Residual", xlab = "Predicted")
  plot(predict(fittedModel), resid(fittedModel, type = "pearson") , main = "Pearson", ylab = "Residual", xlab = "Predicted")
  plot(predict(fittedModel), resid(fittedModel, type = "response") , main = "Raw residuals" , ylab = "Residual", xlab = "Predicted")
  mtext("Conventional residual plots", outer = TRUE)
}



#' Create multiple residual plots simultaneously (deprecated)
#'
#' DEPRECATED, use [plotResiduals] with `form = ~.`, `~a + b`, `~x | group` or `~x | group %in% c(...)` instead
#'
#' @param simulationOutput an object with simulated residuals created by [simulateResiduals].
#' @param predictorNames names of the predictors / group levels to be plotted.
#' @param predictorType whether multiple plots should be created based on different predictor variables (predictor) or a single predictor and each corresponding group level (groupLevel).
#' @param form optional predictor (and grouping variable) against which the residuals should be plotted.
#' @param ... further options for [plotResiduals].
#' @note This function is deprecated. Use [plotResiduals]
#' @return No return value, called for side effects (the plot).
#' @seealso [plotResiduals]
#' @export
plotResidualsAll <- function(simulationOutput, predictorNames, predictorType = c("predictor", "groupLevel"), form = NULL, ...){
  message("plotResidualsAll is deprecated, please switch your code to plotResiduals() with argument form, see ?plotResiduals")
  plotResidualsPanels(simulationOutput, predictorNames, match.arg(predictorType), form, ...)
}

# internal function of plotResiduals, plots one panel per predictor or group level
plotResidualsPanels <- function(simulationOutput, predictorNames, predictorType = c("predictor", "groupLevel"), form = NULL, quantreg = NULL,
                             rank = TRUE, asFactor = NULL, smoothScatter = NULL,
                             quantiles = c(0.25, 0.5, 0.75),
                             absoluteDeviation = FALSE, jitterPoints = NULL, ...){

  opar = par(no.readonly = TRUE)
  on.exit(par(opar))

  # remove duplicate predictors, e.g. due to quadratic effects (fixes issue #536)
  # only for predictors, group levels are not variable names (issue #573)
  if(predictorType == "predictor"){
    # ~. plots the untransformed variables, e.g. x for poly(x, 2) (#536); ~a + log(b) keeps transformations (#607)
    if(isTRUE(form == "~.")) predictorNames = unname(sapply(predictorNames, function(x) all.vars(formula(paste("~", x)))[1]))
    predictorNames = unique(predictorNames)
  }

  # get number of panels needed (copied from BayesianTools)
  numPredictors = length(predictorNames)
  if (numPredictors <= 0) stop("Unable to extract predictor names from model.")
  lower = floor(sqrt(numPredictors))
  upper = ceiling(sqrt(numPredictors))

  if (lower == upper) {
    mfrow = c(lower, lower)
  } else if (lower * upper >= numPredictors) {
    mfrow = c(lower, upper)
  } else {
    mfrow = c(upper, upper)
  }

  par(mfrow = mfrow)

  if(predictorType == "predictor"){
    # create residual plot for multiple predictors (additional arguments in ... are ignored here)
    onceManyREs(for(i in 1:length(predictorNames)){
      plotResiduals(simulationOutput,
                    form = formula(paste("~", predictorNames[i]), env = environment(form)),
                    quantreg = quantreg,
                    rank = rank,
                    asFactor = asFactor,
                    smoothScatter = smoothScatter,
                    jitterPoints = jitterPoints,
                    quantiles = quantiles,
                    absoluteDeviation = absoluteDeviation)
    })
  }

  if(predictorType == "groupLevel"){
    # create residual plot for each group level of a predictor
    onceManyREs(for(i in 1:length(predictorNames)){
      newForm = paste("~", form, "==", deparse(predictorNames[i]))[[2]]

      plotResiduals(simulationOutput,
                    form = formula(newForm, env = environment(form)),
                    quantreg = quantreg,
                    rank = rank,
                    asFactor = asFactor,
                    smoothScatter = smoothScatter,
                    jitterPoints = jitterPoints,
                    quantiles = quantiles,
                    absoluteDeviation = absoluteDeviation,
                    xlab = newForm)
    })
  }

}

