
skip_on_cran()
#skip_on_ci()

set.seed(2) # seed 1234 gave k/n binomial data with a chance spatial pattern (#630, #496)

doPlots = F

# Test functions --------------------------------------------------------------
checkOutput <- function(simulationOutput){

  # print(simulationOutput)

  if(any(simulationOutput$scaledResiduals < 0)) stop()
  if(any(simulationOutput$scaledResiduals > 1)) stop()
  if(any(is.na(simulationOutput$scaledResiduals))) stop()

  if(length(simulationOutput$scaledResiduals) !=
     length(simulationOutput$observedResponse)) stop()
  if(length(simulationOutput$fittedPredictedResponse) != length(simulationOutput$observedResponse)) stop()

}

expectDispersion <- function(x, answer = T){
  res <- simulateResiduals(x)
  if (answer) expect_lt(testDispersion(res, plot = doPlots)$p.value, 0.05)
  else expect_gt(testDispersion(res, plot = doPlots)$p.value, 0.05)
}

runEverything = function(fittedModel, testData, DHARMaData = T, phy = NULL,
                         expectOverdispersion = F, doRefit = TRUE, pearson = TRUE){

  t = getObservedResponse(fittedModel)
  expect_true(is.vector(t))
  expect_true(is.numeric(t))

  # fitted values on the scale of the observed response (number of successes for k/n binomial models)
  f = getFittedResponse(fittedModel)
  expect_true(is.numeric(f))
  expect_equal(length(f), length(t))
  expect_lt(abs(mean(f) - mean(t)), 0.5 * sd(t))

  # getData() calls the generic of nlme if lme4 or nlme are attached after DHARMa (#676)
  # called from baseenv(), because the methods would otherwise be found in the namespace of DHARMa
  expect_equal(do.call(nlme::getData, list(fittedModel), envir = baseenv()), getData(fittedModel))

  x = getSimulations(fittedModel, 1)
  expect_true(is.matrix(x))
  expect_true(ncol(x) == 1)

  x = getSimulations(fittedModel, 2)
  expect_true(is.numeric(x))
  expect_true(is.matrix(x))
  expect_true(ncol(x) == 2)

  x = getSimulations(fittedModel, 1, type = "refit")
  expect_true(is.data.frame(x))

  x = getSimulations(fittedModel, 2, type = "refit")
  expect_true(is.data.frame(x))

  fittedModel2 = getRefit(fittedModel,x[[1]])
  # expect_false(any(getFixedEffects(fittedModel) -
  #                  getFixedEffects(fittedModel2) > 0.5)) # doesn't work for some models

  simulationOutput <- simulateResiduals(fittedModel = fittedModel, n = 200)

  checkOutput(simulationOutput)

  if(doPlots) plot(simulationOutput, quantreg = F)

  expect_gt(testOutliers(simulationOutput, plot = doPlots)$p.value, 0.001)
  expect_gt(testDispersion(simulationOutput, plot = doPlots)$p.value, 0.001)
  expect_gt(testUniformity(simulationOutput = simulationOutput,
                           plot = doPlots)$p.value, 0.001)
  expect_gt(testZeroInflation(simulationOutput = simulationOutput,
                              plot = doPlots)$p.value, 0.001)
  if(!is.null(testData$time)) expect_gt(testTemporalAutocorrelation(simulationOutput = simulationOutput,
                                        time = testData$time,
                                        plot = doPlots)$p.value, 0.001) # time is required since #612
  expect_gt(testSpatialAutocorrelation(simulationOutput = simulationOutput,
                                       x = testData$x, y = testData$y,
                                       plot = F)$p.value, 0.001)

  simulationOutput <- recalculateResiduals(simulationOutput, group = testData$group)
  expect_gt(testDispersion(simulationOutput, plot = doPlots)$p.value, 0.001)

  if(doRefit == TRUE) {
    simulationOutput2 <- simulateResiduals(fittedModel = fittedModel,
                                                          refit = T, n = 100)
    checkOutput(simulationOutput2)
    # #632: simulatedResponse as with refit = FALSE (same seed)
    expect_equal(simulationOutput2$simulatedResponse, simulateResiduals(fittedModel, n = 100)$simulatedResponse, ignore_attr = TRUE)
    if(doPlots) plot(simulationOutput2, quantreg = F)

    # note that the pearson test is biased, therefore have to test greater
    #expect_gt(testDispersion(simulationOutput2, plot = doPlots, alternative = "greater")$p.value, 0.001)
    if(pearson) x = testDispersion(simulationOutput2, plot = doPlots)

    simulationOutput3 <- recalculateResiduals(simulationOutput2, group = testData$group)
    #expect_gt(testDispersion(simulationOutput3, plot = doPlots, alternative = "greater")$p.value, 0.001)
    if(pearson) x = testDispersion(simulationOutput3, plot = doPlots)
  }



}


# testData --------------------------------------------------------------------
testData = list()
testData$lm = createData(sampleSize = 200, fixedEffects = c(1,0),
                         overdispersion = 0, randomEffectVariance = 0,
                         family = gaussian())
testData$lmm = createData(sampleSize = 200,
                          overdispersion = 0, randomEffectVariance = 0.5,
                          family = gaussian())


testData$binomial_10 = createData(sampleSize = 200, randomEffectVariance = 0,
                                  family = binomial())
testData$binomial_yn = createData(sampleSize = 200, fixedEffects = c(1,0),
                                  overdispersion = 0, randomEffectVariance = 0,
                                  family = binomial(), factorResponse = T)
testData$binomial_nk_matrix = createData(sampleSize = 200, overdispersion = 0,
                                         randomEffectVariance = 0, family = binomial(),
                                         binomialTrials = 20)
testData$binomial_nk_weights = createData(sampleSize = 200, overdispersion = 0,
                                          randomEffectVariance = 0, family = binomial(),
                                          binomialTrials = 20)
testData$binomial_nk_weights$prop = testData$binomial_nk_weights$observedResponse1 / 20

testData$binomial_nk_weights2 = createData(sampleSize = 200, overdispersion = 1,
                                           randomEffectVariance = 0, family = binomial(),
                                           binomialTrials = 20)
testData$binomial_nk_weights2$prop = testData$binomial_nk_weights2$observedResponse1 / 20



testData$poisson1 = createData(sampleSize = 500, overdispersion = 0,
                               randomEffectVariance = 0.000, family = poisson())
testData$poisson2 = createData(sampleSize = 200, overdispersion = 2,
                               randomEffectVariance =0.000, family = poisson())
testData$poisson3 = createData(sampleSize = 500, overdispersion = 0.5,
                               randomEffectVariance = 0.000, family = poisson())

testData$poisson_weights = createData(sampleSize = 200, overdispersion = 0.5,
                                      randomEffectVariance = 0.5, family = poisson())
testData$weights = rep(c(1,1.1), each = 100)
testData$poisson_weights$weights = testData$weights

# stats::lm ----------------------------------------------------------------------

test_that("lm works",
          {
            set.seed(1)
            fittedModel <- lm(observedResponse ~ Environment1 + Environment2 ,
                              data = testData$lm)
            runEverything(fittedModel, testData = testData$lm)

            # lm weights are considered in simulate(), should not throw warning
            fittedModel <- lm(observedResponse ~ Environment1,
                              data = testData$lm, weights = testData$weights)
            expect_s3_class(simulateResiduals(fittedModel), "DHARMa")
          }
)

# stats::glm ----------------------------------------------------------------------

test_that("glm works",
          {
            set.seed(1)
            fittedModel <- glm(observedResponse ~ Environment1, data = testData$lm)
            runEverything(fittedModel, testData = testData$lm)

            fittedModel <- glm(observedResponse ~ Environment1,
                               family = "binomial", data = testData$binomial_10)
            runEverything(fittedModel, testData$binomial_10)

            fittedModel <- glm(observedResponse ~ Environment1 + Environment2,
                               family = "binomial", data = testData$binomial_yn)
            runEverything(fittedModel, testData$binomial_yn)

            fittedModel <- glm(cbind(observedResponse1,observedResponse0) ~
                                 Environment1, family = "binomial",
                               data = testData$binomial_nk_matrix)
            runEverything(fittedModel, testData$binomial_nk_matrix)

            fittedModel <- glm(prop ~ Environment1, family = "binomial",
                               data = testData$binomial_nk_weights,
                               weights = rep(20,200))
            runEverything(fittedModel, testData$binomial_nk_weights)

            fittedModel <- glm(observedResponse ~ Environment1,
                               family = "poisson", data = testData$poisson1)
            runEverything(fittedModel, testData$poisson1)

            fittedModel2 <- glm(observedResponse ~ Environment1,
                                family = "poisson", data = testData$poisson2)
            expectDispersion(fittedModel2)

            ### Weights checks

            # glm gaussian still the same
            fittedModel <- glm(observedResponse ~ Environment1,
                               data = testData$lm, weights = testData$weights)
            expect_s3_class(simulateResiduals(fittedModel), "DHARMa")

            # glm behaves nice, throws a warning that simulate ignores weights for poisson
            fittedModel <- glm(observedResponse ~ Environment1,
                               weights = testData$weights,
                               data = testData$poisson2, family = "poisson")
            expect_warning(simulateResiduals(fittedModel))
          }
)

# MASS::glm.nb --------------------------------------------------------------

test_that("glm.nb works",
          {
            set.seed(1)
            fittedModel <- MASS::glm.nb(observedResponse ~ Environment1,
                                        data = testData$poisson3)
            runEverything(fittedModel, testData$poisson3)

            # glm.nb does not warn, does not seem to simulate according to weights
            fittedModel <- MASS::glm.nb(observedResponse ~ Environment1,
                                        data = testData$poisson2,
                                        weights = testData$weights)
            expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights")
          }
)

# mgcv::gam  --------------------------------------------------------------

test_that("mgcv gam works",
          {
            set.seed(1)

            fittedModel <- mgcv::gam(observedResponse ~ Environment1,
                                     data = testData$lm)
            runEverything(fittedModel, testData$lm)

            fittedModel <- mgcv::gam(observedResponse ~ s(Environment1),
                                     data = testData$lm)
            runEverything(fittedModel, testData$lm)

            fittedModel <- mgcv::gam(observedResponse ~ Environment1,
                                     family = "binomial", data = testData$binomial_10)
            runEverything(fittedModel, testData$binomial_10)

            fittedModel <- mgcv::gam(observedResponse ~ Environment1,
                                     family = "binomial", data = testData$binomial_yn)
            runEverything(fittedModel, testData = testData$binomial_yn)

            fittedModel <- mgcv::gam(cbind(observedResponse1,observedResponse0) ~ Environment1,
                                     family = "binomial",
                                     data = testData$binomial_nk_matrix)
            runEverything(fittedModel, testData = testData$binomial_nk_matrix)

            fittedModel <- mgcv::gam(prop ~ Environment1, family = "binomial",
                                     data = testData$binomial_nk_weights,
                                     weights = rep(20,200))
            runEverything(fittedModel, testData$binomial_nk_weights)

            fittedModel <- mgcv::gam(observedResponse ~ Environment1,
                                     family = "poisson", data = testData$poisson1)
            runEverything(fittedModel, testData$poisson1)

            fittedModel2 <- mgcv::gam(observedResponse ~ Environment1,
                                      family = "poisson", data = testData$poisson2)
            expectDispersion(fittedModel2)

            # mgcv::gam warns about weights
            fittedModel <- mgcv::gam(observedResponse ~ Environment1,
                                     weights = testData$weights,
                                     data = testData$poisson_weights, family = "poisson")
            expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights")
          }
)



# lme4::lmer  --------------------------------------------------------------

test_that("lme4:lmer works",
          {
            set.seed(1)
            fittedModel <- lme4::lmer(observedResponse ~ Environment1 + (1|group),
                                      data = testData$lmm)
            suppressMessages(runEverything(fittedModel, testData$lmm))

            # lmer warns!
            fittedModel <- lme4::lmer(observedResponse ~ Environment1 + (1|group),
                                      data = testData$lm, weights = testData$weights)
            expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights")
          }
)

# lme4::glmer  --------------------------------------------------------------

test_that("lme4:glmer works",
          {
            set.seed(1)
            fittedModel <- lme4::glmer(observedResponse ~ Environment1 + (1|group),
                                       family = "binomial",
                                       data = testData$binomial_10)
            suppressMessages(runEverything(fittedModel, testData$binomial_10))

            fittedModel <- lme4::glmer(observedResponse ~ Environment1 + (1|group),
                                       family = "binomial",
                                       data = testData$binomial_yn)
            suppressMessages( runEverything(fittedModel, testData$binomial_yn))

            fittedModel <- lme4::glmer(cbind(observedResponse1,observedResponse0) ~
                                         Environment1 + (1|group),
                                       family = "binomial",
                                       data = testData$binomial_nk_matrix)
            suppressMessages(runEverything(fittedModel, testData$binomial_nk_matrix))

            fittedModel <- lme4::glmer(prop ~ Environment1 + (1|group),
                                       family = "binomial",
                                       data = testData$binomial_nk_weights,
                                       weights = rep(20,200))
            suppressMessages(runEverything(fittedModel, testData$binomial_nk_weights))

            fittedModel <- lme4::glmer(observedResponse ~ Environment1 +
                                         (1|group) + (1|ID),
                                       family = "poisson",
                                       data = testData$poisson1,
                                       control = lme4::glmerControl(optCtrl = list(
                                         maxfun = 20000)))
            suppressMessages(runEverything(fittedModel, testData$poisson1))

            fittedModel2 <- lme4::glmer(observedResponse ~ Environment1 +
                                          (1|group), family = "poisson",
                                        data = testData$poisson2,
                                        control = lme4::glmerControl(optCtrl = list(
                                          maxfun = 20000)))
            expectDispersion(fittedModel2)

            fittedModel <- lme4::glmer.nb(observedResponse ~ Environment1 +
                                            (1|group), data = testData$poisson1,
                                          control = lme4::glmerControl(
                                            optimizer = "bobyqa",
                                            optCtrl = list(maxfun=20000)))
            suppressMessages(runEverything(fittedModel, testData$poisson1))

            # lme4::glmer warns, OK
            fittedModel <- lme4::glmer(observedResponse ~ Environment1 +
                                         (1|group), family = "poisson",
                                       data = testData$poisson_weights,
                                       weights = testData$weights)
            expect_warning(expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights"),
                           "ignoring prior weights")

            # lme4::glmer.nb warns
            fittedModel <- lme4::glmer.nb(observedResponse ~ Environment1 +
                                            (1|group),
                                          data = testData$poisson_weights,
                                          weights = testData$weights)
            expect_warning(expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights"),
                           "ignoring prior weights")
          }
)



# glmmTMB --------------------------------------------------------------

test_that("glmmTMB works",
          {
            skip_if_not_installed("glmmTMB")
            set.seed(1)

            fittedModel <- glmmTMB::glmmTMB(observedResponse ~ Environment1 +
                                              (1|group), data = testData$lmm)
            runEverything(fittedModel, testData$lmm)

            fittedModel <- glmmTMB::glmmTMB(observedResponse ~ Environment1 +
                                              (1|group), family = "binomial",
                                            data = testData$binomial_10)
            runEverything(fittedModel, testData$binomial_10)

            fittedModel <- glmmTMB::glmmTMB(observedResponse ~ Environment1 +
                                              (1|group), family = "binomial",
                                            data = testData$binomial_yn)
            runEverything(fittedModel, testData$binomial_yn)

            fittedModel <- glmmTMB::glmmTMB(cbind(observedResponse1,
                                                  observedResponse0) ~
                                              Environment1 + (1|group),
                                            family = "binomial",
                                            data = testData$binomial_nk_matrix)
            runEverything(fittedModel, testData$binomial_nk_matrix)

            # overdispersed data: otherwise the betabinomial dispersion runs to the boundary and simulations break
            fittedModel <- glmmTMB::glmmTMB(cbind(observedResponse1,
                                                  observedResponse0) ~
                                              Environment1 + (1|group),
                                            family = glmmTMB::betabinomial(),
                                            data = testData$binomial_nk_weights2)
            runEverything(fittedModel, testData$binomial_nk_weights2)

            fittedModel <- glmmTMB::glmmTMB(prop ~ Environment1 + (1|group),
                                            family = "binomial",
                                            data = testData$binomial_nk_weights,
                                            weights = rep(20,200))
            runEverything(fittedModel, testData$binomial_nk_weights)

            fittedModel <- glmmTMB::glmmTMB(prop ~ Environment1 + (1|group),
                                            family = glmmTMB::betabinomial(),
                                            data = testData$binomial_nk_weights2,
                                            weights = rep(20,200))
            runEverything(fittedModel, testData$binomial_nk_weights2)

            # glmmTMB does not warn, implemented warning in DHARMa
            fittedModel <- glmmTMB::glmmTMB(observedResponse ~ Environment1,
                                            family = "poisson",
                                            data = testData$poisson_weights,
                                            weights = testData$weights)
            expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights")
          }
)


# spaMM::HLfit  --------------------------------------------------------------

test_that("spaMM::HLfit works",
          {
            skip_if_not_installed("spaMM")
            set.seed(1)

            fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 + (1|group),
                                        data = testData$lm)
            runEverything(fittedModel, testData$lm)

            fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 +
                                          (1|group), family = "binomial",
                                        data = testData$binomial_10)
            runEverything(fittedModel, testData$binomial_10)

            fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 + (1|group),
                                        family = "binomial",
                                        data = testData$binomial_yn)
            runEverything(fittedModel, testData$binomial_yn)

            fittedModel <- spaMM::HLfit(cbind(observedResponse1,observedResponse0) ~
                                          Environment1 + (1|group),
                                        family = "binomial",
                                        data = testData$binomial_nk_matrix)
            runEverything(fittedModel, testData$binomial_nk_matrix)

            fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 + (1|group),
                                        family = "poisson",  data = testData$poisson1)
            runEverything(fittedModel, testData$poisson1)

            fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 + (1|group),
                                        family = "poisson",  data = testData$poisson2)
            expectDispersion(fittedModel)

            # spaMM does not warn, but seems to be simulating with correct (heteroskedastic) variance.
            # weights cannot be fit with poisson, because spaMM directly interpretes weights as variance

            # doesn't throw error / warning, but seems intended, see https://github.com/florianhartig/DHARMa/issues/175

            fittedModel <- spaMM::HLfit(observedResponse ~ Environment1 + (1|group),
                                        family = spaMM::negbin(1),
                                        data = testData$poisson_weights,
                                        prior.weights = weights)
            expect_no_warning(res <- simulateResiduals(fittedModel))
            expect_s3_class(res, "DHARMa")
          }
)


# GLMMadaptive  --------------------------------------------------------------

test_that("GLMMadaptive works",
          {
            skip_if_not_installed("GLMMadaptive")
            set.seed(1)

            fittedModel <- GLMMadaptive::mixed_model(fixed = observedResponse ~
                                                       Environment1,
                                                     random = ~ 1 | group,
                                                     data = testData$binomial_10,
                                                     family = binomial())
            runEverything(fittedModel, testData$binomial_10, pearson = FALSE)

            fittedModel <- GLMMadaptive::mixed_model(fixed = observedResponse ~
                                                       Environment1,
                                                     random = ~ 1 | group,
                                                     data = testData$binomial_yn,
                                                     family = binomial())
            runEverything(fittedModel, testData$binomial_yn, pearson = FALSE)

            fittedModel <- GLMMadaptive::mixed_model(fixed =
                                                       cbind(observedResponse1,
                                                             observedResponse0) ~
                                                       Environment1,
                                                     random = ~ 1 | group,
                                                     data = testData$binomial_nk_matrix,
                                                     family = binomial())
            # Does not work yet
            #runEverything(fittedModel, testData)

            # GLMMadaptive doesn't support binomial k/n via weights
            #fittedModel <- GLMMadaptive::mixed_model(fixed = observedResponse ~ Environment1, random = ~ 1 | group, data = testData, family = binomial(), weights = rep(20,200))
            # does not yet work
            # runEverything(fittedModel, testData)

            fittedModel <- GLMMadaptive::mixed_model(fixed = observedResponse ~
                                                       Environment1,
                                                     random = ~ 1 | group,
                                                     data = testData$poisson1,
                                                     family = poisson())
            runEverything(fittedModel, testData$poisson1, pearson = FALSE)

            # GLMMadaptive requires weights according to groups
            weights = rep(c(1,1.1), each = 5)
            fittedModel <- GLMMadaptive::mixed_model(fixed = observedResponse ~
                                                       Environment1,
                                                     random = ~ 1 | group,
                                                     data = testData$poisson_weights,
                                                     family = poisson(),
                                                     weights = weights)
            expect_warning(simulateResiduals(fittedModel), "Model was fit with prior weights")
          }
)


# brms --------------------------------------------------------------

test_that("brms works",
          {
            skip_if_not_installed("brms")
            # cmdstanr backend if CmdStan is available, otherwise brms' default (rstan); skip if the model cannot be compiled
            if(requireNamespace("cmdstanr", quietly = TRUE) && !is.null(tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL))){
              oldOptions = options(brms.backend = "cmdstanr")
              on.exit(options(oldOptions), add = TRUE)
            }
            set.seed(1)
            fittedModel <- tryCatch(brms::brm(observedResponse ~ Environment1 + (1|group), data = testData$lmm),
                                    error = function(e) skip(paste("brms model could not be compiled:", conditionMessage(e))))
            runEverything(fittedModel, testData$lmm, doRefit = FALSE)
            expect_error(getPearsonResiduals(fittedModel), "not supported")
            # REs re-simulated (#574)
            corr = cor(t(getSimulations(fittedModel, nsim = 50, simulateREs = "unconditional")))
            sameGroup = outer(testData$lmm$group, testData$lmm$group, "==")
            expect_gt(mean(corr[sameGroup & upper.tri(corr)], na.rm = TRUE), mean(corr[!sameGroup], na.rm = TRUE) + 0.1)
            # n larger than the number of posterior draws (#591)
            fewDraws = update(fittedModel, chains = 1, iter = 200, refresh = 0)
            expect_message(res <- simulateResiduals(fewDraws), "draws are reused")
            expect_equal(dim(res$simulatedResponse), c(nrow(testData$lmm), 250))

            fittedModel <-  brms::brm(observedResponse|trials(1) ~ Environment1 +
                                        (1|group), family = "binomial",
                                      data = testData$binomial_10)
            runEverything(fittedModel, testData$binomial_10, doRefit = FALSE)

            fittedModel <- brms::brm(observedResponse ~ Environment1 +
                                       (1|group), family = "bernoulli",
                                     data = testData$binomial_yn)
            runEverything(fittedModel, testData$binomial_yn, doRefit = FALSE)

            fittedModel <- brms::brm(observedResponse1|trials(observedResponse1 + observedResponse0)~
                                       Environment1 + (1|group),
                                     family = "binomial",
                                     data = testData$binomial_nk_matrix)
            runEverything(fittedModel, testData$binomial_nk_matrix, doRefit = FALSE)

            fittedModel <- brms::brm(observedResponse~
                                       Environment1 + (1|group),
                                     family = "poisson",
                                     data = testData$poisson1)
            runEverything(fittedModel, testData$poisson1, doRefit = FALSE)

            # censored responses (#687)
            dat = testData$lmm
            limit = median(dat$observedResponse)
            dat$censored = ifelse(dat$observedResponse > limit, "right", "none")
            dat$observedResponse = pmin(dat$observedResponse, limit)
            fittedModel <- brms::brm(observedResponse | cens(censored) ~ Environment1 + (1|group), data = dat)
            expect_no_warning(expect_message(res <- simulateResiduals(fittedModel), "observations are censored"), message = "censored models")
            expect_gt(testUniformity(res, plot = FALSE)$p.value, 0.01)
            expect_gt(testDispersion(res, plot = FALSE)$p.value, 0.01)
          }
)

rm(testData)


# phylolm::pylolm/phyloglm -----------------------------------------------

test_that("phylolm works",
          {
            skip_if_not_installed("phylolm")
            # LM
            set.seed(123456)
            tre1 = ape::rcoal(60)
            taxa = sort(tre1$tip.label)
            b0 = 0; b1 = 1;
            x <- phylolm::rTrait(n = 1, phy = tre1, model = "BM",
                                 parameters = list(ancestral.state = 0,
                                                   sigma2 = 10))
            y <- b0 + b1*x +
              phylolm::rTrait(n = 1, phy = tre1, model = "lambda",
                              parameters = list(ancestral.state = 0, sigma2 = 1,
                                                lambda = 0.5))
            testData = data.frame(trait = y[taxa], predictor = x[taxa],
                                    x = runif(length(y)), y= runif(length(y)))
            fittedModel = phylolm::phylolm(trait ~ predictor, data = testData,
                                           phy = tre1, model = "lambda")

            runEverything(fittedModel, testData = testData, phy = tre1, pearson = FALSE)
          })

test_that("phyloglm works",
          {
            skip_if_not_installed("phylolm")
            #GLM
            set.seed(123456)
            tre = ape::rtree(50)
            x = phylolm::rTrait(n = 1, phy = tre)
            X = cbind(rep(1, 50), x)
            y = phylolm::rbinTrait(n = 1, phy = tre, beta = c(-1,0.5), alpha = 1,
                                   X = X)
            testData = data.frame(trait = y, predictor = x,
                                    x = runif(length(y)), y = runif(length(y)))
            fittedModel = phylolm::phyloglm(trait ~ predictor,
                                            phy = tre, data = testData)

            runEverything(fittedModel,  testData = testData, phy = tre, pearson = FALSE)
          })

test_that("phylolm and phyloglm fitted inside a function work, poisson_GEE stops (#478)",
          {
            skip_if_not_installed("phylolm")
            set.seed(1)
            tree = ape::rtree(40)
            dat = data.frame(x = runif(40), row.names = tree$tip.label)
            dat$y = dat$x + rnorm(40)
            dat$yb = rbinom(40, 1, plogis(dat$x))
            dat$yc = rpois(40, exp(dat$x))
            dat = dat[sample(40), ]
            fitLm = function(d, phylo, mod) phylolm::phylolm(y ~ x, data = d, phy = phylo, model = mod)
            fitGlm = function(d, phylo, meth) phylolm::phyloglm(yb ~ x, data = d, phy = phylo, method = meth)
            for(fittedModel in list(fitLm(dat, tree, "lambda"), fitGlm(dat, tree, "logistic_MPLE"))){
              for(refit in c(FALSE, TRUE)){
                simulationOutput = simulateResiduals(fittedModel, n = 20, refit = refit)
                expect_equal(dim(simulationOutput$simulatedResponse), c(40, 20))
                expect_equal(simulationOutput$observedResponse, fittedModel$y, ignore_attr = TRUE)
              }
              # refits of refits
              expect_equal(coef(getRefit(getRefit(fittedModel, fittedModel$y), fittedModel$y)), coef(fittedModel), tolerance = 1e-4)
              # simulations equal the bootstrap data of phylolm, which refits the model for each simulation
              set.seed(2)
              simulations = getSimulations(fittedModel, nsim = 3)
              set.seed(2)
              expect_equal(simulations, updateFittedCall(fittedModel, boot = 3, save = TRUE)$bootdata, ignore_attr = TRUE)
            }
            # simulations equal the bootstrap data of phylolm for all models whose steps are copied (OU only on
            # ultrametric trees, see getSimulations.phylolm), also with measurement error and tips without data
            ultrametricTree = ape::rcoal(40, tip.label = tree$tip.label)
            fits = list(phylolm::phyloglm(yb ~ x, data = dat, phy = tree, method = "logistic_MLE"),
                        phylolm::phylolm(y ~ x, data = dat[-(1:3), ], phy = ultrametricTree, model = "OUfixedRoot", measurement_error = TRUE),
                        phylolm::phylolm(y ~ x, data = dat, phy = ultrametricTree, model = "OUrandomRoot"))
            fits = c(fits, lapply(c("BM", "kappa", "delta", "EB"), function(m) phylolm::phylolm(y ~ x, data = dat, phy = tree, model = m)))
            for(fittedModel in suppressWarnings(fits)){
              set.seed(2)
              simulations = getSimulations(fittedModel, nsim = 3)
              set.seed(2)
              expect_equal(simulations, suppressWarnings(updateFittedCall(fittedModel, boot = 3, save = TRUE))$bootdata, ignore_attr = TRUE)
            }
            fittedModel = fits[[2]]
            expect_error(getSimulations(fittedModel, nsim = 3), NA)
            ultrametricTree = ape::rcoal(40)
            expect_error(getSimulations(fittedModel, nsim = 3), "does not match the tree used for fitting")
            # y ~ x - 1: simulations use the predictor
            fittedModel = phylolm::phyloglm(yb ~ x - 1, data = dat, phy = tree)
            expect_equal(rowMeans(getSimulations(fittedModel, nsim = 2000)), fittedModel$fitted.values, tolerance = 0.05, ignore_attr = TRUE)
            fittedModel = phylolm::phyloglm(yc ~ x, data = dat, phy = tree, method = "poisson_GEE")
            expect_error(simulateResiduals(fittedModel), "method = \"poisson_GEE\" are not supported")
          })


# INLA and inlabru (#341) -----------------------------------------------

test_that("INLA and inlabru work",
          {
            skip_on_cran()
            skip_if_not_installed("INLA")
            skip_if_not_installed("inlabru")
            skip_if_not_installed("sn") # needed by INLA, not declared by DHARMa, so hidden by R CMD check --as-cran
            INLA::inla.setOption(num.threads = "1:1")
            set.seed(123)
            n = 100
            dat = data.frame(x = runif(n, -1, 1), g = rep(1:10, length.out = n), E = runif(n, 0.5, 2), N = sample(1:5, n, TRUE))
            u = rnorm(10, sd = 0.5)[dat$g]
            dat$y = rpois(n, dat$E * exp(0.5 + dat$x + u))
            dat$k = rbinom(n, dat$N, plogis(dat$x + u))
            cc = list(config = TRUE)

            # Poisson with E: fitted values at population level, i.e. without the random effect
            fit = INLA::inla(y ~ x + f(g, model = "iid"), family = "poisson", data = dat, E = E, control.compute = cc)
            expect_equal(do.call(nlme::getData, list(fit), envir = baseenv()), getData(fit)) # #676
            res = simulateResiduals(fit, n = 100)
            expect_equal(dim(res$simulatedResponse), c(n, 100))
            expect_equal(res$observedResponse, dat$y)
            expect_equal(res$fittedPredictedResponse, dat$E * exp(drop(cbind(1, dat$x) %*% fit$summary.fixed$mean)))
            expect_identical(simulateResiduals(fit, n = 100)$scaledResiduals, res$scaledResiduals)
            expect_gt(testUniformity(res, plot = FALSE)$p.value, 0.001)
            expect_gt(testDispersion(res, plot = FALSE)$p.value, 0.001)
            expect_no_error(plotResiduals(res, form = ~x))

            # binomial with Ntrials: observed and fitted response are numbers of successes
            fit = INLA::inla(k ~ x + f(g, model = "iid"), family = "binomial", data = dat, Ntrials = N, control.compute = cc)
            res = simulateResiduals(fit, n = 100)
            expect_equal(res$fittedPredictedResponse, dat$N * plogis(drop(cbind(1, dat$x) %*% fit$summary.fixed$mean)))
            expect_true(all(res$simulatedResponse <= dat$N))
            expect_equal(res$fittedResiduals, dat$k - res$fittedPredictedResponse)
            datN0 = dat; datN0$N[1] = 0; datN0$k[1] = 0
            expect_error(simulateResiduals(INLA::inla(k ~ x, family = "binomial", data = datN0, Ntrials = N, control.compute = cc)), "Ntrials = 0")

            # zero-inflated Poisson: fitted values include the zero probability
            fit = INLA::inla(y ~ x, family = "zeroinflatedpoisson1", data = dat, E = E, control.compute = cc)
            expect_equal(getFitted(fit), dat$E * exp(drop(cbind(1, dat$x) %*% fit$summary.fixed$mean)) * (1 - fit$summary.hyperpar[1, "mean"]))
            expect_error(getFitted(INLA::inla(y ~ x, family = "zeroinflatedpoisson1", data = dat, E = E, control.family = list(hyper = list(prob = list(initial = 0, fixed = TRUE))), control.compute = cc)), "fixed likelihood hyperparameters")

            # inla.stack with rows for predictions (NA response): only the observed rows are used
            stk = INLA::inla.stack(data = list(y = c(dat$y, rep(NA, 5)), e = c(dat$E, rep(1, 5))), A = list(1),
                                   effects = list(list(Intercept = 1, x = c(dat$x, rep(0, 5)), g = c(dat$g, 1:5))))
            fitStack = INLA::inla(y ~ 0 + Intercept + x + f(g, model = "iid"), family = "poisson", data = INLA::inla.stack.data(stk),
                                  E = e, control.predictor = list(A = INLA::inla.stack.A(stk)), control.compute = cc)
            res = simulateResiduals(fitStack, n = 100)
            expect_equal(res$observedResponse, dat$y)
            expect_error(plotResiduals(res, form = ~x), "not a data.frame")

            # inlabru
            fitBru = inlabru::bru(~ Intercept(1) + x + re(g, model = "iid"), inlabru::bru_obs(y ~ ., family = "poisson", data = dat, E = dat$E))
            expect_equal(do.call(nlme::getData, list(fitBru), envir = baseenv()), getData(fitBru)) # #676
            res = simulateResiduals(fitBru, n = 100)
            expect_equal(res$observedResponse, dat$y)
            expect_equal(res$fittedPredictedResponse, dat$E * exp(drop(cbind(1, dat$x) %*% fitBru$summary.fixed$mean)))

            # not supported
            fit = INLA::inla(y ~ x + f(g, model = "iid"), family = "poisson", data = dat, E = E, control.compute = cc)
            expect_error(simulateResiduals(INLA::inla(y ~ x, family = "poisson", data = dat)), "control.compute = list\\(config = TRUE\\)")
            expect_error(simulateResiduals(fit, simulateREs = "unconditional"), "only conditional simulations")
            expect_error(simulateResiduals(fit, refit = TRUE), "refits are not supported")
            expect_error(simulateResiduals(INLA::inla(y ~ x, family = "zeroinflatedpoisson0", data = dat, control.compute = cc)), "zeroinflatedpoisson0 is not supported")
            expect_error(simulateResiduals(INLA::inla(y ~ x, family = "poisson", data = dat, weights = rep(2, n), control.compute = cc)), "weights are not supported")
            expect_error(simulateResiduals(INLA::inla(k ~ x, family = "poisson", data = dat, Ntrials = N, control.compute = cc)), "Ntrials is not supported")
            expect_error(simulateResiduals(INLA::inla(y ~ x, family = "poisson", data = dat, inla.mode = "classic", control.compute = cc)), "inla.mode")
            expect_error(simulateResiduals(INLA::inla(log(y + 1) ~ x, family = "gaussian", data = dat, control.family = list(hyper = list(prec = list(initial = 0, fixed = TRUE))), control.compute = cc)), "fixed likelihood hyperparameters")
          })
