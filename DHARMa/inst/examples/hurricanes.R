\donttest{
# Loading hurricanes dataset

library(DHARMa)

data(hurricanes)
str(hurricanes)

# this is the model fit by Jung et al.
if(requireNamespace("glmmTMB", quietly = TRUE)){
library(glmmTMB)
originalModel = glmmTMB(alldeaths ~ scale(MasFem) *
                             (scale(Minpressure_Updated_2014) + scale(NDAM)),
                           data = hurricanes, family = nbinom2)

# no significant deviation in the general DHARMa plot
res <- simulateResiduals(originalModel)
plot(res)

# but residuals ~ NDAM look odd, which was pointed out by Bob O'Hara in a blog post after
# publication of the paper: the outer quantile lines are hump-shaped (test not significant)
plotResiduals(res, hurricanes$NDAM)

# test for temporal autocorrelation per year (here not significant at 0.05)
res2 = recalculateResiduals(res, group = hurricanes$Year)
testTemporalAutocorrelation(res2, time = sort(unique(hurricanes$Year)))

# task: try to address these issues - in many instances, this will 
# make the MasFem predictor n.s.
}
}