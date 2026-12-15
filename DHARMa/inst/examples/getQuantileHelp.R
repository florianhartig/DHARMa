# PIT residuals for a Poisson response, from 250 simulations per observation
lambda = rep(3, 100)
observed = rpois(100, lambda)
simulations = replicate(250, rpois(100, lambda))
res = getQuantile(simulations, observed, integerResponse = TRUE) # integerResponse is only used for method = "traditional"
hist(res) # approximately uniform for a correct model
