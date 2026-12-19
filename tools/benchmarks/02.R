# Distinct powers are common when the power has its own predictor. At zero
# the CDF is the point mass, so this also exercises the actual dispatch loop.
powers <- seq(1.05, 1.95, length.out = 5000L)
measure("Tweedie CDF at zero, 5000 distinct powers",
  function() fitted_tweedie_cdf(0, 2, powers, .8), 5L)
measure("Tweedie quantile at zero, 5000 distinct powers",
  function() fitted_tweedie_quantile(0, 2, powers, .8), 5L)
