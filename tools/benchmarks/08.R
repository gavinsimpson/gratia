d <- data.frame(x = runif(800), z = runif(800), g = factor(rep(1:4, 200)))
d$y <- rpois(nrow(d), exp(d$x + d$z + as.numeric(d$g) / 5))
m <- gam(y ~ g * x + z, family = poisson(), data = d, method = "REML")
B <- post_draws(m, n_draws = 1000, seed = 41)
compare <- function(interval) conditional_differences(m, by = "g",
  condition = list(x = seq(0, 1, length.out = 15), z = seq(0, 1, length.out = 15)),
  uncertainty = "simulation", method = "user", draws = B, interval = interval,
  simultaneous_scope = "all")
measure("4 groups, 15 by 15 grid, 1000 draws, pointwise",
  function() compare("confidence"), 5L)
measure("4 groups, 15 by 15 grid, 1000 draws, simultaneous",
  function() compare("simultaneous"), 5L)
