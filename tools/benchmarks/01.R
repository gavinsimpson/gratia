# Five observations per group, with groups interleaved in the input.
g <- rep(sample.int(2000L), 5L)
block <- list(B = matrix(1, length(g), 1L), group = g, covariance = matrix(.5))
measure("Random intercepts, 2000 groups, 3 draws",
  function() random_effect_block_draws(block, 3L))
block$B <- cbind(1, runif(length(g)))
block$covariance <- matrix(c(.4, .1, .1, .6), 2L)
measure("Random intercepts and slopes, 2000 groups, 3 draws",
  function() random_effect_block_draws(block, 3L))
