d <- data.frame(x = runif(20000, 0, 4))
d$y <- rpois(nrow(d), exp(d$x))
po <- gam(y ~ x, data = d, family = poisson())
d$y <- rnbinom(nrow(d), size = 3, mu = exp(d$x))
nb_fit <- gam(y ~ x, data = d, family = nb(theta = 3))
d$y <- d$x + rnorm(nrow(d))
ga <- gam(y ~ x, data = d)
bins <- seq(min(d$y) - 1, max(d$y) + 1, length.out = 102)
measure("Poisson rootogram, 20000 rows and 101 bins",
  function() rootogram(po, max_count = 100L), 5L)
measure("Negative binomial rootogram, 20000 rows and 101 bins",
  function() rootogram(nb_fit, max_count = 100L), 5L)
measure("Gaussian rootogram, 20000 rows and 101 bins",
  function() rootogram(ga, breaks = bins), 5L)
