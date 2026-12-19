d <- data.frame(x = runif(1200), f = factor(rep(1:12, each = 100)))
d$y <- with(d, sin(5 * x) * as.numeric(f) / 10 + rnorm(length(x), sd = .1))
m <- gam(y ~ f + s(x, by = f, k = 10), data = d, method = "REML")
measure("66 smooth differences, 30 points and 1000 draws",
  function() difference_smooths(m, select = "s(x)", n = 30,
    interval = "simultaneous", n_sim = 1000, seed = 41), 5L)
measure("12 derivatives, 30 points and 1000 draws",
  function() derivatives(m, n = 30, interval = "simultaneous", n_sim = 1000))
