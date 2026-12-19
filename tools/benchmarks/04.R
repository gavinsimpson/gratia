d <- data.frame(x = runif(1200), f = factor(rep(1:12, each = 100)))
d$y <- with(d, sin(5 * x) * as.numeric(f) / 10 + rnorm(length(x), sd = .1))
m <- gam(y ~ f + s(x, by = f, k = 10), data = d, method = "REML")
measure("12 smooth bands, 100 points, 1000 draws, component only", function() {
  smooth_estimates(m, n = 100, interval = "simultaneous", n_sim = 1000,
    overall_uncertainty = FALSE, seed = 41)
})
measure("12 smooth bands including mean uncertainty", function() {
  smooth_estimates(m, n = 100, interval = "simultaneous", n_sim = 1000,
    overall_uncertainty = TRUE, seed = 41)
})
