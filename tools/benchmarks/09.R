d <- data.frame(x = runif(2000), y = rnorm(2000))
m <- gam(y ~ s(x, k = 10), data = d)
make_plot <- function() posterior_predictive_plot(m, n = 20, seed = 21,
  scalable = TRUE)
measure("Scalable predictive plot, 2000 rows and 20 draws", make_plot, 5L)
p <- make_plot()
env <- rlang::get_env(p$mapping$x)
print(c(retains_model = exists("model", env, inherits = FALSE),
  retains_sampler = exists("sampler", env, inherits = FALSE)))
if (requireNamespace("lobstr", quietly = TRUE)) {
  print(c(plot_bytes = as.numeric(lobstr::obj_size(p))))
}
