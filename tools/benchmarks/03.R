m <- gam(mpg ~ s(wt, k = 5), data = mtcars, method = "REML")
B <- post_draws(m, n_draws = 100, seed = 37)
prep <- posterior_likelihood_prepare(m,
  sampling_args = list(method = "user", draws = B))
rows <- seq_len(nrow(prep$X))
measure("32 Gaussian LOO callbacks, 100 draws", function() {
  vapply(rows, function(i) {
    posterior_likelihood_loo_loglik(data.frame(.gratia_row = i), prep)
  }, numeric(nrow(B)))
}, 5L)
measure("Gaussian log likelihood, 32 rows, 100 draws", function() {
  posterior_likelihood_evaluate(prep, rows)
})
B <- post_draws(m, n_draws = 300, seed = 37)
context <- lss_prediction_context(m)
measure("Gaussian fitted table, 32 rows, 300 draws", function() {
  distribution_fitted_draws(context, B, "parameters", "response")
})
