## New features

* Families that model a group of rows jointly can now supply a
  `gratia_grouped()` function. For counts with a fixed total,
  `fitted_values()`, `add_fitted()` and `fitted_samples()` return category
  probabilities or expected counts on the response scale.

  By default, standard errors and Gaussian draws retain the whole-group
  jackknife adjustment selected during fitting. With `unconditional = TRUE`,
  they also include smoothing parameter uncertainty when available.

  On the link scale, `fitted_values()` and `fitted_samples()` return every
  linear predictor in formula order. Families can name the equations
  with `gratia_predictors`.

  `add_residuals()` returns one marginal residual per row. In both
  ordinary and scalable plots, the residual panel uses fitted category
  probabilities and the observed-versus-fitted panel uses expected counts.

* For these families, `simulate()`, `predicted_samples()`, `posterior_samples()`
  and posterior predictive checks draw all categories together. At new data
  supply `group`, `category` and one total per group in `totals`.

  Named coefficient draws are matched to the fitted coefficients. Unnamed
  draws use model order. Both modes of `posterior_predictive_plot()` keep
  the original draw identifiers and their chain and iteration mapping.

  Grouped fits without smooths default to the family backend for
  Metropolis-Hastings sampling.

* A family can set `gratia_mh_unavailable` to explain why it cannot supply
  a valid Metropolis-Hastings target. All three backends check this field
  before starting a chain.
