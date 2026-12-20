## New features

* Families that model a group of rows jointly can now supply a
  `gratia_grouped()` function. For counts with a fixed total,
  `fitted_values()`, `add_fitted()` and `fitted_samples()` return category
  probabilities or expected counts. `add_residuals()` returns one marginal
  residual per row.

* For these families, `simulate()`, `predicted_samples()`, `posterior_samples()`
  and posterior predictive checks draw all categories together. At new data
  supply `group`, `category` and one total per group in `totals`.
