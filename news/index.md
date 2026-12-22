# Changelog

## gratia (development version)

### New features

- Families that model a group of rows jointly can now supply a
  `gratia_grouped()` function. For counts with a fixed total,
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md),
  [`add_fitted()`](https://gavinsimpson.github.io/gratia/reference/add_fitted.md)
  and
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  return category probabilities or expected counts on the response
  scale.

  By default, standard errors and Gaussian draws retain the whole-group
  jackknife adjustment selected during fitting. With
  `unconditional = TRUE`, they also include smoothing parameter
  uncertainty when available.

  On the link scale,
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  and
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  return every linear predictor in formula order. Families can name the
  equations with `gratia_predictors`.

  [`add_residuals()`](https://gavinsimpson.github.io/gratia/reference/add_residuals.md)
  returns one marginal residual per row. In both ordinary and scalable
  plots, the residual panel uses fitted category probabilities and the
  observed-versus-fitted panel uses expected counts.

- For these families,
  [`simulate()`](https://gavinsimpson.github.io/gratia/reference/simulate.md),
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md),
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  and posterior predictive checks draw all categories together. At new
  data supply `group`, `category` and one total per group in `totals`.

  Named coefficient draws are matched to the fitted coefficients.
  Unnamed draws use model order. Both modes of
  [`posterior_predictive_plot()`](https://gavinsimpson.github.io/gratia/reference/posterior_predictive_plot.md)
  keep the original draw identifiers and their chain and iteration
  mapping.

  Grouped fits without smooths default to the family backend for
  Metropolis-Hastings sampling.

- A family can set `gratia_mh_unavailable` to explain why it cannot
  supply a valid Metropolis-Hastings target. All three backends check
  this field before starting a chain.

## gratia 0.12.2

### User visible changes

- The lower and upper 3D interval surfaces in
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  now use a darker fill (`#344054`) at 42% opacity so the bounds are
  easier to see against the default grey background
  ([\#448](https://github.com/gavinsimpson/gratia/issues/448)).

- [`rtw()`](https://gavinsimpson.github.io/gratia/reference/rtw.md) now
  draws one Gamma total per observation with a positive event count.
  This reduces memory use and preserves the Tweedie distribution, but
  simulations with a fixed seed can give different values. This also
  affects later draws from the same random number stream.

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md),
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  and
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  now reuse one set of joint coefficient draws for simulated
  simultaneous bands. Each smooth or comparison retains its own critical
  value. With a fixed seed, bands after the first can differ from
  previous versions.

### Performance improvements

- [`random_effect_samples()`](https://gavinsimpson.github.io/gratia/reference/random_effect_samples.md)
  now groups rows and factors each covariance matrix once. Marginal
  response simulations reuse these calculations across draws, preserving
  the order of the random effects.

- Tweedie probability and quantile calculations now group observations
  by their fitted power once. This reduces repeated searches when the
  power varies between observations.

- [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  and leave-one-out calculations now evaluate common response densities
  for many coefficient draws at once.
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  builds prediction tables in batches when a design matrix is available.

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now uses only the coefficients that contribute to each smooth and its
  uncertainty when calculating simultaneous bands. The smooths still
  share the same joint coefficient draws.

- [`rootogram()`](https://gavinsimpson.github.io/gratia/reference/rootogram.md)
  reuses fitted means and sums probabilities one bin at a time. Gaussian
  rootograms reuse the cumulative probabilities at shared bin
  boundaries.

- [`conditional_differences()`](https://gavinsimpson.github.io/gratia/reference/conditional_differences.md)
  now simulates groups together in blocks of conditioning values. This
  avoids storing a table of every fitted draw while retaining exact
  pointwise quantiles and simultaneous bands.

- [`posterior_predictive_plot()`](https://gavinsimpson.github.io/gratia/reference/posterior_predictive_plot.md)
  now reuses prediction matrices and response generators across
  replications for common GAM families in scalable mode. The returned
  plot no longer keeps the model and sampler in its mappings.

- [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  now groups fitted rows by draw once when simulating responses with
  AR(1) errors. This avoids scanning all draws for each replicated
  response vector.

- Marginal predictions with identity, log and probit links now skip
  quadrature setup when a closed form is available. Other links reuse
  quadrature rules and request finer rules only when needed.

### New features

- [`draw.basis()`](https://gavinsimpson.github.io/gratia/reference/draw.basis.md)
  now supports `surface = "3d"` for smooths of two, three or four
  covariates. Use `surface_3d` to adjust the view across all panels.

- Set `contour_labels = TRUE` in
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md) or
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  to label contour lines on 2D surfaces. This option uses the
  geomtextpath package
  ([\#210](https://github.com/gavinsimpson/gratia/issues/210)).

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md),
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md),
  and
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  now support tube simultaneous bands for one-dimensional cubic
  B-splines (`bs = "bs"`), cyclic cubic regression splines
  (`bs = "cc"`), and cyclic cubic P-splines (`bs = "cp"`). Derivative
  calculations wrap around the fitted period when a finite-difference
  stencil crosses one of its endpoints.

### Bug fixes

- The
  [`random_effect_samples()`](https://gavinsimpson.github.io/gratia/reference/random_effect_samples.md)
  regression test now allows for rounding differences in matrix products
  for factor smooths. It checks the order of the draws and the exact
  state of the random number generator after sampling.

- [`post_draws()`](https://gavinsimpson.github.io/gratia/reference/post_draws.md),
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md),
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  and
  [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  now advance the random-number stream when no seed is supplied, as does
  [`mh_draws()`](https://gavinsimpson.github.io/gratia/reference/mh_draws.md)
  with multiple chains. An explicit seed restores the previous state
  even if the session had no random seed.

- [`simulate()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  and
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md)
  now reject explicit data for
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) models with AR1
  correlation. Previously supplying the fitting data explicitly produced
  independent responses.

- [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  now records the original row positions after subsetting for both
  [`na.omit()`](https://rdrr.io/r/stats/na.fail.html) and
  [`na.exclude()`](https://rdrr.io/r/stats/na.fail.html). Omitted
  observations no longer shift the indices of subsequent observations.

- [`vcov()`](https://rdrr.io/r/stats/vcov.html) now honours
  `untransformed = TRUE` for SCAM models regardless of package load
  order. This returns the covariance on the scale used to fit the model
  for both Bayesian and frequentist estimates.

- Marginal diagnostics for lme4 models fitted with
  [`na.exclude()`](https://rdrr.io/r/stats/na.fail.html) now simulate on
  the retained rows and restore missing positions once. Previously the
  weights and simulated responses could have different lengths.

- Diagnostics for
  [`mgcv::scat()`](https://rdrr.io/pkg/mgcv/man/scat.html) now require
  more than one degree of freedom for a finite mean and more than two
  for Pearson residuals. PIT and quantile residuals remain available at
  lower degrees of freedom.

- **Multinomial residual plots**

  [`residuals_linpred_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_linpred_plot.md)
  now shows each scalar residual once against the log odds of category 1
  relative to category 0, as in the scalable plot. Both plots identify
  the comparison on the horizontal axis.

  [`residuals_covariate_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_covariate_plot.md)
  and
  [`scalable_residuals_covariate_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_covariate_plot.md)
  now label each surrogate residual panel with its category, including
  category 0.

- GLM diagnostics now recover the response from the model frame when
  [`stats::glm()`](https://rdrr.io/r/stats/glm.html) was called with
  `y = FALSE`. For paired binomial counts, plots and residuals use the
  observed proportion for each fitting row.

- [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  now separates observed and fitted responses by family for grouped
  models even when the residuals are pooled. The ordinary plot with
  DHARMa-style residuals previously combined responses on different
  scales.

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  now centres Gaussian rootogram bars and the fitted curve on the
  midpoint of each bin, including bins of unequal width. Count
  rootograms retain their integer positions.

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  and
  [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  now match covariate names exactly. Selecting `x` leaves `x2` in the
  conditioning grid, and simulated results retain variables such as
  `index`.

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md),
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  and
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  now reject misplaced interval arguments instead of silently using the
  default coverage. Use `ci_level` for fitted values and `level` for
  derivatives.

- [`add_confint()`](https://gavinsimpson.github.io/gratia/reference/add_confint.md)
  now removes the old simultaneous calibration and curve critical values
  when replacing a smooth’s tube band with pointwise limits. The
  interval metadata describe the new coverage and method.

- [`confint()`](https://rdrr.io/r/stats/confint.html) now shifts and
  transforms each distributional smooth using its own predictor and the
  parameter scale reported by
  [`family_parameters()`](https://gavinsimpson.github.io/gratia/reference/family_parameters.md).
  For example, the second predictor of
  [`mgcv::gaulss()`](https://rdrr.io/pkg/mgcv/man/gaulss.html) gives
  standard deviations. Shared smooths require an explicit choice of
  transformation.

- With `dist = NULL`,
  [`too_far()`](https://gavinsimpson.github.io/gratia/reference/too_far.md)
  now marks no observations for exclusion and
  [`too_far_to_na()`](https://gavinsimpson.github.io/gratia/reference/too_far_to_na.md)
  leaves the input unchanged.

- For a two-dimensional smooth with a factor `by` variable,
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now measures distance to observations at that level. Observations from
  other levels no longer keep unsupported regions visible in the
  estimates or 3D plots. These surfaces keep separate panels even when
  factor-by curves are grouped.

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  now matches smooth types and basis sizes to the terms that remain in
  the model summary when `random_effects = FALSE`.

- [`fitted_moments()`](https://gavinsimpson.github.io/gratia/reference/fitted_moments.md)
  now handles a single prediction row with category scores for ordinal
  and multinomial models.

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  now returns one binary observation when `n = 1`. Previously it passed
  the success probability to
  [`rbinom()`](https://rdrr.io/r/stats/Binomial.html) as the number of
  draws.

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  now uses the fitted model to select the smooths and group effects that
  enter each comparison. This prevents unrelated smooths from entering
  the difference and gives the correct group contrast with different
  factor codings and exact smooth selections. Thanks to
  [@chenyangsu](https://github.com/chenyangsu) for reporting the issue
  and proposing a fix
  ([\#449](https://github.com/gavinsimpson/gratia/issues/449)).

- Metropolis–Hastings sampling and
  [`variance_comp()`](https://gavinsimpson.github.io/gratia/reference/variance_comp.md)
  now include the lower bounds on smoothing penalties set by `min.sp`.
  They report an error if the fitted bounds cannot be recovered safely.

- For crossed random effects fitted by
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) with
  `discrete = TRUE`,
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md),
  [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md),
  [`ale()`](https://gavinsimpson.github.io/gratia/reference/ale.md) and
  Metropolis–Hastings sampling now match coefficients to the correct
  combinations of factor levels.

- The default Metropolis–Hastings sampler now rejects fits with `H`,
  `paraPen` or a pre-fit `G` object to avoid omitting penalties. It and
  [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  reject GAM components from
  [`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) because these
  can omit residual dependence.

- [`simulate()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  and
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md)
  now use the log Poisson intensity when generating responses from
  [`mgcv::ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html) models. Passing
  the expected response to the generator could inflate the simulated
  counts.

- [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  and posterior predictive checks for
  [`mgcv::mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html) now use the
  covariance matrix from each coefficient draw. Previously they used the
  fitted covariance for every replicate.

- For paired binomial counts,
  [`simulate()`](https://gavinsimpson.github.io/gratia/reference/simulate.md),
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  and residual diagnostics now use the sum of successes and failures as
  the trial count. Replication weights no longer inflate this count.

- Gamma mixed models fitted with lme4 or gamm4 now use the estimated
  dispersion for conditional residual diagnostics. Posterior response
  draws from gamm4 also use this dispersion while retaining the fitted
  scale of random effects.

- Marginal Gaussian simulations for weighted lme4 and gamm4 models now
  scale residuals by the inverse square root of the precision weights.
  Observations in the same group still share each simulated group
  effect.

- Conditional
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  for glmmTMB now restores fixed and shared coefficients from the fitted
  parameter map before computing the mean, dispersion and zero-inflation
  probability.

- [`rootogram()`](https://gavinsimpson.github.io/gratia/reference/rootogram.md)
  now includes fitting-call offsets in expected frequencies. It rejects
  inverse Gaussian and quasi-Poisson models, which previously matched
  other families.

- For censored GAM responses,
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md),
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md)
  and
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  now allow simulated deviance references when the fitted family
  supplies a censoring rule for new observations. Without that rule they
  default to randomised quantile residuals calculated from the censoring
  bounds.

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now checks pointwise response intervals for inverse, inverse-squared
  and square-root links, including grouped families. It directs users to
  the link scale when transforming the limits would give a misleading
  interval.

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  and `variance_comp(type = "terms")` now match terms to retained
  coefficients when mgcv drops redundant columns from shared formulas.
  Estimates, uncertainty and predictor labels use the same fitted
  columns.

- [`conditional_values()`](https://gavinsimpson.github.io/gratia/reference/conditional_values.md)
  and
  [`conditional_differences()`](https://gavinsimpson.github.io/gratia/reference/conditional_differences.md)
  now treat exact factor levels such as `"c"` as values even when a
  function has the same name. A single comparison level no longer
  selects every pair.

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  now gives distinct distribution parameters, categories, responses and
  families separate panels in conditional plots. Curves and ribbons no
  longer join values from different quantities.

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  and
  [`smooth_data()`](https://gavinsimpson.github.io/gratia/reference/smooth_data.md)
  keep full precision for the third and later coordinates of a smooth.
  Rounding before prediction could merge distinct slices or move them
  outside the observed range.

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  now accepts `frequentist` and its documented alias `freq` for both
  delta intervals and Gaussian simulation. Previously the delta method
  ignored `frequentist` and simulation rejected `freq`.

- [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  now evaluates binomial log probabilities directly from the linear
  predictor for standard links. This preserves extreme tail
  probabilities, trial counts and replication weights.

## gratia 0.12.1

CRAN release: 2026-11-23

### CRAN submission

- Version 0.12.0 went unreleased because the test suite took over 16
  minutes during CRAN’s Windows incoming check. Version 0.12.1 includes
  the changes planned for 0.12.0 and runs a shorter set of
  representative tests on CRAN. The full suite remains available locally
  and in GitHub Actions.

### User visible changes

- **Breaking change:** gratia has removed its
  [`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html) re-export
  and the methods it registered for that generic. Use
  [`gratia::fixed_effects()`](https://gavinsimpson.github.io/gratia/reference/fixed_effects.gam.md)
  for GAMs, GAMMs, GLMs and linear models supported by gratia. For
  models fitted directly with nlme or lme4, use
  [`nlme::fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html) or
  [`lme4::fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html),
  respectively.

- Help examples use fewer model fits and repeated plots to focus on each
  function’s main use and reduce execution time.

- gratia no longer requires ggokabeito; default plot colours and their
  ordering are unchanged. Unused curl and svglite suggestions have been
  removed, and ggdist, distributional and hexbin are now listed as
  website dependencies because they are used only in a website article.

- `grouped_by` is deprecated in
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md).
  Include `"factor-by"` in the new `grouped` argument to overlay
  factor-by curves, or omit it to draw them separately. Explicit uses of
  `grouped_by` still update factor-by grouping, including ordered
  factors, while retaining the requested grouping of `sz` and `fs`
  curves.

- [`draw.basis()`](https://gavinsimpson.github.io/gratia/reference/draw.basis.md)
  now draws contour lines on surface plots by default
  (`contour = TRUE`), matching
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md).
  Use `contour = FALSE` to restore the previous appearance.

- **Plot appearance and theme migration**

  Plot aesthetic arguments for colours, opacity and line widths are
  deprecated in favour of ggplot2 component themes
  ([\#215](https://github.com/gavinsimpson/gratia/issues/215)). Existing
  default appearances are unchanged, and explicitly supplied arguments
  remain fixed overrides during migration.

  Apply [`theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  with `&` to every panel in a patchwork, or with `+` to a single plot.
  For example, replace `smooth_col` with
  `geom.gratia.smooth = element_geom(colour = ...)` and `ci_alpha` with
  `gratia.alpha.interval` inside
  [`theme()`](https://ggplot2.tidyverse.org/reference/theme.html). See
  [`gratia_theme_get()`](https://gavinsimpson.github.io/gratia/reference/gratia_theme_get.md)
  and the Customising gratia plots article for migration examples.

  gratia now requires ggplot2 \>= 4.0.3 and patchwork \>= 1.3.2.

- Native [`mgcv::scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html)
  smooth estimation, drawing and
  [`confint()`](https://rdrr.io/r/stats/confint.html) now default to
  `overall_uncertainty = FALSE`. An explicit request for unavailable
  overall mean uncertainty warns once
  ([\#372](https://github.com/gavinsimpson/gratia/issues/372),
  [\#373](https://github.com/gavinsimpson/gratia/issues/373)).

- **Sampling arguments (breaking changes)**

  **Breaking change:** Sampling functions now use `n_draws` for the
  total retained draw count and `n_grid` for automatically constructed
  evaluation grids. Sampling controls must be named. Obsolete names,
  including `n`, `n_sim`, `n_vals`, `freq`, `newdata`, and `ncores`,
  produce migration errors.

  [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  takes `model` rather than `object`; `add_*()` sampling helpers take
  `data` rather than `object`. See the [sampling migration
  guide](https://gavinsimpson.github.io/gratia/articles/sampling-migration.html).

  Coefficient and `*_samples()` functions require an explicit `n_draws`
  when generating draws; supplied coefficient draws determine their own
  count and chains. Likelihood, LOO, WAIC and bayesplot wrappers use
  `n_draws` with their documented defaults.

  Derivative sampling now defaults to a grid resolution of 200, matching
  smooth sampling; supply `n_grid = 100` for the previous derivative
  resolution.

  Gaussian threads use `n_threads`, while `n_cores` limits concurrent MH
  chains. Explicit controls that do not apply to the selected sampler
  are rejected.

- **Fitted quantities (breaking changes)**

  **Breaking change:**
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  now defaults to all distribution parameters represented by predictors,
  matching
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md).
  Request `quantity = "expectation"` for the expected response, on the
  response scale only. Both functions use explicit parameter names,
  including for scalar models.

  Gaussian location-scale models return standard deviation rather than
  reciprocal standard deviation; GEV location is labelled separately
  from expectation. Multivariate responses and categories have separate
  `.y` and `.category` identifiers.

  Global family parameters remain fixed during coefficient sampling.
  Unknown general families require a natural-parameter or expectation
  specification; their first predictor remains available on the link
  scale ([\#426](https://github.com/gavinsimpson/gratia/issues/426)).

- Gaussian coefficient sampling for
  [`mgcv::scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html) fits with
  linear inequality constraints now warns that the draws need not
  satisfy the fitted shapes. Metropolis-Hastings sampling now gives an
  explicit error because its proposals and likelihood calculation do not
  enforce those constraints.

- gratia has a new neon hex logo. The pkgdown site uses the pink g from
  the logo as its favicon.

- **Covariate scales in plots**

  **Breaking change:** Parametric plots now use covariates as evaluated
  in the model: `log(x)` is plotted against `log(x)`, with a matching
  axis label. Use `back_transform = TRUE` in
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md),
  [`assemble.gam()`](https://gavinsimpson.github.io/gratia/reference/assemble.gam.md),
  [`draw.parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/draw.parametric_effects.md)
  or
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  to use original covariates for interaction axes, tensor products, rugs
  and conditioning facets
  ([\#412](https://github.com/gavinsimpson/gratia/issues/412)).
  Multi-column basis expansions retain their original covariate axes,
  and changing the coordinate scale leaves effects and their intervals
  unchanged.

  The `transform` argument of
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  is deprecated. Replace it with `back_transform = !transform`
  ([\#412](https://github.com/gavinsimpson/gratia/issues/412)).

- **Breaking change:**
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`assemble.gam()`](https://gavinsimpson.github.io/gratia/reference/assemble.gam.md)
  now default to `parametric = NULL`, including parametric terms
  alongside smooths when `select = NULL`; the extra panels can change
  plot layouts and the number of plots returned by
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  or `draw(wrap = FALSE)`. Selecting smooths explicitly continues to
  draw only those smooths, unless `parametric = TRUE` is supplied. Use
  `parametric = FALSE` to restore the previous default.

- Parametric effect intervals now include intercept uncertainty and its
  covariance with the term, while partial estimates are unchanged. Use
  `overall_uncertainty = FALSE` in
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md),
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md) or
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  to recover term-only intervals. Each term uses the intercept of its
  own linear predictor; models without an intercept are unaffected.

- Derivative functions now choose the finite-difference step
  automatically when `eps = NULL`, using the fitted covariate range,
  derivative order and difference method. This reduces rounding error in
  second derivatives. Supply a positive `eps` to specify an absolute
  step size.

- [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  now automatically uses scalable plots when at least 10,000
  observations were used for fitting. Set `scalable = TRUE` or `FALSE`
  to override this behaviour, or change `scalable_threshold`.

- Explicit `xlab = NULL` and `ylab = NULL` now request default axis
  labels for continuous-covariate `fs` plots and random-effect tensor
  curves, consistent with other univariate smooths. Previously, explicit
  `NULL` suppressed these labels
  ([\#308](https://github.com/gavinsimpson/gratia/issues/308)).

- **Tweedie distribution calculations**

  Tweedie cumulative distribution functions now use fast Poisson-Gamma
  mixtures for `1 < p < 2` instead of requiring the tweedie package
  ([\#410](https://github.com/gavinsimpson/gratia/issues/410)). The
  Gamma case (`p = 2`) uses native R distribution functions.

  Mixture calculations warn and return available approximations when
  their work or accuracy limits are reached. The tweedie package is now
  optional, in Suggests, and is needed only for numerical inversion
  requested with `fallback = TRUE`.

- [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  now uses separate random-number streams for coefficient and response
  draws. Response draws for a given seed differ from earlier releases,
  but remain reproducible.

- gratia now requires mgcv \>= 1.9-4 and R \>= 4.4.0.

- glmmTMB support now requires the released version 1.1.15.2 or later,
  so the development version of glmmTMB is no longer needed.

### New features

- mgcv’s B-spline tensor products (`bs = "bt"`, available from mgcv
  1.9-5) are supported in smooth estimates, drawing, basis and penalty
  extraction, derivatives and smooth sampling.
  [`smooth_type()`](https://gavinsimpson.github.io/gratia/reference/smooth_type.md)
  returns `"B spline tensor"` for these smooths.

- [`compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/compare_smooths.md)
  evaluates two-variable smooths at common locations, and
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  compares their surfaces in side-by-side facets with shared axes and
  colours. Use `show = "difference"` and `pair` to plot one model’s
  smooth contribution minus another’s, with a colour scale centred on
  zero ([\#435](https://github.com/gavinsimpson/gratia/issues/435)).
  Conditioning values retain separate panels, constant surfaces omit
  contours, and labels for distribution parameters are preserved.

- [`draw.compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/draw.compare_smooths.md)
  accepts `ci_level` to set the coverage of its pointwise intervals,
  matching
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md).
  Unsupported `coverage` and `level` arguments now give an error
  directing callers to `ci_level`, including when supplied alongside it
  ([\#436](https://github.com/gavinsimpson/gratia/issues/436)).

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  computes first and second derivatives of differences between factor-by
  smooths using `order`, including partial derivatives across surfaces
  using `focal`. Intervals retain covariance between the smooths, and
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  labels the derivative values; raw-covariate comparisons also allow
  transformations that depend on the comparison factor
  ([\#264](https://github.com/gavinsimpson/gratia/issues/264),
  [\#356](https://github.com/gavinsimpson/gratia/issues/356)).

- [`draw_label_control()`](https://gavinsimpson.github.io/gratia/reference/draw_label_control.md)
  provides optional label layout settings across
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  methods. Wrap discrete axis labels, legend entries and guide titles,
  stagger discrete tick labels, arrange legend keys, and adjust
  colour-bar dimensions and label angles. Existing defaults, scale
  labels and palettes are retained
  ([\#430](https://github.com/gavinsimpson/gratia/issues/430)).

- **Conditional prediction surfaces**

  [`conditional_values()`](https://gavinsimpson.github.io/gratia/reference/conditional_values.md)
  accepts two numeric covariates grouped in the first condition, such as
  `condition = list(c("x1", "x2"), "treatment")`, to evaluate and draw
  prediction surfaces. Remaining conditions supply facets.

  Its
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method supports raster, tile and optional ggcube 3D surfaces,
  including interval surfaces via `ci_3d = TRUE`. The default
  `n_vals = NULL` uses 100 values for curves and 50 along each surface
  axis.

- **Random-effect sampling and marginal predictions**

  [`random_effect_samples()`](https://gavinsimpson.github.io/gratia/reference/random_effect_samples.md)
  draws new random intercepts, slopes and factor-smooth curves from
  their estimated Gaussian distributions.

  `marginalise` integrates response means in fitted predictions using
  Gaussian quadrature or Monte Carlo, and generates new-group effects in
  response simulations. Smoothing parameters and dispersion remain fixed
  at their fitted estimates.

  Factor-by curves retain their by-level selection when other random
  terms are marginalised. Identity, log and probit links use closed-form
  integrals; other links check quadrature with interlaced nodes and an
  independent adaptive rule to detect unresolved link transitions. Fits
  using `min.sp` are rejected because their fitted lower bounds are not
  retained for covariance reconstruction.

- [`variance_comp()`](https://gavinsimpson.github.io/gratia/reference/variance_comp.md)
  has expanded support for variance components in
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html),
  [`gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) and
  [`gamm4()`](https://rdrr.io/pkg/gamm4/man/gamm4.html) models, and the
  new `type = "terms"` returns fitted term variances and proportions of
  total variance, accounting for covariance between terms and providing
  posterior intervals. A new
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method plots variance components, standard deviations or proportions.

- [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  accepts `unweighted = TRUE` for fitted GAM(M)s to return basis
  functions without multiplying by fitted coefficients.
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  shows these shared bases, and bases from factor-by smooth
  specifications, once per factor-by set. Coefficient-weighted fitted
  bases remain separate by level
  ([\#428](https://github.com/gavinsimpson/gratia/issues/428)).

- **Fitted quantities and family parameters**

  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  and
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  accept `quantity` to select distribution parameters or expected
  responses. Parameter draws retain their joint coefficient uncertainty;
  coupled expectation intervals use the full covariance.

  [`family_parameters()`](https://gavinsimpson.github.io/gratia/reference/family_parameters.md)
  describes natural parameters, native representations, predictor order
  and fixed global parameters. These shared descriptions also provide
  parameters for posterior response simulation, including when an
  expectation does not exist.

  Grouped ordinal expectations return category probabilities alongside
  scalar component means
  ([\#426](https://github.com/gavinsimpson/gratia/issues/426)).

- Grouped-family diagnostics now accept `response = NULL` for all family
  components or a single integer family-list index for one component.
  This uses the same selection convention as joint GJRM diagnostics.
  `by_family` independently controls the existing pooling and faceting
  behaviour, and selected results retain their original component
  labels.

- [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md),
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now support joint models fitted by
  [`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html), using the
  final joint coefficients and covariance matrices for smooths, random
  effects and parametric effects. Diagnostic functions support ordinary
  uncensored joint models whose predictors do not include modeled
  responses;
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  facets each panel by response.

- **Grouping and drawing factor-related curves**

  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  can separate `sz` and `fs` curves into individual plots
  ([\#244](https://github.com/gavinsimpson/gratia/issues/244)).
  `grouped` names the types to overlay: `"factor-by"`, `"sz"`, and
  `"fs"`. `show_ci` independently selects which types show intervals,
  including optional intervals for `fs` curves.

  The defaults retain existing grouping and interval visibility.
  Ordered-factor deviations use the factor-by settings and keep their
  reference smooth separate. Saved smooth estimates support the same
  controls.

  Common axis ranges use displayed estimates and visible intervals.
  Grouped factor-by plots retain observations from every plotted level
  and accept custom colour and fill scales.

  Smooth and custom titles retain colons within their text.

  Separate curves use the usual black line and translucent black
  interval. Set `grouped = FALSE` to separate all factor-related curves,
  or `show_ci = FALSE` to hide their intervals.

- [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  now supports models fitted by
  [`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html), returning
  named plots of smooth and parametric contributions. It shares
  preparation of the fitted GAM component with
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md).

- **Plots and smooth estimates for
  [`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html)**

  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  now supports models fitted by
  [`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html),
  returning a named list of smooth and parametric plots across
  equations. It shares model preparation, selection and scale handling
  with
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md).

  Direct calls to
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now work for
  [`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html) models
  ([\#352](https://github.com/gavinsimpson/gratia/issues/352)).
  Estimates use the final fitted coefficients and covariance, with
  smooth selection across equations and parameter labels retained for
  drawing saved estimates. Frequentist covariance also comes from the
  final fit, and gratia warns and uses the fitted Bayesian covariance
  when the requested smoothing-parameter correction is unavailable.

- [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  now supports glmmTMB models, returning named plots for smooths, native
  random effects and parametric terms. It shares model preparation and
  argument checks with
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md).

- **Polar plots of cyclic smooths**

  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  can draw one-dimensional cyclic smooths with `cyclic = "polar"`,
  including factor-by and one-dimensional tensor smooths across
  supported model classes. Fitted cycle boundaries configure the angular
  axis and automatic evaluation grids span a complete cycle. Saved
  smooth estimates retain these boundaries; supplied evaluation points
  are unchanged.

  `polar_args` customises the polar coordinate display. Radial padding
  separates interval bands from the outer observation rug. Radial axes
  appear inside the circle by default; override their position through
  `polar_args`.

- [`draw.basis()`](https://gavinsimpson.github.io/gratia/reference/draw.basis.md)
  now plots basis functions of three- and four-covariate smooths as
  separate surfaces with conditioning facets
  ([\#258](https://github.com/gavinsimpson/gratia/issues/258),
  [\#259](https://github.com/gavinsimpson/gratia/issues/259)).
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  and
  [`draw.basis()`](https://gavinsimpson.github.io/gratia/reference/draw.basis.md)
  accept `variables` to choose the axes and conditioning order.
  Automatic grids use the existing `n_2d`, `n_3d`, and `n_4d` controls,
  and saved bases retain their chosen covariate order.

- **Response moments**

  [`fitted_moments()`](https://gavinsimpson.github.io/gratia/reference/fitted_moments.md)
  and
  [`conditional_moments()`](https://gavinsimpson.github.io/gratia/reference/conditional_moments.md)
  estimate response means, variances, SDs, coefficients of variation,
  skewness and kurtosis. Standard, distributional, categorical,
  multivariate-normal, grouped and latent censored response families are
  supported where their moments exist. Conditional moments can be drawn
  with
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md).

  Delta-method intervals and joint Gaussian simulation propagate
  covariance between distribution parameters. Supported ML/REML fits
  also propagate estimated global family parameters and dispersion;
  `nuisance = "fixed"` explicitly conditions on their fitted values.
  Dispersion and coefficient covariance use the same ML/REML scale
  estimate as the saved fitting curvature, including models with linked
  or fixed smoothing parameters.

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md),
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md),
  and
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  offer continuous-interval Gaussian simultaneous bands for supported
  one-dimensional cubic splines via `simultaneous_method = "tube"`.
  Bands use a conservative threshold-crossing bound, preserve the
  selected covariance and group means, and record the domain and
  numerical diagnostics in interval metadata.
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md),
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md),
  and [`confint()`](https://rdrr.io/r/stats/confint.html) forward the
  controls.

- **Axes and conditioning facets**

  Surface plotting and related evaluation functions now accept `n_2d`,
  with a default of 50 points along each surface axis
  ([\#153](https://github.com/gavinsimpson/gratia/issues/153)). Default
  surface grids therefore shrink from 10,000 to 2,500 points per panel.
  Curve and conditioning slice resolutions can be controlled separately.

  Smooth estimation and drawing, including
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md),
  now accept `variables` to choose x and y axes and the order of
  conditioning facets. Differences between 3D and 4D smooths can now be
  drawn as faceted surfaces
  ([\#256](https://github.com/gavinsimpson/gratia/issues/256),
  [\#257](https://github.com/gavinsimpson/gratia/issues/257)).

  Their automatic grids use `n_3d = 16` and `n_4d = 4`, matching
  individual smooths; use `NULL` to use `n` for those dimensions.
  Resolved covariate orders are retained when drawing saved estimates.
  Supply `data` to choose explicit conditioning values.

- **Surrogate residuals**

  Surrogate residuals are available for
  [`mgcv::ocat()`](https://rdrr.io/pkg/mgcv/man/ocat.html) and
  [`mgcv::multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html) GAMs
  through
  [`surrogate_residuals()`](https://gavinsimpson.github.io/gratia/reference/surrogate_residuals.md),
  `type = "surrogate"` in ordinary and scalable residual diagnostic
  plots, and
  [`add_residuals()`](https://gavinsimpson.github.io/gratia/reference/add_residuals.md).
  Ordinal residuals follow Liu and Zhang (2018), with logistic
  references
  ([\#359](https://github.com/gavinsimpson/gratia/issues/359)). Nominal
  residuals follow Cheng, Wang and Zhang (2021), retaining a centred
  Gumbel utility component for every category, including category 0.

  All appraisal panels share one draw, and categories have separate
  panels. Both methods require no additional package and preserve
  accuracy in extreme tails.

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md),
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md),
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  and
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  use workers configured by
  [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html)
  for independent smooth or comparison calculations, or run serially
  without workers
  ([\#348](https://github.com/gavinsimpson/gratia/issues/348)). Joint
  posterior draws, seeded simulation results and result order are
  preserved across worker counts. Custom smooth prediction methods run
  in the caller so workers use the same bases.

- **Plot themes and palettes**

  Plots now support native ggplot2 theme settings for smooths,
  intervals, residuals, diagnostics and other components, including
  completed patchwork figures.
  [`gratia_theme_get()`](https://gavinsimpson.github.io/gratia/reference/gratia_theme_get.md),
  [`gratia_theme_set()`](https://gavinsimpson.github.io/gratia/reference/gratia_theme_get.md)
  and
  [`gratia_theme_update()`](https://gavinsimpson.github.io/gratia/reference/gratia_theme_get.md)
  manage the optional `gratia.plot.theme` override.

  [`gratia_palette()`](https://gavinsimpson.github.io/gratia/reference/gratia_palette.md)
  provides optional Paul Tol palettes. Current default appearances are
  retained, including group legends without symbols for fixed-colour
  partial residuals
  ([\#215](https://github.com/gavinsimpson/gratia/issues/215)).

- **SCAM model support**

  All 43 smooth constructors in scam 1.2-23 are supported for smooth
  estimates, bases, sampling and plots, including bivariate smooths,
  cyclic margins, interactions and explicit `By` classes. This includes
  `tedi` and `teid` surfaces that increase along one covariate and
  decrease along the other.

  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  accept `centre = "plot"` to match scam’s centring of bivariate
  displays; the default retains the fitted function.

  SCAM
  [`smooth_type()`](https://gavinsimpson.github.io/gratia/reference/smooth_type.md)
  labels use compact descriptions such as `P spline (inc)` and
  `Tensor (inc, free)`. Saved estimates with earlier type labels remain
  drawable.

  Plot captions describe the basis and constraints separately, using
  arrows for monotonicity, covariate names for tensor constraints and
  fitted change points for local constraints. Saved smooth estimates
  retain these captions.

  SCAM models gain conditional simultaneous smooth bands, derivatives,
  contrasts, conditional predictions, parametric effects, residual
  helpers, model summaries, concurvity, penalties and variance-component
  ratios. Independent-response likelihoods, LOO/WAIC, supplied
  coefficient draws and scalable posterior predictive plots are also
  supported. See the SCAM support article for supported combinations and
  uncertainty calculations.

- **Shape-constrained intervals**

  [`shape_intervals()`](https://gavinsimpson.github.io/gratia/reference/shape_intervals.md)
  applies monotone rearrangement and convex or concave envelopes to
  existing interval endpoints on a finite grid. Supported
  [`scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html) smooths expose
  this through `interval_method = "shape"` and an explicit Gaussian or
  stored-bootstrap initial source. The transformation preserves
  whole-grid containment events; it does not establish nominal coverage
  or preserve marginal coverage of pointwise limits.

  [`shape_confidence_set()`](https://gavinsimpson.github.io/gratia/reference/shape_confidence_set.md)
  and
  [`in_shape_set()`](https://gavinsimpson.github.io/gratia/reference/shape_confidence_set.md)
  represent and inspect intersections with coefficient inequalities and
  equalities. See the shape-constrained intervals article for supported
  combinations, tensor requirements and examples
  ([\#372](https://github.com/gavinsimpson/gratia/issues/372),
  [\#373](https://github.com/gavinsimpson/gratia/issues/373)).

  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  also accept `frequentist` for the initial smooth covariance
  calculation.

  General `pc` replacements and derivative bases are rejected when they
  do not justify the named function shape. Curvature requires equally
  spaced fitted knots to rounding precision, and extrapolation is
  rejected.

  Convex envelope interpolation preserves exactly flat segments. Saved
  estimates reject interval computation controls that require the fitted
  model.

  `interval_method` selects native
  [`scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html) bootstrap or
  Gaussian pointwise intervals for smooths, fitted values, smooth
  derivatives and [`confint()`](https://rdrr.io/r/stats/confint.html).

  Shifting or transforming smooth confidence intervals retains
  asymmetric limits. Replacing saved intervals with
  [`add_confint()`](https://gavinsimpson.github.io/gratia/reference/add_confint.md)
  records their Gaussian source.

  Automatic selection uses stored bootstrap draws, including mgcv’s
  smoothing-bias correction. Simultaneous bootstrap bands remain
  unsupported
  ([\#372](https://github.com/gavinsimpson/gratia/issues/372),
  [\#373](https://github.com/gavinsimpson/gratia/issues/373)).

- [`scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html) captions show
  retained shape constraints with portable mathematical arrows. Saved
  estimates retain constraint metadata for each tensor margin; ignored
  requests, including named constraints replaced by general `pc`
  inequalities, are labelled and produce a warning
  ([\#373](https://github.com/gavinsimpson/gratia/issues/373)).
  Shape-enforced intervals keep the basis and constraint caption, with
  interval details in the documentation and metadata.

- Gaussian simultaneous bands now support positive-semidefinite
  coefficient covariance matrices, including
  [`scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html) fits with exact
  equality constraints.

- [`penalty()`](https://gavinsimpson.github.io/gratia/reference/penalty.md)
  extracts stored tensor and
  [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html) penalty matrices,
  including marginal penalties via `margins = TRUE` and their original
  scaling.

- **Posterior sampling and diagnostics**

  Posterior sampling supports multiple chains, including parallel MH
  chains using mirai. `n_draws = 1000, chains = 4` retains 250 draws per
  chain after separate burn-in. Chain identities are preserved through
  fitted, response, smooth, and derivative samples.

  [`as_mcmc_draws()`](https://gavinsimpson.github.io/gratia/reference/as_mcmc_draws.md)
  converts draws for posterior, coda, and bayesplot;
  `diagnostics = TRUE` and
  [`sampling_diagnostics()`](https://gavinsimpson.github.io/gratia/reference/sampling_diagnostics.md)
  provide coefficient convergence summaries and acceptance rates
  ([\#281](https://github.com/gavinsimpson/gratia/issues/281)).

  `draw(sampling_diagnostics(x))` plots native coefficient traces or
  pooled-rank histogram outlines by chain. Sampling with
  `diagnostics = TRUE` retains the coefficient draws for these plots
  through fitted, response, smooth and derivative sampling.

  Sampling for models with several distribution parameters supports
  fitting rows, subsets and new covariates without observed responses.
  Parameters represented by predictors use the same joint coefficient
  draw.

  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  defaults to distribution parameters; use `quantity = "expectation"`
  for expected responses. On the response scale,
  [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  differentiates the expected response, including means that depend on
  scale, shape or hurdle probabilities.

  Fixed-coefficient response sampling uses the same parameter
  transformations. Missing predictors or explicit sampling weights
  produce `NA` response draws consistently.

  For models with several distribution parameters, response generation
  now reuses model-matrix blocks and constructs the output table once,
  preserving seeded responses and chain identities.

- **Metropolis–Hastings backends**

  `mh_backend = "gratia"` adds a compiled MH evaluator for common
  response families in ordinary gam and bam fits with independent
  observations. Large designs can be evaluated in blocks.

  `mh_backend = "family"` uses the compiled MH loop with the fitted
  family’s likelihood functions, including compatible extended, grouped,
  and multiple-predictor families. It prepares and reuses a full design
  matrix, smoothing penalty, and proposal factorisation across chains.

  Smoothing parameters and parameters outside the coefficient vector
  remain fixed; LSS scale and shape coefficients vary jointly with
  location. The default backend remains
  [`mgcv::gam.mh()`](https://rdrr.io/pkg/mgcv/man/gam.mh.html). The new
  backends reject BAM fits with nonzero prescribed smooth contributions,
  where native fitting and prediction use different offsets.

- **Simulated data**

  [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  accepts descriptive aliases for the original example models, including
  `"additive"`, `"bivariate_surface"`, `"gu_wahba_f2"` and
  `"luo_wahba_f6"`. All existing names remain supported and produce
  identical seeded output.

  [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  now accepts family objects, explicit predictors and generating
  parameters for scalar, location-scale, categorical, multivariate and
  Cox models. Censored families can return observed intervals while
  retaining complete responses and true distribution parameters. Grouped
  families can use repeated distributions with separate parameters.

  [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  gains analytic shape reference functions and fitting recipes for
  [`mgcv::scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html), including
  combined shape constraints, tensor surfaces and Gamma models with
  constraints on the log mean and log dispersion. The additive Poisson
  recipe uses 240 observations and `k = 6` for each smooth to avoid
  fitting errors with mgcv 1.9-4.

- **Accumulated local effects**

  [`ale()`](https://gavinsimpson.github.io/gratia/reference/ale.md)
  computes accumulated local effects for numeric covariates in
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) and
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) fits, with link
  and response scales, distribution parameters, and pointwise or
  simultaneous intervals.
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  plots saved results with parameter labels and a scale caption.

  Prediction blocks can use workers configured by
  [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html).
  Block accumulation order, shared interval draws and caller RNG
  handling are preserved.

  Custom prediction methods and transformations that require caller
  functions or S3 methods retain serial prediction. Method checks do not
  invoke active or lazy caller bindings.

- **Residuals against covariates**

  [`residuals_covariate_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_covariate_plot.md)
  and
  [`scalable_residuals_covariate_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_covariate_plot.md)
  plot complete-model residuals against numeric or categorical
  covariates and pairs of numeric covariates. Exact mgcv smooth labels
  can select their constituent covariates.

  Grouped displays, mean trends and joint maps help identify remaining
  mean structure or changes in residual spread. By default, mean trends
  are fitted only for groups with at most 20,000 observations;
  `smooth = TRUE` or `FALSE` overrides this limit.

- Optional
  [`bayesplot::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
  methods provide posterior predictive checks for supported GAMs and
  mixed models
  ([\#278](https://github.com/gavinsimpson/gratia/issues/278), reported
  by [@nicholasjclark](https://github.com/nicholasjclark)). Sampling
  controls, including chains, are supplied through `sampling_args`.
  Response draws remain aligned with likelihood draws for leave-one-out
  plots, including supplied matrices with stored chain and draw
  identities.

- [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  and optional
  [`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) and
  [`loo::waic()`](https://mc-stan.org/loo/reference/waic.html) methods
  support approximate predictive comparisons for independent GAM/BAM
  fits ([\#278](https://github.com/gavinsimpson/gratia/issues/278),
  reported by [@nicholasjclark](https://github.com/nicholasjclark)).
  They retain coefficient diagnostics and chain identities. LOO uses
  stored iteration order for relative effective sample sizes without
  changing the likelihood draw order; unlabelled supplied draws need
  explicit efficiency or chain information.

- **Diagnostics supplied by response families**

  Diagnostic plots now support native inlaws families through their
  supplied `gratia_diagnostics` functions, including grouped-family fits
  and models with multiple response columns.

  mgcv-compatible families can now supply a `gratia_diagnostics`
  function for response means, variances, probability bounds and
  distribution functions. This allows diagnostics for additional count,
  ordinal, mixture and censored families without adding family-name
  checks to gratia.

  Traditional simulated reference residuals can apply a supplied
  observation process. See
  [`?family_diagnostics`](https://gavinsimpson.github.io/gratia/reference/family_diagnostics.md)
  for the interface.

- [`dharma_residuals()`](https://gavinsimpson.github.io/gratia/reference/dharma_residuals.md)
  and `type = "dharma"` in diagnostics calculate simulation-based PIT
  residuals using gratia’s response generators, without requiring DHARMa
  or mgcViz. `n_dharma` controls the simulation count, and residuals
  retain zero and one endpoints and are shared across
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  panels. QQ and worm plots use uniform references with approximate
  pointwise bands for independent responses; dependent responses omit
  these bands.

- New site articles explain model diagnostics, grouped surveys, glmmTMB
  and sdmTMB models, prediction comparisons, response distributions, and
  smooth effects on different spatial domains. They include fitted
  examples and explain the assumptions behind estimates, intervals and
  checks.

- **Residual diagnostics and posterior predictive checks**

  Residual diagnostics and posterior predictive checks now cover `lm`,
  `glm`, `gam`/`bam`, `gamm`/`gamm4`, glmmTMB, univariate GJRM and
  sdmTMB models using their fitted response distributions. See
  [`?diagnostic_support`](https://gavinsimpson.github.io/gratia/reference/diagnostic_support.md)
  for supported families, conditioning choices and limitations.

  Probability integral transform (PIT) residuals map observations to
  fitted probabilities, randomising over probability mass for discrete
  responses. Quantile residuals convert those probabilities to
  standard-normal scores. QQ and worm-plot subtitles distinguish this
  fixed normal reference from the normal approximation for traditional
  residuals.

  Prepared diagnostic objects carry the selected conditioning and sdmTMB
  field choices through residual and plotting methods.

- **Mixed-model diagnostics**

  Mixed-model diagnostics can hold fitted random effects fixed or
  average over their fitted distribution. Joint response simulations use
  the fitting packages’ generators to retain temporal and spatial
  covariance and shared random effects. Marginal residuals can use
  means, variances and ranks from these simulations.

  Direct [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) and
  [`lme4::merMod`](https://rdrr.io/pkg/lme4/man/merMod-class.html) fits
  also support residual and posterior predictive checks. Non-Gaussian
  `gamm` fits estimated by penalized quasi-likelihood (PQL) support
  approximate checks when they have no residual working correlation.
  nlme calculations retain covariance between random effects in block
  designs, fitted factor contrasts and observation order after
  subsetting or missing-value removal.

- **sdmTMB diagnostics**

  sdmTMB residual diagnostics now offer four ways to treat random
  fields: draw fitted fields once from their approximate posterior and
  hold them fixed (`field_method = "mle-mvn"`, the default), hold field
  estimates fixed (`field_method = "mle-eb"`), average over fitted-field
  uncertainty (`field_method = "mle-mvn-integrated"`), or simulate new
  fields (`conditioning = "marginal"`). Plot labels identify the choice.

  Posterior predictive checks separately include approximate parameter
  uncertainty. See
  [`?diagnostic_support`](https://gavinsimpson.github.io/gratia/reference/diagnostic_support.md)
  for what these checks assess and their limitations.

  Delta-model diagnostics use the response family’s dispersion
  parameter. Fits with a dispersion formula give an explicit error
  because observation-specific dispersion is not yet supported by these
  diagnostics.

  Student-t sdmTMB models now support residual diagnostics and posterior
  predictive plots with fixed or estimated degrees of freedom. Pearson
  residuals require degrees of freedom above two. Quantile residuals and
  predictive checks remain available with infinite variance.

  Predictive plots also work for additional native sdmTMB families
  without requiring an analytic residual distribution.

- **GJRM diagnostics**

  Diagnostic plots now support uncensored univariate
  [`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html) models
  with N, LN, GA, GAi, P, NBI, NBII, BE, LO, WEI, IG, GU and rGU
  families. Residual plots, response simulation and ordinary and
  scalable posterior predictive checks use the final fitted
  distribution.

  Posterior draws retain covariance between distributional equations,
  including beta’s logit-linked scale. They use randomised quantile
  residuals with a standard-normal reference.

  Observed-versus-fitted panels show response means calculated from the
  final distribution parameters, including lognormal, Weibull and Gumbel
  mean corrections. NBII probabilities are calculated from the final
  fitted likelihood parameters, rather than relying on stored
  probabilities that can use a Poisson distribution.

- **glmmTMB diagnostics**

  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md),
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  and
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md)
  now support native glmmTMB residuals, with conditional response
  simulation for QQ reference bands. See
  [`?'glmmTMB-methods'`](https://gavinsimpson.github.io/gratia/reference/glmmTMB-methods.md)
  for supported families and current limitations.

  Gaussian predictive draws use glmmTMB’s standard-deviation
  parameterisation. Variances for truncated count distributions are
  calculated accurately even with tiny means.

- **Grouped-family residual plots**

  Grouped-family diagnostics now support quantile residuals with
  appropriate standard-normal references and consistent component
  colours. Traditional residuals use separate facets for each component
  ([\#267](https://github.com/gavinsimpson/gratia/issues/267)).

  Pooled histograms use pale fills and solid step outlines in each
  component’s colour, so overlapping distributions remain visible.
  Ordinary and scalable plots use the same bin edges and calculate each
  component’s density separately.

- **Distribution functions and checks**

  Distribution checks now cover more mgcv families, including
  [`shash()`](https://rdrr.io/pkg/mgcv/man/shash.html),
  [`twlss()`](https://rdrr.io/pkg/mgcv/man/twlss.html), ordinal,
  [`ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html) and grouped families.
  The internal `fix_family_qf()` extends mgcv’s
  [`fix.family.qf()`](https://rdrr.io/pkg/mgcv/man/fix.family.link.html)
  with experimental support for
  [`scat()`](https://rdrr.io/pkg/mgcv/man/scat.html),
  [`tw()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html),
  [`Tweedie()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html),
  [`gaulss()`](https://rdrr.io/pkg/mgcv/man/gaulss.html),
  [`gevlss()`](https://rdrr.io/pkg/mgcv/man/gevlss.html),
  [`gumbls()`](https://rdrr.io/pkg/mgcv/man/gumbls.html),
  [`gammals()`](https://rdrr.io/pkg/mgcv/man/gammals.html),
  [`ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html) and
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html). `fix_family_cdf()`
  adds cumulative distribution functions for
  [`gaulss()`](https://rdrr.io/pkg/mgcv/man/gaulss.html),
  [`gevlss()`](https://rdrr.io/pkg/mgcv/man/gevlss.html),
  [`gumbls()`](https://rdrr.io/pkg/mgcv/man/gumbls.html),
  [`gammals()`](https://rdrr.io/pkg/mgcv/man/gammals.html),
  [`ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html) and
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html), making quantile
  residuals available.

  For [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html), both helpers use
  each response’s marginal Gaussian distribution with its fitted
  variance ([\#183](https://github.com/gavinsimpson/gratia/issues/183)).
  Categorical CDFs and quantiles for
  [`multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html) use mgcv’s
  category codes `0, ..., K` as the accumulation order, enabling
  randomised PIT/quantile residuals and inverse-CDF diagnostic
  references
  ([\#183](https://github.com/gavinsimpson/gratia/issues/183)).

  These helpers and `fix_family_rd()` preserve distribution functions
  supplied by callers.

  [`ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html) quantile
  residuals randomise over the probability mass of each observed count
  (GRA-007). Quantile helpers retain log probabilities where supported;
  conversions that cannot represent an extreme probability give an
  explanatory error rather than a false infinite quantile.

- **Tweedie quantiles and QQ references**

  New Tweedie quantile helpers support uniform QQ diagnostics
  ([\#410](https://github.com/gavinsimpson/gratia/issues/410)). They use
  fast Poisson-Gamma mixtures for `1 < p < 2` and native R distribution
  functions for the Gamma case (`p = 2`). Expensive numerical inversion
  is available with `fallback = TRUE` and the optional tweedie package.

  Mixture calculations warn and return available approximations when
  their work or accuracy limits are reached.

  With `method = NULL`,
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md),
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  and
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md)
  automatically select simulation for
  [`tw()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html) and
  [`Tweedie()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html) models,
  avoiding numerical quantiles. Other ordinary GAM families prefer
  `"uniform"`, with fallbacks when a method is unavailable. An explicit
  method overrides the automatic choice.

- **Censored-model residuals and distribution functions**

  [`quantile_residuals()`](https://gavinsimpson.github.io/gratia/reference/quantile_residuals.md)
  now supports censored
  [`cnorm()`](https://rdrr.io/pkg/mgcv/man/cnorm.html),
  [`cpois()`](https://rdrr.io/pkg/mgcv/man/cpois.html) and
  [`clog()`](https://rdrr.io/pkg/mgcv/man/clog.html) models, randomising
  over censoring intervals for PIT and quantile residuals.

  These families also gain cumulative distribution and quantile helpers,
  and `fix_family_rd()` provides random generation for their latent,
  uncensored responses. The
  [`cnorm()`](https://rdrr.io/pkg/mgcv/man/cnorm.html) and
  [`clog()`](https://rdrr.io/pkg/mgcv/man/clog.html) generators use the
  fitted family scale and prior weights. Tail probabilities are
  calculated on the logarithmic scale where supported to avoid numerical
  infinities.

- Inverse Gaussian distribution functions now support PIT/quantile
  residuals and inverse-CDF QQ/worm plots without additional
  dependencies. Their calculations account for prior weights.

- Explicit GAM sampling weights override response precision or binomial
  trial counts.

- [`posterior_predictive_plot()`](https://gavinsimpson.github.io/gratia/reference/posterior_predictive_plot.md)
  compares observed responses with posterior predictive distributions,
  using density curves for continuous responses and points with interval
  bars for discrete responses. Set `appraise(ppcheck = TRUE)` to replace
  the residual histogram with this check. Plots summarise all draws on a
  shared grid; discrete responses with more than 512 distinct values use
  labelled probabilities for 512 bins.

- **Scalable diagnostic plots**

  Five new `scalable_*_plot()` functions provide binned QQ/worm plots,
  residual-density heatmaps, histograms and observed-versus-fitted
  heatmaps. They use all observations while keeping plotting data
  compact. Plot objects store the grid rather than all observations.

  Residual heatmaps estimate the density at each predictor value with
  [`KernSmooth::bkde2D()`](https://rdrr.io/pkg/KernSmooth/man/bkde2D.html)
  by default. A square-root colour scale makes low-density regions
  easier to see. Use `density_method = "histogram"` for unsmoothed bins,
  or `bandwidth` to control smoothing on both axes.

  Heatmaps of counts remain unsmoothed.

  KernSmooth is an imported dependency.

- QQ reference calculations now average draws as they are generated, or
  use temporary files for exact simulated quantiles above the configured
  memory limit. This reduces memory use without discarding reference
  draws. Simulated GAM QQ and worm plots are also faster, with unchanged
  numerical results.

- [`residual_correlation()`](https://gavinsimpson.github.io/gratia/reference/residual_correlation.md)
  and
  [`residual_correlation_plot()`](https://gavinsimpson.github.io/gratia/reference/residual_correlation.md)
  provide approximate checks of serial structure, including for BAM
  models that apply AR1 to working residuals. They omit significance
  bands based on independence.

- **glmmTMB effects and plots**

  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md),
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  and smooth coefficient extraction now support glmmTMB models,
  including conditional, zero-inflation and dispersion smooths where
  glmmTMB supports them. All smooths are plotted by default, with
  mgcv-style predictor labels (`s(x)`, `s.1(x)`, etc.) and `select`
  applying across the model.

  Parametric effects and native random effects are also plotted,
  including for models without smooths. Native random intercepts and
  slopes use separate Gaussian QQ panels. Set `ranef_lines = TRUE` to
  replace a simple `(1 + x | g)` pair with lines showing its random
  contribution only; more complex terms retain QQ panels.

  Effect intervals use TMB joint covariance. See
  [`?'glmmTMB-methods'`](https://gavinsimpson.github.io/gratia/reference/glmmTMB-methods.md)
  for current limitations.

- **sdmTMB effects and plots**

  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  support formula smooths and parametric effects from sdmTMB models,
  including both predictors of delta models, with companion methods for
  smooth labels, coefficients and effect estimates. Support requires
  sdmTMB \>= 1.2.0 models fitted with the RTMB backend. Smooths use
  joint RTMB covariance, including tensor smooths with multiple
  penalties.

  [`get_smooth()`](https://gavinsimpson.github.io/gratia/reference/get_smooth.md)
  extracts sdmTMB smooths by exact name and
  [`n_smooths()`](https://gavinsimpson.github.io/gratia/reference/n_smooths.md)
  counts them, including both predictors of delta models, without
  calculating coefficient covariances
  ([\#441](https://github.com/gavinsimpson/gratia/issues/441)).

  Breakpoint (`breakpt()`) and logistic (`logistic()`) curves are
  available through
  [`parametric_terms()`](https://gavinsimpson.github.io/gratia/reference/parametric_terms.md)
  and
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md),
  and are selected with `terms` in
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md).
  Their pointwise delta-method intervals include threshold parameter
  uncertainty and, by default, intercept uncertainty and its covariance
  with the threshold parameters.

  Time-varying coefficients from `rw`, `rw0` and `ar1` models combine
  the ordinary coefficient and its temporal deviation where appropriate,
  with pointwise intervals using their joint covariance. Select
  trajectories with labels such as `time_varying(temperature)` in
  `terms`; the corresponding ordinary-effect panels are omitted by
  default but remain available through explicit selection. Use
  `time_varying_style = "pointrange"` for points and interval bars
  instead of the default line, points and ribbon.

- **Model parts in plot subtitles**

  Smooth and parametric plot subtitles now identify the model part or
  distributional parameter for glmmTMB, sdmTMB, mgcv,
  [`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html) and
  [`GJRM::gjrm()`](https://rdrr.io/pkg/GJRM/man/gjrm.html) models with
  multiple linear predictors. Single-predictor models omit these labels,
  and constant glmmTMB dispersion alone does not trigger them.

  Information about `by` variables, smooth titles, selection and the
  default of plotting all smooths are retained. Shared terms name every
  predictor to which they contribute.

  Saved
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  and
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  retain the labels in an optional `.model` column. Supply `subtitle` to
  replace the labels, or `subtitle = ""` to suppress them, including on
  parametric panels. Repeated parametric plot names include equation
  numbers for GJRM models
  ([\#430](https://github.com/gavinsimpson/gratia/issues/430)).

- Soap-film boundary (`bs = "sf"`) and wiggly (`bs = "sw"`) components
  are now supported, with distinct component types and boundary-aware
  plots ([\#375](https://github.com/gavinsimpson/gratia/issues/375)).

- **Grouped-family sampling**

  Grouped-family models fitted with
  [`mgcv::gfam()`](https://rdrr.io/pkg/mgcv/man/gfam.html) now support
  response-scale
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  with component-specific mean transforms
  ([\#269](https://github.com/gavinsimpson/gratia/issues/269)), and
  [`simulate()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  with component-specific distributions and parameters
  ([\#272](https://github.com/gavinsimpson/gratia/issues/272)). These
  functions and
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  accept supplied data and `family_index` for component membership
  without observed responses. Posterior responses preserve joint
  coefficient draws, component labels, offsets and sampling weights;
  ordinal response-scale fitted draws remain unsupported.

  Derivative sampling retains family membership when shifting supplied
  covariates.

- **gamm4 model support**

  Support for classed gamm4 models now covers smooths, parametric
  effects, predictions, derivatives, simulations, posterior draws and
  variance components. Smooth and prediction methods describe the
  population GAM component and exclude additional terms supplied through
  `random`. Models require gamm4 \>= 0.2-7; historical unclassed lists
  are unsupported.

  See
  [`?gamm4_support`](https://gavinsimpson.github.io/gratia/reference/gamm4_support.md)
  for covariance and sampling limitations, and for the full-model
  conditioning options used by diagnostics and response draws.
  Diagnostics, response simulations and posterior predictive checks use
  the full fitted mixed model with `conditioning = "conditional"` by
  default. Response references hold fitted smooth and grouping effects
  fixed; posterior predictive checks include uncertainty in those fitted
  effects.

  Select `conditioning = "gam_component"` to use only the extracted GAM
  component. This choice is required when supplying coefficient draws or
  prediction data to
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md);
  full-model draws use fitting observations only.

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  and
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  now support parametric interactions, including higher-order
  interactions. Numeric interactions use surfaces and conditioning
  facets; numeric-by-factor interactions use grouped curves; factor
  interactions use grouped estimates and intervals. Interaction surfaces
  centre the default diverging palette at zero, using a common fill
  range across facets; fixed scales expand the fill range as for smooth
  surfaces ([\#411](https://github.com/gavinsimpson/gratia/issues/411)).

- **Functions of covariates**

  Smooth evaluation, plotting, bases, sampling and prediction now
  support functions of covariates such as `s(log(x))`, including
  transformed offsets and an `envir` argument for local functions and
  constants. Stored evaluated covariates allow smooth plotting when the
  original data or functions are unavailable. See the [article on
  transformed
  covariates](https://gavinsimpson.github.io/gratia/articles/transformed-covariates.html)
  for examples.

  Automatic smooth grids retain transformed coordinates, and
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  and
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  can differentiate with respect to raw covariates using
  `wrt = "covariate"`. Evaluation failures at new data produce
  actionable errors. Parametric effects and data slices recover raw
  covariates consistently.

  [`simulate()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  and
  [`add_fitted()`](https://gavinsimpson.github.io/gratia/reference/add_fitted.md)
  also accept `envir` for local functions in offsets and smooth
  expressions.

- **Recovering original covariate scales**

  `smooth_estimates(..., back_transform = TRUE)` now recovers raw
  fitting covariates, generates grids on their original scale and
  evaluates model expressions on those grids
  ([\#412](https://github.com/gavinsimpson/gratia/issues/412)). This
  supports custom functions such as `foo(x)` and tensor products without
  needing inverse functions. Smooth grids retain their existing
  model-scale defaults.

  Drawing precomputed estimates on the original scale requires retained
  raw coordinates; estimates with only transformed coordinates give an
  informative error. Parametric effects retain both scales by row,
  including for many-to-one transformations. Coordinate columns survive
  confidence-interval calculation and subsetting.

  Typical values of other covariates are not treated as raw axes, and
  numeric `by` multipliers can share a raw axis name. Drawing uses
  `envir` to recover observations. Supplied prediction data remain
  usable when raw observations for rugs or residuals are unavailable.

  Transformed soap-film boundaries cannot be drawn on the original scale
  and give an explicit error. Irregularly spaced surfaces use rectangles
  to preserve covariate positions
  ([\#412](https://github.com/gavinsimpson/gratia/issues/412)).

- Full and reduced-rank Markov random field (MRF) smooths now support
  area effect estimates and interval plots
  ([\#9](https://github.com/gavinsimpson/gratia/issues/9)). Use
  `mrf_plot = "qq"` for a descriptive QQ plot.

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md),
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now support simultaneous bands for individual smooths
  ([\#314](https://github.com/gavinsimpson/gratia/issues/314)).
  `interval = "credible"` is an alias for pointwise `"confidence"`
  intervals.

- **3D surface plots**

  Numeric smooth and parametric surfaces can now be drawn in 3D with
  `surface = "3d"`, using the optional ggcube package
  ([\#393](https://github.com/gavinsimpson/gratia/issues/393)). The
  existing RdBu fill palette, theme, conditioning facets, contours and
  masking are retained. `surface_3d = list(...)` controls the view
  without applying ggcube’s theme.

  Lighting defaults to `backface_scale = 1`; supply a custom `light`
  through `surface_3d` to override it. Opaque faces, contours and floor
  observations share depth ordering so hidden features are occluded.

  Set `ci_3d = TRUE` to add translucent lower and upper interval
  surfaces to smooths and numeric parametric interactions across
  supported model classes. `ci_3d_alpha` and `ci_3d_col` style the
  bounds independently of curve ribbons. Interval surfaces retain the
  estimate’s mesh and masking; their heights expand the vertical range
  without training the continuous fill scale.

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  now accept `surface = "tile"` to draw flat smooth surfaces with vector
  rectangles; the default remains `surface = "raster"`
  ([\#308](https://github.com/gavinsimpson/gratia/issues/308)).
  Bivariate, trivariate, quadvariate, tensor-product and soap-film
  surfaces use the same rendering options.

- Random-effect tensor-product plots now accept `re_levels` to select
  factor levels. `n_3d` and `n_4d` also limit the number of factor
  levels used for conditioning facets
  ([\#169](https://github.com/gavinsimpson/gratia/issues/169)).

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  for penalty matrices now accepts `geom = "tile"` to draw individual
  rectangles; `geom = "raster"` remains the default
  ([\#392](https://github.com/gavinsimpson/gratia/issues/392)).

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  now supports delta-method standard errors and pointwise intervals via
  `uncertainty = "delta"`. Both uncertainty methods return `.se`;
  posterior simulation remains the default.

- **Conditional differences**

  [`conditional_differences()`](https://gavinsimpson.github.io/gratia/reference/conditional_differences.md)
  compares conditional fitted values between factor levels or joint
  factor combinations on the link or response scale, with pointwise or
  simultaneous intervals using the delta method or shared posterior
  simulations. Simultaneous bands can cover each comparison separately
  or all comparisons jointly via `simultaneous_scope`.
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  plots the differences and their intervals
  ([\#143](https://github.com/gavinsimpson/gratia/issues/143),
  [\#145](https://github.com/gavinsimpson/gratia/issues/145)).

  Grouping two numeric covariates in the first non-comparison condition
  evaluates difference surfaces, drawn as raster, tile or optional
  ggcube 3D surfaces. Further conditions supply facets; `ci_3d = TRUE`
  adds interval surfaces. The default `n_vals = NULL` uses 100 values
  for curves and 50 along each surface axis.

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  now offers simultaneous intervals for differences of smooths at
  supplied covariate combinations, separately for each pair of factor
  levels, via `interval = "simultaneous"`
  ([\#380](https://github.com/gavinsimpson/gratia/issues/380)).
  Pointwise intervals remain the default.

- **Fitted-value intervals and diagnostics**

  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now offers simultaneous intervals for fitted values at supplied
  covariate combinations via `interval = "simultaneous"`
  ([\#4](https://github.com/gavinsimpson/gratia/issues/4)). Pointwise
  intervals remain the default. Simulation size, parallel sampling and
  seeds can be controlled, as in
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  and
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md).

  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now emits a message identifying prediction rows with unobserved
  combinations of known categorical predictor levels
  ([\#164](https://github.com/gavinsimpson/gratia/issues/164)).

- [`all_levels()`](https://gavinsimpson.github.io/gratia/reference/evenly.md)
  is now an alias of
  [`evenly()`](https://gavinsimpson.github.io/gratia/reference/evenly.md)
  with a name intended for factors
  ([\#217](https://github.com/gavinsimpson/gratia/issues/217)).

- [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  gains a `.by` argument to evaluate slice expressions within observed
  groups. For example, `x = evenly(x)` can use a separate range for each
  factor level, which is useful for models with factor `by` smooths
  ([\#196](https://github.com/gavinsimpson/gratia/issues/196)).

- [`conditional_values()`](https://gavinsimpson.github.io/gratia/reference/conditional_values.md)
  now accepts `complete = FALSE` to retain only observed combinations of
  factor conditions while preserving numeric prediction grids
  ([\#337](https://github.com/gavinsimpson/gratia/issues/337)).

- [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now accept `frequentist = TRUE` to use the frequentist covariance
  matrix. The default remains `FALSE`. Simultaneous intervals use the
  selected covariance matrix consistently (GRA-005).

- [`get_vcov()`](https://gavinsimpson.github.io/gratia/reference/get_vcov.md)
  is now exported for extracting a model’s covariance matrix.

- gratia now supports the `clognorm()` family from mgcvUtils.

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and other family utilities now support
  [`cpois()`](https://rdrr.io/pkg/mgcv/man/cpois.html),
  [`clog()`](https://rdrr.io/pkg/mgcv/man/clog.html) and
  [`bcg()`](https://rdrr.io/pkg/mgcv/man/bcg.html). These families also
  work with
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md).
  Single-link families can use their supplied link functions without
  needing a recognised family name.

### Bug fixes

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md),
  [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  again work with smooths that provide their own
  [`eval_smooth()`](https://gavinsimpson.github.io/gratia/reference/eval_smooth.md)
  method, such as monotone smooths fitted with mvgam.

- [`add_fitted()`](https://gavinsimpson.github.io/gratia/reference/add_fitted.md)
  no longer emits a tibble deprecation warning for multinomial
  predictions with unnamed columns. The existing `V1`, `V2`, … column
  names are preserved
  ([\#443](https://github.com/gavinsimpson/gratia/issues/443)).

- **Response derivatives**

  [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  now retains unavailable prediction rows with missing estimates,
  standard errors and intervals under both uncertainty methods, while
  respecting explicit `na.action` requests
  ([\#437](https://github.com/gavinsimpson/gratia/issues/437)). Original
  row order and response identifiers are preserved.

  Delta uncertainty now rejects response-mean derivatives for scaled t
  families with fitted degrees of freedom at or below one, matching
  simulation
  ([\#437](https://github.com/gavinsimpson/gratia/issues/437)). Means
  with degrees of freedom between one and two and linear-predictor
  derivatives remain supported.

- [`add_fitted()`](https://gavinsimpson.github.io/gratia/reference/add_fitted.md)
  now advertises `value = ".fitted"` in its generic and help, matching
  its established GAM output. Explicit column names are unchanged
  ([\#441](https://github.com/gavinsimpson/gratia/issues/441)).

- [`confint.fderiv()`](https://gavinsimpson.github.io/gratia/reference/confint.fderiv.md)
  rejects missing, empty, non-numeric and non-finite confidence levels,
  and levels outside the open interval between zero and one. Vectors
  still warn and use their first value
  ([\#441](https://github.com/gavinsimpson/gratia/issues/441)).

- [`ref_level()`](https://gavinsimpson.github.io/gratia/reference/ref_level.md)
  and
  [`level()`](https://gavinsimpson.github.io/gratia/reference/ref_level.md)
  preserve ordered-factor status as well as the original levels and
  their order
  ([\#441](https://github.com/gavinsimpson/gratia/issues/441)).

- **Response simulation**

  [`simulate.gam()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  validates `nsim` as one finite positive whole number within the
  supported integer range before prediction or changes to the
  random-number state, including grouped-family and marginal simulations
  ([\#441](https://github.com/gavinsimpson/gratia/issues/441)).

  Explicitly seeded GAM simulations restore the caller’s previous
  random-number state, including its absence, on success and error.
  Unseeded simulation continues to advance or initialize the
  random-number state
  ([\#441](https://github.com/gavinsimpson/gratia/issues/441)).

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  now returns the parametric coefficients for GAMs without smooth terms,
  or an empty overview when `parametric = FALSE`
  ([\#438](https://github.com/gavinsimpson/gratia/issues/438)).

- [`model_terms()`](https://gavinsimpson.github.io/gratia/reference/model_terms.md)
  now returns the coefficient name for intercept-only GAMs and models
  with a single slope and no intercept
  ([\#438](https://github.com/gavinsimpson/gratia/issues/438)).

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  rejects `ci_level` and `coverage` with guidance to use `level` for
  both delta and simulation uncertainty, including when `level` is also
  supplied. These arguments can no longer silently leave delta intervals
  at the default coverage
  ([\#436](https://github.com/gavinsimpson/gratia/issues/436)).

- Corrected the posterior simulation article’s coefficient-posterior and
  interval explanations, matched uncertainty settings for its smooth and
  prediction intervals, and updated obsolete sampling argument names.
  Documentation now reflects SCAM predictive-plot and
  conditional-comparison support and the uncertainty included in
  data-slice examples
  ([\#439](https://github.com/gavinsimpson/gratia/issues/439)).

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  retains small ordinal category probabilities and their standard errors
  at extreme predictor values. Ordinal and multinomial intervals remain
  defined when probabilities round to zero or one, including for grouped
  ordinal models
  ([\#434](https://github.com/gavinsimpson/gratia/issues/434)). Closely
  spaced ordinal thresholds and large multinomial predictors retain
  valid category probabilities.

- `confint(shift = TRUE)` now adds the full intercept of each smooth’s
  own linear predictor, including contributions from shared formula
  blocks.
  [`model_constant()`](https://gavinsimpson.github.io/gratia/reference/model_constant.md)
  returns zero for predictors without an intercept and keeps selected
  predictor names aligned;
  [`add_fitted()`](https://gavinsimpson.github.io/gratia/reference/add_fitted.md)
  uses native prediction constants for term predictions
  ([\#433](https://github.com/gavinsimpson/gratia/issues/433)).

- [`log_lik()`](https://gavinsimpson.github.io/gratia/reference/log_lik.md)
  now divides the dispersion by each observation’s weight for Gamma and
  inverse Gaussian densities, including grouped-family components
  ([\#432](https://github.com/gavinsimpson/gratia/issues/432)). This
  corrects their normalising constants and the LOO and WAIC scores
  calculated from them.

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  now summarises each response category and multivariate response
  separately within each prediction row, including categories in grouped
  families ([\#431](https://github.com/gavinsimpson/gratia/issues/431)).
  This corrects derivative estimates, standard errors and intervals that
  previously mixed those quantities. Summaries preserve the supplied row
  order and no longer retain draw, chain or iteration identifiers.

- Bivariate factor-by basis plots now put each basis function in its own
  panel, instead of drawing their surfaces on top of one another
  ([\#428](https://github.com/gavinsimpson/gratia/issues/428)).

- Gumbel LSS fitted location estimates are no longer exponentiated.
  Natural location is computed separately from the scale-dependent
  expectation.

- Grouped plots of factor-by smooths now keep different smooth terms and
  linear predictors separate, including when drawing saved smooth
  estimates. Models with several factor-by terms no longer fail during
  plot assembly.

- For GJRM models, `scales = "fixed"` now shares effect ranges without
  expanding the covariate axes of two-dimensional smooth plots.

- `appraise(rank = TRUE)` now uses within-response or within-family
  predictor ranks in ordinary diagnostic panels, matching the standalone
  and scalable plots.

- [`partial_residuals()`](https://gavinsimpson.github.io/gratia/reference/partial_residuals.md)
  and
  [`add_partial_residuals()`](https://gavinsimpson.github.io/gratia/reference/add_partial_residuals.md)
  now give an informative error for models without working residuals or
  working weights, including mgcv’s location-scale families.
  `draw(residuals = TRUE)` warns once and draws the smooths without
  partial residuals for these models
  ([\#414](https://github.com/gavinsimpson/gratia/issues/414)).

- [`draw.difference_smooth()`](https://gavinsimpson.github.io/gratia/reference/draw.difference_smooth.md)
  now uses supplied `xlab` and `caption` values when drawing differences
  between curves.

- [`n_smooths()`](https://gavinsimpson.github.io/gratia/reference/n_smooths.md)
  now counts smooth terms in glmmTMB models across the conditional,
  zero-inflation and dispersion predictors, excluding native random
  effects. Models without smooths return zero
  ([\#240](https://github.com/gavinsimpson/gratia/issues/240)).

- B-spline evaluation handles empty data and factor-by calls whose
  evaluation data omit fitted levels, including constrained tensor
  products.
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  retains estimate, standard error and predictor columns and their types
  when no evaluation rows remain. Nested output keeps each selected
  smooth with its empty data table.

- **Sampling diagnostics and workers**

  MH acceptance rates are extracted from the correct mgcv return
  components.

  Workers started for sampling exit cleanly so coverage data can be
  written completely.

- **Simulated data**

  [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  now transforms the `eg6` predictor once and returns the predictor used
  for sampling. The `eg5` and `eg6` examples accept sample sizes not
  divisible by four.

  Grouped-family simulations respect seeds, parameters, ordinal aliases
  and repeated family positions; `dist` is ignored throughout that
  legacy example.

  Explicit seeds restore an absent RNG state, and reference generation
  forwards the requested Tweedie power. Vector Tweedie parameters now
  use the correct compound Poisson-Gamma law.

- Large QQ reference simulations now close their file connections before
  removing temporary files, allowing cleanup to complete on Windows.

- **SCAM estimates, predictions and sampling**

  SCAM smooth estimates and standard errors no longer depend on the
  other rows in the evaluation grid. Single-row and short-grid
  evaluations are supported.

  `overall_uncertainty = TRUE` includes intercept variance and its
  covariance with the smooth; `FALSE` includes smooth uncertainty alone.
  `unconditional = TRUE` now gives an explicit error because SCAM
  calculations do not support smoothing-parameter uncertainty.

  Smooth and full-model predictions now share coefficient mappings,
  including endpoint and local constraints. Formula transformations,
  offsets and missing training rows retain their fitted meaning.

  The `mifo` smooth is rendered.

  SCAM coefficient draws now sample unrestricted fitting parameters and
  apply the fitted positivity transformation, preserving the smooth
  constraints. Singular positive semidefinite covariance matrices are
  supported; invalid covariance matrices and non-finite transformed
  draws give explicit errors.

  Gaussian AR1 response simulation now uses fitted correlation and
  series boundaries instead of drawing independent responses.

  Concurvity excludes basis columns whose coefficients are fixed to
  zero, restoring the correct calculation for curves that become flat.

- **Soap-film derivatives and sampling**

  Partial derivatives, fitted samples and smooth samples of soap-film
  smooths include the contribution from known boundary values.
  Complete-predictor derivative samples also differentiate those fixed
  values, without adding coefficient uncertainty. Term exclusions retain
  only the appropriate fixed contributions.

  Separate sampling per smooth now correctly subsets supplied
  coefficient draws.

- Multinomial fitted samples now honour `scale = "linear_predictor"`,
  returning log odds relative to the reference category instead of
  probabilities. Both scales retain all category labels; the reference
  predictor is zero. Models with one non-reference category also use
  this output format.

- GJRM smooth selection now uses one order across all model equations.
  Character selections draw only the equations containing the selected
  smooths; repeated labels have distinct keys returned by
  [`smooths()`](https://gavinsimpson.github.io/gratia/reference/smooths.md).
  `wrap = FALSE` returns a flat list of plots.

- Smooth plots drawn with `scales = "fixed"` calculate their shared
  ranges from finite estimates and interval bounds. Missing soap-film
  boundary rows no longer cause each component to use a separate colour
  scale.

- Parametric interaction plots for glmmTMB and sdmTMB retain their term
  and coordinate information across model components. This prevents
  factor interactions from being mistaken for numeric effects when
  drawing rugs.

- Response distributions now correctly account for Gaussian and Gamma
  dispersion with observation weights, factor-valued Bernoulli responses
  and numeric binomial trial counts.

- Beta diagnostics now include the probability mass created by clipping
  native draws at epsilon endpoints. Binomial probabilities immediately
  below an observed value are calculated more accurately.

- GEV and sinh-arcsinh residuals now use stable means and correct
  centering and signs. Undefined moments remain unavailable. Invalid
  sinh-arcsinh deviance contrasts give an explanatory error;
  PIT/quantile checks remain available.

- Quantile residuals now calculate probabilities on the logarithmic
  scale in the smaller tail for families that support this calculation,
  including Poisson and negative binomial. This avoids numerical
  infinities without clipping probabilities.

- Grouped-binomial quantile residuals now randomise over the probability
  mass of one success rather than one whole response proportion.

- BAM models using a generalized estimating equations (GEE)
  approximation for AR1 working residuals retain marginal PIT, quantile
  and QQ checks, while Gaussian identity-link AR1 response simulation
  remains supported. QQ plots no longer switch automatically to normal
  references or use bands that assume independence. The working
  correlation does not specify a joint response distribution, so joint
  response simulation and posterior predictive checks are unavailable
  for these GEE fits.

- QQ bands for dependent responses now use joint simulations when
  available. Otherwise, the plot explains why the bands are omitted.

- Fitted and posterior response draws, response simulations and
  diagnostics now retain offsets supplied as fitting arguments for
  fitting observations, including ordinary
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) and extracted
  [`gamm4()`](https://rdrr.io/pkg/gamm4/man/gamm4.html) GAM components.
  Recovery keeps formula offsets, prescribed smooth boundaries and
  additional group effects separate. Explicit prediction data still
  follow the fitter’s prediction convention and do not inherit
  argument-only fitting offsets.

- Explicit seeds now preserve the caller’s random-number state for
  coefficient and response draws.
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md)
  also honours `seed`, including through `appraise(use_worm = TRUE)`,
  and restores the caller’s random-number state after seeded calls
  ([\#407](https://github.com/gavinsimpson/gratia/issues/407)).

- **Missing observations and prediction rows**

  For models fitted with
  [`na.exclude()`](https://rdrr.io/r/stats/na.fail.html), default fitted
  values, partial residuals, fitted and posterior samples, simulations
  and
  [`quantile_residuals()`](https://gavinsimpson.github.io/gratia/reference/quantile_residuals.md)
  now restore excluded rows as `NA`. Diagnostics align retained
  observations with predictors, and histogram bin selection handles
  missing residuals
  ([\#349](https://github.com/gavinsimpson/gratia/issues/349),
  [\#402](https://github.com/gavinsimpson/gratia/issues/402)).

  Explicit prediction data preserve row positions by default: missing
  required predictors yield `NA`, while missing responses alone do not
  prevent prediction.

  Discrete [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) fitted-value
  intervals restore exclusions once and accept stored fitting frames
  without relying on tibble subsetting in native prediction.

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`extract_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  now reject unsupported parameters consistently. For
  [`twlss()`](https://rdrr.io/pkg/mgcv/man/twlss.html), `scale`, `sigma`
  and `phi` select the third linear predictor, and `power` selects the
  second. Explicit `which_eta` indices for
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html) and
  [`multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html) are now
  respected and validated.

- Custom smooth labels supplied through `draw(..., subtitle = ...)` and
  other label arguments now reach the smooth renderer correctly.

- Parametric plot coordinates on the model scale now contain the
  evaluated predictor rather than its coefficient-weighted partial
  contribution
  ([\#412](https://github.com/gavinsimpson/gratia/issues/412)).

- [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md)
  and
  [`data_combos()`](https://gavinsimpson.github.io/gratia/reference/data_combos.md)
  no longer require an `envir` argument to recover model covariates.

- Automatic surface fill ranges now ignore non-finite estimates and
  standard errors
  ([\#308](https://github.com/gavinsimpson/gratia/issues/308)).

- **Random-effect tensor-product plots**

  Random-effect tensor products now plot curves, categorical estimates
  and faceted surfaces consistently across
  [`te()`](https://rdrr.io/pkg/mgcv/man/te.html),
  [`ti()`](https://rdrr.io/pkg/mgcv/man/te.html) and
  [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html)
  ([\#169](https://github.com/gavinsimpson/gratia/issues/169)).
  Two-factor products use points with confidence intervals, faceted by
  the second factor, rather than empty line plots. Products with one
  factor use the continuous covariate on the x axis regardless of margin
  order ([\#395](https://github.com/gavinsimpson/gratia/issues/395)).

  Three- and four-variable
  [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html) smooths with factor
  margins produce faceted surfaces.

- Spline-on-the-sphere plots now use valid cells at the poles and date
  line, with orthographic clipping and separate factor-by panels
  ([\#277](https://github.com/gavinsimpson/gratia/issues/277)).

- [`draw.gamlss()`](https://gavinsimpson.github.io/gratia/reference/draw.gamlss.md)
  now sizes its plot layout using the panels actually drawn, including
  parametric effects, avoiding rendering errors for GJRM models.

- Posterior sampling for GAMs, including the GAM component of
  [`gamm4()`](https://rdrr.io/pkg/gamm4/man/gamm4.html) models, now
  falls back to [`mgcv::rmvn()`](https://rdrr.io/pkg/mgcv/man/rmvn.html)
  with a warning if the default sampler’s Cholesky decomposition fails
  ([\#332](https://github.com/gavinsimpson/gratia/issues/332)).

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  now uses the fitted coefficient order for random-effect interactions
  fitted with `bam(discrete = TRUE)`, correcting estimates and standard
  errors ([\#387](https://github.com/gavinsimpson/gratia/issues/387)).

- [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  and
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  now honour `terms` when selecting parametric effects, while retaining
  the selected smooths
  ([\#368](https://github.com/gavinsimpson/gratia/issues/368)).

- [`variance_comp()`](https://gavinsimpson.github.io/gratia/reference/variance_comp.md)
  now handles variance components without confidence intervals,
  including default GCV fits, and returns a typed empty table when
  [`mgcv::gam.vcomp()`](https://rdrr.io/pkg/mgcv/man/gam.vcomp.html)
  returns no components
  ([\#377](https://github.com/gavinsimpson/gratia/issues/377)).

- [`rtw()`](https://gavinsimpson.github.io/gratia/reference/rtw.md) now
  assigns Gamma shapes to the correct observations when Tweedie power
  varies, including in
  [`twlss()`](https://rdrr.io/pkg/mgcv/man/twlss.html) response
  simulation. Scalar parameters are expanded consistently, and
  incompatible lengths or non-finite inputs are rejected
  ([\#409](https://github.com/gavinsimpson/gratia/issues/409)).

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  now honours custom cut points for ordinal responses and validates that
  they are finite, strictly increasing and consistent with the requested
  integer number of categories
  ([\#408](https://github.com/gavinsimpson/gratia/issues/408)).

- [`draw.rootogram()`](https://gavinsimpson.github.io/gratia/reference/draw.rootogram.md)
  now applies the square-root transformation when a custom y-axis label
  is supplied, keeping plotted frequencies independent of the label
  ([\#406](https://github.com/gavinsimpson/gratia/issues/406)).

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  now reports one degree of freedom per parametric coefficient, avoiding
  incorrect values and row-length errors for factors and models without
  an intercept
  ([\#405](https://github.com/gavinsimpson/gratia/issues/405)).

- Loading gratia no longer changes
  [`weights()`](https://rdrr.io/r/stats/weights.html) dispatch for
  linear models. QQ and worm plots preserve observation weights and
  excluded rows
  ([\#404](https://github.com/gavinsimpson/gratia/issues/404)).

- [`fixed_effects()`](https://gavinsimpson.github.io/gratia/reference/fixed_effects.gam.md)
  now excludes smooth coefficients using their model indices, so
  tensor-product smooth coefficients no longer appear as parametric
  effects ([\#403](https://github.com/gavinsimpson/gratia/issues/403)).

- [`data_combos()`](https://gavinsimpson.github.io/gratia/reference/data_combos.md)
  now honours `complete = FALSE`, returning only observed combinations
  of factor levels while retaining typical continuous values and
  variable selection
  ([\#400](https://github.com/gavinsimpson/gratia/issues/400)).

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  and
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  now preserve the correct smooth selection when excluding random-effect
  or unsupported smooths, avoiding logical-index recycling warnings
  under R-devel.
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  aligns focal variables and output labels with the selected
  multivariate smooths, including when univariate smooths are skipped
  ([\#396](https://github.com/gavinsimpson/gratia/issues/396)).

- [`derivatives.gam()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now explains when requested smooths are unsupported, with a message if
  some cannot be handled or an error if none can. This covers
  multivariate smooths such as `s(x1, x2)`, `te(x1, x2)`, `ti(x1, x2)`
  and `t2(x1, x2)`, as well as random-effect smooths
  ([\#389](https://github.com/gavinsimpson/gratia/issues/389), reported
  by [@mikeguggis](https://github.com/mikeguggis) in
  [\#362](https://github.com/gavinsimpson/gratia/issues/362)).

- [`compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/compare_smooths.md)
  now honours `unconditional = TRUE` when computing standard errors
  ([\#397](https://github.com/gavinsimpson/gratia/issues/397)).

- Adding a constant to parametric effects now shifts estimates and
  confidence intervals together, including when drawing or assembling
  plots ([\#398](https://github.com/gavinsimpson/gratia/issues/398)).

- Gaussian rootograms now use response-scale means and standard
  deviations adjusted for prior weights when computing expected counts.
  Nonpositive or non-finite prior weights are rejected
  ([\#399](https://github.com/gavinsimpson/gratia/issues/399)).

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now computes correctly ordered confidence bounds for
  location-scale-shape, zero-inflated Poisson
  ([`ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html)) and Tweedie
  location-scale-shape
  ([`twlss()`](https://rdrr.io/pkg/mgcv/man/twlss.html)) models.
  Response-scale intervals retain ordered endpoints for decreasing
  inverse links, as do transformed intervals from
  [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  (GRA-001).

- [`post_draws.default()`](https://gavinsimpson.github.io/gratia/reference/post_draws.md)
  and
  [`generate_draws.gam()`](https://gavinsimpson.github.io/gratia/reference/post_draws.md)
  no longer use `seed = 0` for every call with `seed = NULL`. They now
  generate a valid integer seed without modifying the caller’s
  random-number state (GRA-002).

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now holds numeric `by` variables fixed when computing derivatives of
  smooths. Previously, finite differences shifted both the smooth
  covariate and its numeric multiplier, giving incorrect derivatives,
  standard errors and intervals. Only the current smooth’s covariate is
  now shifted, for supplied data and automatically generated grids
  (GRA-003).

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  now matches smooth covariate combinations across factor levels before
  computing contrasts. Previously, different row orders in supplied data
  could silently compare different covariate locations, giving incorrect
  differences, standard errors and intervals. Duplicate combinations and
  mismatched grids now produce informative errors; comparisons at a
  single location also work (GRA-004).

- [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  now uses consistent covariance and standard errors for simultaneous
  intervals: `unconditional = TRUE` includes uncertainty from estimating
  smoothing parameters in the Bayesian covariance when available, while
  `frequentist = TRUE` selects the frequentist covariance (GRA-005).
  Both pointwise and simultaneous intervals respect
  `overall_uncertainty`, including uncertainty in the overall mean by
  default for ordinary GAMs; native
  [`scasm()`](https://rdrr.io/pkg/mgcv/man/scasm.html) fits default to
  `FALSE`. Requesting multiple smooths no longer causes an error
  (GRA-006).

- [`simulate.gamm()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  now respects the supplied `data` argument. `smooth_samples.gamm()` and
  `overview.gamm()` now forward additional arguments to their underlying
  GAM methods instead of ignoring them (GRA-008).

## gratia 0.11.2

CRAN release: 2026-02-07

### User visible changes

- *gratia* now only handles shape constrained models fitted using *scam*
  version 1.2-21 or later. This is due to breaking changes in *scam*,
  and new functionality in that package, which simplifies *gratia*.

- *gratia* also now depends on *dplyr* version 1.2.0 or later.

- Histogram bars drawn by
  [`residuals_hist_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_hist_plot.md)
  and points in
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md),
  [`residuals_linpred_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_linpred_plot.md),
  [`observed_fitted_plot()`](https://gavinsimpson.github.io/gratia/reference/observed_fitted_plot.md),
  and
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md),
  and hence
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md),
  are now filled with a dark shade of grey and use a light colour for
  the border of the bars.

### New features

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now works for constrained factor smooths (`bs = "sz"`), treating them
  in the same way as random factor smooths (`bs = "fs"`). Lack of
  support reported by [@vrest-png](https://github.com/vrest-png)
  [\#362](https://github.com/gavinsimpson/gratia/issues/362)

  Also handles higher order `bs = "sz"` terms.

- [`draw.derivatives()`](https://gavinsimpson.github.io/gratia/reference/draw.derivatives.md)
  can now differentiate random and constrained factor smooths through
  the colour aesthetic via new argument `differentiate_factor_smooths`.

- [`model_terms()`](https://gavinsimpson.github.io/gratia/reference/model_terms.md)
  returns the names of all terms in a model.
  [\#388](https://github.com/gavinsimpson/gratia/issues/388)

### Bug fixes

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  now excludes interactions in models with multiple linear predictors,
  matching the existing single-predictor behaviour
  ([\#369](https://github.com/gavinsimpson/gratia/issues/369)).

- [`conditional_values()`](https://gavinsimpson.github.io/gratia/reference/conditional_values.md)
  would fail if supplied a numeric vector of data to condition on via
  the `condition` argument.
  [\#366](https://github.com/gavinsimpson/gratia/issues/366)

- *gratia* worked inconsistently with tensor product smooths containing
  a random effect `bs = "re"` marginal. Reported
  [\#358](https://github.com/gavinsimpson/gratia/issues/358) and fixed
  by [@asgersvenning](https://github.com/asgersvenning)
  [\#360](https://github.com/gavinsimpson/gratia/issues/360), with
  additional changes by Gavin Simpson.

- Argument `mvn_method` was not being passed on to the lower workhorse
  functions that did the sampling.
  [\#381](https://github.com/gavinsimpson/gratia/issues/381)

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  would fail if there were no other terms in the model but the focal
  term.

## gratia 0.11.1

CRAN release: 2025-08-25

### User visible changes

- [`residuals_hist_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_hist_plot.md)
  and hence
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  now centre the middle bin of the histogram at 0. In part this was due
  to *ggplot2*’s new binning algorithm leading to potentially odd
  choices for the bin breaks in the context of model residuals.

### New features

- [`quantile_residuals()`](https://gavinsimpson.github.io/gratia/reference/quantile_residuals.md)
  now supports more of *mgcv*’s families:
  1.  [`scat()`](https://rdrr.io/pkg/mgcv/man/scat.html),
  2.  [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html)
  3.  [`betar()`](https://rdrr.io/pkg/mgcv/man/Beta.html),
  4.  [`tw()`](https://rdrr.io/pkg/mgcv/man/Tweedie.html).
- Several user friendliness improvements in
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md):
  - now better handles the case where there are multiple smooths for
    which partial derivatives are required,
  - correctly identifies smooths that involve random effect terms
    (i.e. any smooth or tensor product marginal smooths with
    `bs %in% c("re", "fs")`) and ignores them,
  - identifies and ignores univariate smooths, and
  - displays more informative error messages to explain what was wrong.

  Part of discussion with [@BenFN121](https://github.com/BenFN121) in
  [\#356](https://github.com/gavinsimpson/gratia/issues/356).

### Bug fixes

- [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  threw an error when the `select` argument was used.
  [\#356](https://github.com/gavinsimpson/gratia/issues/356) reported by
  [@BenFN121](https://github.com/BenFN121)

- [`draw.conditional_values()`](https://gavinsimpson.github.io/gratia/reference/draw.conditional_values.md)
  was setting a label on the fill aesthetic even if that aesthetic was
  not being used. In *ggplot2* v4.0.0 this resulted in a warning, which
  is fixed.

## gratia 0.11.0

CRAN release: 2025-08-18

*gratia* now has a [paper](https://doi.org/10.21105/joss.06962)
describing the package in the [Journal of Open Source
Software](https://joss.theoj.org/). If you use *gratia* in your work,
please cite this paper rather than the generic citation previously
created by [`citation()`](https://rdrr.io/r/utils/citation.html):

> Simpson, G.L. (2024) gratia: An R package for exploring generalized
> additive models. *The Journal of Open Source Software* **9**, 6962.

### User visible changes

- Experimental support for computing with parallel processes via the
  *purrr* 📦 in
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  and
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md),
  though it is of limited use in the latter. Parallel processing will
  operate if a call to
  [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html)
  has been issued in the current R session.

- Rug plots in
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  now only show the unique data values to avoid needless overplotting.
  This behaviour is controlled via new argument `distinct_rug`. Setting
  this to `FALSE` will get the previous behaviour.

- [`simulate.gam()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  gains a [`print()`](https://rdrr.io/r/base/print.html) method and thus
  no longer prints its attributes.

- `citation("gratia")` now suggests to use Simpson (2024) *Journal of
  Open Source Software* **9**(104), 9862, when citing the package.

- [`simulate.gam()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  now returns a data frame, bringing it into line with
  `stats::simulate.lm()`.

- With soap film smooths,
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  no longer plots points that are deemed outside the boundary of the
  soap film (as determined by
  [`mgcv::inSide()`](https://rdrr.io/pkg/mgcv/man/inSide.html)).
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  continues to return these points however, because it might be
  confusing to suddenly lose evaluation points. This behaviour can be
  controlled by the argument `clip`, which is available to
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`smooth_estimates.gam()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  currently.

- [`draw.compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/draw.compare_smooths.md)
  now uses “Partial effect” as the y-axis label, in common with other
  partial effect plots in *gratia*.

### New features

- [`assemble()`](https://gavinsimpson.github.io/gratia/reference/assemble.md)
  is a new generic function for assembling sets of plots from model
  objects. It is effectively
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  but without actually plotting on the current device. Instead it
  returns a list of `ggplot` objects. Currently, a method for `"gam"`
  models,
  [`assemble.gam()`](https://gavinsimpson.github.io/gratia/reference/assemble.gam.md),
  is provided which
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  uses. Part of the wish of [@ha0ye](https://github.com/ha0ye)
  [\#35](https://github.com/gavinsimpson/gratia/issues/35)

- [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  with `method = "simulate"` can now handle *mgcv*’s multivariate normal
  models fitted with `family = mvn()`and Tweedie location scale models
  fitted with `family = twlss()`.

- `fix_family_rd()` is an (currently) internal function that extends
  [`mgcv::fix.family.rd()`](https://rdrr.io/pkg/mgcv/man/fix.family.link.html).
  This function adds a `rfoo()` function to the `$rd` component of the
  [`family()`](https://rdrr.io/r/stats/family.html) object stored in the
  model. This function is used to generate new values of the response at
  supplied values of the linear predictor. `fix_family_rd()` calls
  [`mgcv::fix.family.rd()`](https://rdrr.io/pkg/mgcv/man/fix.family.link.html)
  so it is backward compatible with *mgcv*’s behaviour, but it is
  designed to extend the behaviour through support for a richer set of
  models.

  Currently, `fix_family_rd()` adds support for multivariate normal
  models fitted with `family = mvn()` and location-scale Tweedie models
  fitted with `family = twlss()`, but the latter is currently slow.

  The functionality of `fix_family_rd()` may move to another package or
  even to *mgcv* if suitable.

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  can now be used to compare named smooths using
  `select = c("s(x):f1", "s(x):f2")` etc, where the vector of smooth
  names must match exactly something returned by
  [`smooths()`](https://gavinsimpson.github.io/gratia/reference/smooths.md).
  Smooths to be compared must have the same covariate (`x` in the
  example) and same factor-by variable (`f` in the example). Tensor
  product factor-by smooths are handled likewise. This effectively
  handles the problem of
  [\#315](https://github.com/gavinsimpson/gratia/issues/315), reported
  by [@3rd3](https://github.com/3rd3).

  Additionally,
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  with `group_means = TRUE` can now include group means specified using
  a random effect smooth, e.g. following the above example for `select`,
  a random effect smooth `s(f, bs = "re")`, with name `s(f)`, is looked
  for in the model matrix and its effects included in the comparisons.

- [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  gains argument `.observed_only` which allows simple filtering of the
  combinations of values specified in the slice to those that are in the
  data frame supplied or in the model frame of a fitted GAM.

- [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md),
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md),
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md),
  and
  [`simulate.gam()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  now simulate for all linear predictors (i.e., all responses) in
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html) and
  [`multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html) models as
  these are all location parameter linear predictors.

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now works for GAMs fitted with families
  [`ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html),
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html), and
  [`multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html). The
  non-working of `fitted-values()` for
  [`ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html) models was reported
  in [\#341](https://github.com/gavinsimpson/gratia/issues/341) by
  [@rroyaute](https://github.com/rroyaute)

- [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md),
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md),
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md),
  `derivatives_samples()`, and
  [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  now all work with models fitted by
  [`scam::scam()`](https://rdrr.io/pkg/scam/man/scam.html).

- [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  can now take a vector of coefficients for the basis functions when
  using the default method:
  `basis(s(x), data = df, coefficients = rnorm(10))`. Wish of
  [\#136](https://github.com/gavinsimpson/gratia/issues/136)

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  can now handle soap film smooths with known boundary values, and with
  nested boundaries.

- [`scale_fill_partial_effect()`](https://gavinsimpson.github.io/gratia/reference/scale_fill_partial_effect.md)
  is a *ggplot* scale function that implements the default diverging
  red-blue gradient used by *gratia* when plotting partial effect
  surfaces for multivariate smooths.

- [`quantile_residuals()`](https://gavinsimpson.github.io/gratia/reference/quantile_residuals.md)
  computes probability integral transform (PIT) and randomised quantile
  residuals for some GAMs and GLMs. Currently only models fitted with a
  [`gaussian()`](https://rdrr.io/r/stats/family.html),
  [`binomial()`](https://rdrr.io/r/stats/family.html),
  [`Gamma()`](https://rdrr.io/r/stats/family.html), or
  [`poisson()`](https://rdrr.io/r/stats/family.html) family are
  supported.

- [`residuals_linpred_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_linpred_plot.md)
  and
  [`residuals_hist_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_hist_plot.md)
  can now use PIT or randomised quantile residuals in their diagnostic
  plots.

### Bug fixes

- [`conditional_values()`](https://gavinsimpson.github.io/gratia/reference/conditional_values.md)
  would fail if a variable it was conditioning on was also a name of a
  function. [\#323](https://github.com/gavinsimpson/gratia/issues/323)
  (but not really fixed when this was initially closed)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  was only keeping one set of factor levels when there were multiple
  parametric factor terms in a model. Reported by
  [@tamas-ferenci](https://github.com/tamas-ferenci) as part of
  discussion to
  [\#284](https://github.com/gavinsimpson/gratia/issues/284)

- [`mh_draws()`](https://gavinsimpson.github.io/gratia/reference/mh_draws.md)
  would fail in the case of drawing only `n = 1` samples.
  [\#328](https://github.com/gavinsimpson/gratia/issues/328) Reported by
  [@zsusswein](https://github.com/zsusswein)

- [`simulate.gam()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  now works for the [`ocat()`](https://rdrr.io/pkg/mgcv/man/ocat.html)
  family, which has a non-standard `rd` function in its
  [`family()`](https://rdrr.io/r/stats/family.html) object. Reported by
  [@hhp94](https://github.com/hhp94),
  [\#319](https://github.com/gavinsimpson/gratia/issues/319)

- [`gaussian_draws()`](https://gavinsimpson.github.io/gratia/reference/gaussian_draws.md)
  would fail in some cases with *gamm4* models because the coefficients
  were returned as a vector, not the expected matrix.
  [\#332](https://github.com/gavinsimpson/gratia/issues/332) reported by
  [@JaredStufft-Elion](https://github.com/JaredStufft-Elion)

- [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  would generate very many warnings when plotting spline on the sphere
  smoothers (`bs = "sos"`) because
  [`geom_tile()`](https://ggplot2.tidyverse.org/reference/geom_tile.html)
  was creating tiles that extended beyond valid geographical coordinates
  for the tile centre coordinates that it was being provided. The
  function that creates the data to evaluate the spline at now tries to
  avoid this. Note this fix is not a complete solution.
  [\#334](https://github.com/gavinsimpson/gratia/issues/334) Reported by
  [@StefanoMezzini](https://github.com/StefanoMezzini)

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  failed to extract the link an inverse link functions for
  [`mvn()`](https://rdrr.io/pkg/mgcv/man/mvn.html) and
  [`multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html) models.

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  now work correctly for models fitted with the
  [`ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html) family.
  [\#341](https://github.com/gavinsimpson/gratia/issues/341) Reported by
  [@rroyaute](https://github.com/rroyaute)

- [`basis.scam()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  was incorrectly trying to identify the smooths named in `select`.

- [`basis.scam()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  would fail if the SCAM contained any non-constrained (i.e.  ordinary)
  smooths.

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  was displaying more significant digits in the p values than it was
  accurate to in terms of reporting p values as “\<0.001”. A new
  argument `digits` controls how many digits are used when formatting p
  values, with default of `3`.

- [`theta()`](https://gavinsimpson.github.io/gratia/reference/theta.md)
  now works for models fitted with the
  [`gfam()`](https://rdrr.io/pkg/mgcv/man/gfam.html) family. Previously
  it would fail because it assumes all `family()$getTheta` functions had
  an argument `trans` to transform the theta values to the correct
  scale.

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  was not showing the model intercept, and was displaying slightly
  different results from those shown by
  [`summary.gam()`](https://rdrr.io/pkg/mgcv/man/summary.gam.html).

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  was not adding any known boundary condition that was part of a soap
  film smooth.

- [`draw.gamlss()`](https://gavinsimpson.github.io/gratia/reference/draw.gamlss.md)
  (for [`GJRM::gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html)
  models) now doesn’t fail with an error if there is more than a single
  smooth in any of the linear predictors.

## gratia 0.10.0

CRAN release: 2024-12-19

### New features

- [`conditional_values()`](https://gavinsimpson.github.io/gratia/reference/conditional_values.md)
  and its
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method compute and plot predictions from a fitted GAM that are
  conditional on one or more covariates. The function is a wrapper
  around
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  but allows the user simple ways to specify which covariates to
  condition on and at what values those covariates should take. It
  provides similar functionality to
  [`marginaleffects::plot_predictions()`](https://rdrr.io/pkg/marginaleffects/man/plot_predictions.html),
  but is simpler. See
  [\#300](https://github.com/gavinsimpson/gratia/issues/300).

- [`penalty()`](https://gavinsimpson.github.io/gratia/reference/penalty.md)
  and
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  can now allow the smooth to be reparameterized such that the resulting
  basis has an identity matrix. This more clearly highlights the penalty
  null space, the functions that the penalty has no effect on.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  gain argument `caption`, which, if set to `FALSE` will not plot the
  smooth basis type as a caption on the plot.
  [\#307](https://github.com/gavinsimpson/gratia/issues/307)

- [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  and
  [`qq_plot.gam()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  now allow the user to set a random seed that is used when generating
  reference quantiles with `method = "uniform"` or
  `method = "simulate"`.

### Bug fixes

- [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  was ignoring the `scale` argument.
  [\#293](https://github.com/gavinsimpson/gratia/issues/293) Reported by
  [@jonathonmellor](https://github.com/jonathonmellor)

- Argument `level` to
  [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  was included accidentally. As of v0.9.2.9002 this argument is
  deprecated and using it will now generate a warning.
  [\#291](https://github.com/gavinsimpson/gratia/issues/291)

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  was not plotting cyclic P spline smooths. Reported by
  [@Zuckerbrot](https://github.com/Zuckerbrot)
  [\#297](https://github.com/gavinsimpson/gratia/issues/297)

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  would fail for `"fs"` smooths with other parametric effects in the
  model. Reported by [@mahonmb](https://github.com/mahonmb)
  [\#301](https://github.com/gavinsimpson/gratia/issues/301)

- Partial residuals in
  [`partial_residuals()`](https://gavinsimpson.github.io/gratia/reference/partial_residuals.md)
  and
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  were wrong for GAMs fitted with `family = binomial()` where the
  `weights` argument contained the binomial sample sizes because the
  prior weights were being used to form weighted working residuals. Now
  working weights are used instead. Reported by
  [@emchuron](https://github.com/emchuron)
  [\#273](https://github.com/gavinsimpson/gratia/issues/273)

- Internal function `gammals_link()` was expecting `"theta"` as a
  synonym for the scale parameter but the master table has `"phi"` coded
  as the synonym. Now both work as expected.

- [`level()`](https://gavinsimpson.github.io/gratia/reference/ref_level.md)
  assumed that `level` would have only a single value even though it
  could handle multiple levels.
  [\#321](https://github.com/gavinsimpson/gratia/issues/321)

## gratia 0.9.2

CRAN release: 2024-06-25

### Breaking changes

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  slightly escaped the great renaming that happened for 0.9.0. Columns
  `type` and `term` did not gain a prefix `.`. This is now rectified and
  these two columns are now `.type` and `.term`.

### User visible changes

- Plots of random effects are now labelled with their smooth label.
  Previously, the title was taken fro the variable involved in the
  smooth, but this doesn’t work for terms like
  `s(subject, continuous_var, bs = "re")` for random slopes, which
  previously would have the title `"subject"`. Now such terms will have
  title `"s(subject,continuous_var)"`. Simple random intercept terms,
  `s(subject, bs = "re")`, are now titled `"s(subject)"`.
  [\#287](https://github.com/gavinsimpson/gratia/issues/287)

- The vignettes

  1.  `custom-plotting.Rmd`, and
  2.  `posterior-simulation.Rmd` were moved to `vignettes/articles` and
      thus are no longer available as package vignettes. Instead, they
      are accessible as Articles through the package website:
      <https://gavinsimpson.github.io/gratia/>

### New features

- [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  now works for [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) models
  with multiple linear predictors, but currently only the location
  parameter is supported. The parameter is indicated through a new
  variable `.parameter` in the returned object.

### Bug fixes

- [`partial_residuals()`](https://gavinsimpson.github.io/gratia/reference/partial_residuals.md)
  was computing partial residuals from the *deviance* residuals. For
  compatibility with
  [`mgcv::plot.gam()`](https://rdrr.io/pkg/mgcv/man/plot.gam.html),
  partial residuals are now computed from the *working* residuals.
  Reported by [@wStockhausen](https://github.com/wStockhausen)
  [\#273](https://github.com/gavinsimpson/gratia/issues/273)

- [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  was not passing the `ci_col` argument on
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  and
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md).
  Reported by Sate Ahmed.

- Couldn’t pass `mvn_method` on to posterior sampling functions from
  user facing functions
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md),
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md),
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md),
  [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md),
  and `repsonse_derivatives()`. Reported by
  [@stefgehrig](https://github.com/stefgehrig)
  [\#279](https://github.com/gavinsimpson/gratia/issues/279)

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  works again for quantile GAMs fitted by `qgam()`.

- [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  was not applying `shift` to the estimate and upper and lower interval.
  [\#280](https://github.com/gavinsimpson/gratia/issues/280) reported by
  [@TIMAVID](https://github.com/TIMAVID) &
  [@rbentham](https://github.com/rbentham)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  and
  [`draw.parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/draw.parametric_effects.md)
  would forget about the levels of factors (intentionally), but this
  would lead to problems with ordered factors where the ordering of
  levels was not preserved. Now,
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  returns a named list of factor levels as attribute `"factor_levels"`
  containing the required information and the order of levels is
  preserved when plotting.
  [\#284](https://github.com/gavinsimpson/gratia/issues/284) Reported by
  [@mhpob](https://github.com/mhpob)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  would fail if there were parametric terms in the model but they were
  all interaction terms (which we don’t currently handle).
  [\#282](https://github.com/gavinsimpson/gratia/issues/282)

## gratia 0.9.0

CRAN release: 2024-03-27

### Breaking changes

- Many functions now return objects with different named variables. In
  order to avoid clashes with variable names used in user’s models or
  data, a period (`.`) is now being used as a prefix for generated
  variable names. The functions whose names have changed are:
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md),
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md),
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md),
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md),
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md),
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md),
  and
  [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md).
  In addition,
  [`add_confint()`](https://gavinsimpson.github.io/gratia/reference/add_confint.md)
  also adds newly-named variables.

  ``` R
  1. `est` is now `.estimate`,
  2. `lower` and `upper` are now `.lower_ci` and `.upper_ci`,
  3. `draw` and `row` and now `.draw` and `.row` respectively,
  4. `fitted`, `se`, `crit` are now `.fitted`, `.se`, `.crit`, respectively
  5. `smooth`, `by`, and `type` in `smooth_estimates()` are now `.smooth`,
     `.by`, `.type`, respectively.
  ```

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  and
  [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  now work more like
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md);
  in place of the `var` and `data` columns, *gratia* now stores the data
  variables at which the derivatives were evaluated as columns in the
  object with their actual variable names.

- The way spline-on-the-sphere (SOS) smooths (`bs = "sos"`) are plotted
  has changed to use
  [`ggplot2::coord_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html)
  instead of the previously-used
  [`ggplot2::coord_map()`](https://ggplot2.tidyverse.org/reference/coord_map.html).
  This changed has been made as a result of
  [`coord_map()`](https://ggplot2.tidyverse.org/reference/coord_map.html)
  being soft-deprecated (“superseded”) for a few minor versions of
  ggplot2 by now already, and changes to the guides system in version
  3.5.0 of ggplot2.

  The axes on plots created with
  [`coord_map()`](https://ggplot2.tidyverse.org/reference/coord_map.html)
  never really worked correctly and changing the angle of the tick
  labels never worked. As
  [`coord_map()`](https://ggplot2.tidyverse.org/reference/coord_map.html)
  is superseded, it didn’t receive the updates to the guides system and
  a side effect of these changes, the code that plotted SOS smooths was
  producing a warning with the release of ggplot2 version 3.5.0.

  The projection settings used to draw SOS smooths was previously
  controlled via arguments `projection` and `orientation`. These
  arguments do not affect
  [`ggplot2::coord_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html),
  Instead the projection used is controlled through new argument `crs`,
  which takes a PROJ string detailing the projection to use or an
  integer that refers to a known coordinate reference system (CRS). The
  default projection used is `+proj=ortho +lat_0=20 +lon_0=XX` where
  `XX` is the mean of the longitude coordinates of the data points.

#### Defunct and deprecated functions and arguments

##### Defunct

- [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md)
  was deprecated in gratia version 0.7.0. This function and all it’s
  methods have been removed from the package. Use
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  instead.

##### Deprecated functions

The following functions were deprecated in version 0.9.0 of gratia. They
will eventually be removed from the package as part of a clean up ahead
of an eventual 1.0.0 release. These functions will become defunct by
version 0.11.0 or 1.0.0, whichever is released soonest.

- [`evaluate_parametric_term()`](https://gavinsimpson.github.io/gratia/reference/evaluate_parametric_term.md)
  has been deprecated. Use
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  instead.

- [`datagen()`](https://gavinsimpson.github.io/gratia/reference/datagen.md)
  has been deprecated. It never really did what it was originally
  designed to do, and has been replaced by
  [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md).

##### Deprecated arguments

To make functions in the package more consistent, the arguments
`select`, `term`, and `smooth` are all used for the same thing and hence
the latter two have been deprecated in favour of `select`. If a
deprecated argument is used, a warning will be issued but the value
assigned to the argument will be assigned to `select` and the function
will continue.

### User visible changes

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  now uses a single call to the RNG to generate draws from the posterior
  of smooths. Previous to version 0.9.0,
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  would do a separate call to
  [`mvnfast::rmvn()`](https://rdrr.io/pkg/mvnfast/man/rmvn.html) for
  each smooth. As a result, the result of a call to
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  on a model with multiple smooths will now produce different results to
  those generated previously. To regain the old behaviour, add
  `rng_per_smooth = TRUE` to the
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  call.

  Note, however, that using per-smooth RNG calls with `method = "mh"`
  will be very inefficient as, with that method, posterior draws for all
  coefficients in the model are sampled at once. So, only use
  `rng_per_smooth = TRUE` with `method = "gaussian"`.

- The output of
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  and its
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method have changed for tensor product smooths that involve one or
  more 2D marginal smooths. Now, if no covariate values are supplied via
  the `data` argument,
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  identifies if one of the marginals is a 2d surface and allows the
  covariates involved in that surface to vary fastest, ahead of terms in
  other marginals. This change has been made as it provides a better
  default when nothing is provided to `data`.

  This also affects
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md).

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now has some level of support for location, scale, shape families.
  Supported families are
  [`mgcv::gaulss()`](https://rdrr.io/pkg/mgcv/man/gaulss.html),
  [`mgcv::gammals()`](https://rdrr.io/pkg/mgcv/man/gammals.html),
  [`mgcv::gumbls()`](https://rdrr.io/pkg/mgcv/man/gumbls.html),
  [`mgcv::gevlss()`](https://rdrr.io/pkg/mgcv/man/gevlss.html),
  [`mgcv::shash()`](https://rdrr.io/pkg/mgcv/man/shash.html),
  [`mgcv::twlss()`](https://rdrr.io/pkg/mgcv/man/twlss.html), and
  [`mgcv::ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html).

- *gratia* now requires *dplyr* versions \>= 1.1.0 and *tidyselect* \>=
  1.2.0.

- A new vignette *Posterior Simulation* is available, which describes
  how to do posterior simulation from fitted GAMs using {gratia}.

### New features

- Soap film smooths using basis `bs = "so"` are now handled by
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md),
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  etc. [\#8](https://github.com/gavinsimpson/gratia/issues/8)

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  is a new function for computing derivatives of the response with
  respect to a (continuous) focal variable. First or second order
  derivatives can be computed using forward, backward, or central finite
  differences. The uncertainty in the estimated derivative is determined
  using posterior sampling via
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md),
  and hence can be derived from a Gaussian approximation to the
  posterior or using a Metropolis Hastings sampler (see below.)

- [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  is the work horse function behind
  [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md),
  which computes and returns posterior draws of the derivatives of any
  additive combination of model terms. Requested by
  [@jonathanmellor](https://github.com/jonathanmellor)
  [\#237](https://github.com/gavinsimpson/gratia/issues/237)

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  can now simulate response data from gamma, Tweedie and ordered
  categorical distributions.

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  gains two new example models `"gwf2"`, simulating data only from Gu &
  Wahba’s *f2* function, and `"lwf6"`, example function 6 from Luo &
  Wahba (1997 JASA 92(437), 107-116).

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  can also simulate data for use with GAMs fitted using
  `family = gfam()` for grouped families where different types of data
  in the response are handled.
  [\#266](https://github.com/gavinsimpson/gratia/issues/266) and part of
  [\#265](https://github.com/gavinsimpson/gratia/issues/265)

- [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  and
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  can now use the Metropolis Hastings sampler from
  [`mgcv::gam.mh()`](https://rdrr.io/pkg/mgcv/man/gam.mh.html), instead
  of a Gaussian approximation, to sample from the posterior distribution
  of the model or specific smooths respectively.

- [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  is a new function in the family of
  [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  and
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md).
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  returns draws from the posterior distribution of the response,
  combining the uncertainty in the estimated expected value of the
  response and the dispersion of the response distribution. The
  difference between
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  and
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md)
  is that the latter only includes variation due to drawing samples from
  the conditional distribution of the response (the uncertainty in the
  expected values is ignored), while the former includes both sources of
  uncertainty.

- [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  can new use a matrix of user-supplied posterior draws. Related to
  [\#120](https://github.com/gavinsimpson/gratia/issues/120)

- [`add_fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/add_fitted_samples.md),
  [`add_predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/add_fitted_samples.md),
  [`add_posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/add_fitted_samples.md),
  and
  [`add_smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/add_fitted_samples.md)
  are new utility functions that add the respective draws from the
  posterior distribution to an existing data object for the covariate
  values in that object: `obj |> add_posterior_draws(model)`.
  [\#50](https://github.com/gavinsimpson/gratia/issues/50)

- [`basis_size()`](https://gavinsimpson.github.io/gratia/reference/basis_size.md)
  is a new function to extract the basis dimension (number of basis
  functions) for smooths. Methods are available for objects that inherit
  from classes `"gam"`, `"gamm"`, and `"mgcv.smooth"` (for individual
  smooths).

- [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  gains a method for data frames and tibbles.

- [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md)
  gains a method for data frames and tibbles.

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now works with models fitted using the
  [`mgcv::ocat()`](https://rdrr.io/pkg/mgcv/man/ocat.html) family. The
  predicted probability for each category is returned, alongside a Wald
  interval created using the standard error (SE) of the estimated
  probability. The SE and estimated probabilities are transformed to the
  logit (linear predictor) scale, a Wald credible interval is formed,
  which is then back-transformed to the response (probability) scale.

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  now works for GAMMs fitted using
  [`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html). Fitted
  (predicted) values only use the GAM part of the model, and thus
  exclude the random effects.

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  work for models fitted using the
  [`cnorm()`](https://rdrr.io/pkg/mgcv/man/cnorm.html) family.

- A worm plot can now be drawn in place of the QQ plot with
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  via new argument `use_worm = TRUE`.
  [\#62](https://github.com/gavinsimpson/gratia/issues/62)

- [`smooths()`](https://gavinsimpson.github.io/gratia/reference/smooths.md)
  now works for models fitted with
  [`mgcv::gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html).

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  now returns the basis dimension for each smooth and gains an argument
  `stars` which if `TRUE` add significance stars to the output plus a
  legend is printed in the tibble footer. Part of wish of
  [@noamross](https://github.com/noamross)
  [\#214](https://github.com/gavinsimpson/gratia/issues/214)

- New
  [`add_constant()`](https://gavinsimpson.github.io/gratia/reference/add_constant.md)
  and
  [`transform_fun()`](https://gavinsimpson.github.io/gratia/reference/transform_fun.md)
  methods for
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md).

- [`evenly()`](https://gavinsimpson.github.io/gratia/reference/evenly.md)
  gains arguments `lower` and `upper` to modify the lower and / or upper
  bound of the interval over which evenly spaced values will be
  generated.

- [`add_sizer()`](https://gavinsimpson.github.io/gratia/reference/add_sizer.md)
  is a new function to add information on whether the derivative of a
  smooth is significantly changing (where the credible interval excludes
  0). Currently, methods for
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  objects are implemented. Part of request of
  [@asanders11](https://github.com/asanders11)
  [\#117](https://github.com/gavinsimpson/gratia/issues/117)

- [`draw.derivatives()`](https://gavinsimpson.github.io/gratia/reference/draw.derivatives.md)
  gains arguments `add_change` and `change_type` to allow derivatives of
  smooths to be plotted with indicators where the credible interval on
  the derivative excludes 0. Options allow for periods of decrease or
  increase to be differentiated via `change_type = "sizer"` instead of
  the default `change_type = "change"`, which emphasises either type of
  change in the same way. Part of wish of
  [@asanders11](https://github.com/asanders11)
  [\#117](https://github.com/gavinsimpson/gratia/issues/117)

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  can now group factor by smooths for a given factor into a single
  panel, rather than plotting the smooths for each level in separate
  panels. This is achieved via new argument `grouped_by`. Requested by
  [@RPanczak](https://github.com/RPanczak)
  [\#89](https://github.com/gavinsimpson/gratia/issues/89)

  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  can now also group factor by smooths for a given factor into a single
  panel.

- The underlying plotting code used by `draw_smooth_estimates()` for
  most univariate smooths can now add change indicators to the plots of
  smooths if those change indicators are added to the object created by
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  using
  [`add_sizer()`](https://gavinsimpson.github.io/gratia/reference/add_sizer.md).
  See the example in
  [`?draw.smooth_estimates`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md).

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  can, when evaluating a 3D or 4D tensor product smooth, identify if one
  or more 2D smooths is a marginal of the tensor product. If users do
  not provide covariate values at which to evaluate the smooths,
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  will focus on the 2D marginal smooth (or the first if more than one is
  involved in the tensor product), instead of following the ordering of
  the terms in the definition of the tensor product.
  [\#191](https://github.com/gavinsimpson/gratia/issues/191)

  For example, in `te(z, x, y, bs = c(cr, ds), d = c(1, 2))`, the second
  marginal smooth is a 2D Duchon spline of covariates `x` and `y`.
  Previously,
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  would have generated `n` values each for `z` and `x` and `n_3d` values
  for `y`, and then evaluated the tensor product at all combinations of
  those generated values. This would ignore the structure implicit in
  the tensor product, where we are likely to want to know how the
  surface estimated by the Duchon spline of `x` and `y` smoothly varies
  with `z`. Previously
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  would generate surfaces of `z` and `x`, varying by `y`. Now,
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  correctly identifies that one of the marginal smooths of the tensor
  product is a 2D surface and will focus on that surface varying with
  the other terms in the tensor product.

  This improved behaviour is needed because in some
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) models it is not
  always possible to do the obvious thing and reorder the smooths when
  defining the tensor product to be
  `te(x, y, z, bs = c(ds, cr), d = c(2, 1))`. When `discrete = TRUE` is
  used with [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) the terms
  in the tensor product may get rearranged during model setup for
  maximum efficiency (See *Details* in
  [`?mgcv::bam`](https://rdrr.io/pkg/mgcv/man/bam.html)).

  Additionally,
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  now also works the same way.

- New function
  [`null_deviance()`](https://gavinsimpson.github.io/gratia/reference/null_deviance.md)
  that extracts the null deviance of a fitted model.

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md),
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md),
  [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md),
  [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md),
  and
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  now all work for models fitted with
  [`scam::scam()`](https://rdrr.io/pkg/scam/man/scam.html). Where it
  matters, current support extends only to univariate smooths.

- [`generate_draws()`](https://gavinsimpson.github.io/gratia/reference/post_draws.md)
  is a new low-level function for generating posterior draws from fitted
  model coefficients. `generate_daws()` is an S3 generic function so is
  extensible by users. Currently provides a simple interface to a simple
  Gaussian approximation sampler
  ([`gaussian_draws()`](https://gavinsimpson.github.io/gratia/reference/gaussian_draws.md))
  and the simple Metropolis Hastings sample
  ([`mh_draws()`](https://gavinsimpson.github.io/gratia/reference/mh_draws.md))
  available via
  [`mgcv::gam.mh()`](https://rdrr.io/pkg/mgcv/man/gam.mh.html).
  [\#211](https://github.com/gavinsimpson/gratia/issues/211)

- [`smooth_label()`](https://gavinsimpson.github.io/gratia/reference/smooth_label.md)
  is a new function for extracting the labels ‘mgcv’ creates for smooths
  from the smooth object itself.

- [`penalty()`](https://gavinsimpson.github.io/gratia/reference/penalty.md)
  has a default method that works with
  [`s()`](https://rdrr.io/pkg/mgcv/man/s.html),
  [`te()`](https://rdrr.io/pkg/mgcv/man/te.html),
  [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html), and
  [`ti()`](https://rdrr.io/pkg/mgcv/man/te.html), which create a smooth
  specification.

- [`transform_fun()`](https://gavinsimpson.github.io/gratia/reference/transform_fun.md)
  gains argument `constant` to allow for the addition of a constant
  value to objects (e.g. the estimate and confidence interval). This
  enables a single `obj |> transform_fun(fun = exp, constant = 5)`
  instead of separate calls to
  [`add_constant()`](https://gavinsimpson.github.io/gratia/reference/add_constant.md)
  and then
  [`transform_fun()`](https://gavinsimpson.github.io/gratia/reference/transform_fun.md).
  Part of the discussion of
  [\#79](https://github.com/gavinsimpson/gratia/issues/79)

- [`model_constant()`](https://gavinsimpson.github.io/gratia/reference/model_constant.md)
  is a new function that simply extracts the first coefficient from the
  estimated model.

### Bug fixes

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  and related family functions for the
  [`ocat()`](https://rdrr.io/pkg/mgcv/man/ocat.html) weren’t correctly
  identifying the family name and as a result would throw an error even
  when passed an object of the correct family.

  [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  now work correctly for the
  [`betar()`](https://rdrr.io/pkg/mgcv/man/Beta.html) family in a fitted
  GAM.

- The [`print()`](https://rdrr.io/r/base/print.html) method for
  [`lp_matrix()`](https://gavinsimpson.github.io/gratia/reference/lp_matrix.md)
  now converts the matrix to a data frame before conversion to a tibble.
  This makes more sense as it results in more typical behaviour as the
  columns of the printed object are doubles.

- Constrained factor smooths (`bs = "sz"`) where the factor is not the
  first variable mentioned in the smooth (i.e. `s(x, f, bs = "sz")` for
  continuous `x` and factor `f`) are now plottable with
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md).
  [\#208](https://github.com/gavinsimpson/gratia/issues/208)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  was unable to handle special parametric terms like `poly(x)` or
  `log(x)` in formulas. Reported by [@fhui28](https://github.com/fhui28)
  [\#212](https://github.com/gavinsimpson/gratia/issues/212)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  now works better for location, scale, shape models. Reported by
  [@pboesu](https://github.com/pboesu)
  [\#45](https://github.com/gavinsimpson/gratia/issues/45)

- `parametric_effects` now works when there are missing values in one or
  more variables used in a fitted GAM.
  [\#219](https://github.com/gavinsimpson/gratia/issues/219)

- [`response_derivatives()`](https://gavinsimpson.github.io/gratia/reference/response_derivatives.md)
  was incorrectly using `.data` with *tidyselect* selectors.

- [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md)
  could not handle logical variables in a GAM fit as mgcv stores these
  as numerics in the `var.summary`. This affected
  [`evenly()`](https://gavinsimpson.github.io/gratia/reference/evenly.md)
  and
  [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md).
  [\#222](https://github.com/gavinsimpson/gratia/issues/222)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  would fail when two or more ordered factors were in the model.
  Reported by [@dsmi31](https://github.com/dsmi31)
  [\#221](https://github.com/gavinsimpson/gratia/issues/221)

- Continuous by smooths were being evaluated with the median value of
  the `by` variable instead of a value of 1.
  [\#224](https://github.com/gavinsimpson/gratia/issues/224)

- [`fitted_samples()`](https://gavinsimpson.github.io/gratia/reference/fitted_samples.md)
  (and hence
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md))
  now handles models with offset terms in the formula. Offset terms
  supplied via the `offset` argument are ignored by
  `mgcv:::predict.gam()` and hence are ignored also by `gratia`.
  Reported by [@jonathonmellor](https://github.com/jonathonmellor)
  [\#231](https://github.com/gavinsimpson/gratia/issues/231)
  [\#233](https://github.com/gavinsimpson/gratia/issues/233)

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  would fail on a `"fs"` smooth when a multivariate base smoother was
  used *and* the factor was not the last variable specified in the
  definition of the smooth:
  `s(x1, x2, f, bs = "fs", xt = list(bs = "ds"))` would work, but
  `s(f, x1, x2, bs = "fs", xt = list(bs = "ds"))` (or any ordering of
  variables that places the factor not last) would emit an obscure
  error. The ordering of the terms involved in the smooth now doesn’t
  matter. Reported by [@chrisaak](https://github.com/chrisaak)
  [\#249](https://github.com/gavinsimpson/gratia/issues/249).

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  would fail when plotting a multivariate base smoother used in an
  `"sz"` smooth. Now, this use case is identified and a message printed
  indicating that (currently) gratia doesn’t know how to plot such a
  smooth. Reported by [@chrisaak](https://github.com/chrisaak)
  [\#249](https://github.com/gavinsimpson/gratia/issues/249).

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  would fail when plotting a multivariate base smoother used in an
  `"fs"` smooth. Now, this use case is identified and a message printed
  indicating that (currently) gratia doesn’t know how to plot such a
  smooth. Reported by [@chrisaak](https://github.com/chrisaak)
  [\#249](https://github.com/gavinsimpson/gratia/issues/249).

- [`derivative_samples()`](https://gavinsimpson.github.io/gratia/reference/derivative_samples.md)
  would fail with `order = 2` and was only computing forward finite
  differences, regardless of `type` for `order = 1`. Partly reported by
  [@samlipworth](https://github.com/samlipworth)
  [\#251](https://github.com/gavinsimpson/gratia/issues/251).

- The
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for
  [`penalty()`](https://gavinsimpson.github.io/gratia/reference/penalty.md)
  was normalizing the penalty to the range 0–1, not the claimed and
  documented -1–1 with argument `normalize = TRUE`. This is now fixed.

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  was failing when `data` was supplied that contained more variables
  than were used in the smooth that was being sampled. Hence this
  generally fail unless a single smooth was being sampled from or the
  model contained only a single smooth. The function never intended to
  retain all the variables in `data` but was written in such a way that
  it would fail when relocating the data columns to the end of the
  posterior sampling object.
  [\#255](https://github.com/gavinsimpson/gratia/issues/255)

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  would fail when plotting a univariate tensor product smooth
  (e.g. `te(x)`, `ti(x)`, or
  [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html)). Reported by
  [@wStockhausen](https://github.com/wStockhausen)
  [\#260](https://github.com/gavinsimpson/gratia/issues/260)

- `plot.smooth()` was not printing the factor level in subtitles for
  ordered factor by smooths.

## gratia 0.8.2

CRAN release: 2024-01-09

- Small fixes for CRAN.

## gratia 0.8.1

CRAN release: 2023-02-02

### User visible changes

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  now returns objects with variables involved in smooths that have their
  correct name. Previously variables were named `.x1`, `.x2`, etc.
  Fixing [\#126](https://github.com/gavinsimpson/gratia/issues/126) and
  improving compatibility with
  [`compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/compare_smooths.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  allowed the variables to be named correctly.

- *gratia* now depends on version 1.8-41 or later of the *mgcv* package.

### New features

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  can now handle tensor products that include a marginal random effect
  smooth. Beware plotting such smooths if there are many levels,
  however, as a separate surface plot will be produced for each level.

### Bug fixes

- Additional fixes for changes in dplyr 1.1.0.

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  now works when sampling from posteriors of multiple smooths with
  different dimension.
  [\#126](https://github.com/gavinsimpson/gratia/issues/126) reported by
  [@Aariq](https://github.com/Aariq)

## gratia 0.8.0

### User visible changes

- {gratia} now depends on R version 4.1 or later.

- A new vignette “Data slices” is supplied with {gratia}.

- Functions in {gratia} have harmonised to use an argument named `data`
  instead of `newdata` for passing new data at which to evaluate
  features of smooths. A message will be printed if `newdata` is used
  from now on. Existing code does not need to be changed as `data` takes
  its value from `newdata`.

  Note that due to the way `...` is handled in R, if your R script uses
  the `data` argument, *and* is run with versions of gratia prior to 8.0
  (when released; 0.7.3.8 if using the development version) the
  user-supplied data will be silently ignored. As such, scripts using
  `data` should check that the installed version of gratia is \>= 0.8
  and package developers should update to depend on versions \>= 0.8 by
  using `gratia (>= 0.8)` in `DESCRIPTION`.

- The order of the plots of smooths has changed in
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  so that they again match the order in which smooths were specified in
  the model formula. See *Bug Fixes* below for more detail or
  [\#154](https://github.com/gavinsimpson/gratia/issues/154).

### New features

- Added basic support for GAMLSS (distributional GAMs) fitted with the
  [`gamlss()`](https://rdrr.io/pkg/GJRM/man/gamlss.html) function from
  package GJRM. Support is currently restricted to a
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method.

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  can now include the group means in the difference, which many users
  expected. To include the group means use `group_means = TRUE` in the
  function call, e.g.
  `difference_smooths(model, smooth = "s(x)", group_means = TRUE`).
  Note: this function still differs from `plot_diff()` in package
  *itsadug*, which essentially computes differences of model
  predictions. The main practical difference is that other effects
  beyond the factor by smooth, including random effects, may be included
  with `plot_diff()`.

  This implements the main wish of
  [\#108](https://github.com/gavinsimpson/gratia/issues/108)
  ([@dinga92](https://github.com/dinga92)) and
  [\#143](https://github.com/gavinsimpson/gratia/issues/143)
  ([@mbolyanatz](https://github.com/mbolyanatz)) despite my
  protestations that this was complicated in some cases (it isn’t; the
  complexity just cancels out.)

- [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  has been totally revised. Now, the user provides the values for the
  variables they want in the slice and any variables in the model that
  are not specified will be held at typical values (i.e. the value of
  the observation that is closest to the median for numeric variables,
  or the modal factor level.)

  Data slices are now produced by passing `name` = `value` pairs for the
  variables and their values that you want to appear in the slice. For
  example

      m <- gam(y ~ s(x1) + x2 + fac)
      data_slice(model, x1 = evenly(x1, n = 100), x2 = mean(x2))

  The `value` in the pair can be an expression that will be looked up
  (evaluated) in the `data` argument or the model frame of the fitted
  model (the default). In the above example, the resulting slice will be
  a data frame of 100 observations, comprising `x1`, which is a vector
  of 100 values spread evenly over the range of `x1`, a constant value
  of the mean of `x2` for the `x2` variable, and a constant factor
  level, the model class of `fac`, for the `fac` variable of the model.

- [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  is a new function for computing partial derivatives of multivariate
  smooths (e.g. `s(x,z)`, `te(x,z)`) with respect to one of the margins
  of the smooth. Multivariate smooths of any dimension are handled, but
  only one of the dimensions is allowed to vary. Partial derivatives are
  estimated using the method of finite differences, with forward,
  backward, and central finite differences available. Requested by
  [@noamross](https://github.com/noamross)
  [\#101](https://github.com/gavinsimpson/gratia/issues/101)

- [`overview()`](https://gavinsimpson.github.io/gratia/reference/overview.md)
  provides a simple overview of model terms for fitted GAMs.

- The new `bs = "sz"` basis that was released with *mgcv* version
  1.18-41 is now supported in
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md),
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md),
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  and this basis has its own unique plotting method.
  [\#202](https://github.com/gavinsimpson/gratia/issues/202)

- [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  now has a method for fitted GAM(M)s which can extract the estimated
  basis from the model and plot it, using the estimated coefficients for
  the smooth to weight the basis.
  [\#137](https://github.com/gavinsimpson/gratia/issues/137)

  There is also a new
  [`draw.basis()`](https://gavinsimpson.github.io/gratia/reference/draw.basis.md)
  method for plotting the results of a call to
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md).
  This method can now also handle bivariate bases.

  [`tidy_basis()`](https://gavinsimpson.github.io/gratia/reference/tidy_basis.md)
  is a lower level function that does the heavy lifting in
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md),
  and is now exported.
  [`tidy_basis()`](https://gavinsimpson.github.io/gratia/reference/tidy_basis.md)
  returns a tidy representation of a basis supplied as an object
  inheriting from class `"mgcv.smooth"`. These objects are returned in
  the `$smooth` component of a fitted GAM(M) model.

- [`lp_matrix()`](https://gavinsimpson.github.io/gratia/reference/lp_matrix.md)
  is a new utility function to quickly return the linear predictor
  matrix for an estimated model. It is a wrapper to
  `predict(..., type = "lpmatrix")`

- [`evenly()`](https://gavinsimpson.github.io/gratia/reference/evenly.md)
  is a synonym for
  [`seq_min_max()`](https://gavinsimpson.github.io/gratia/reference/evenly.md)
  and is preferred going forward. Gains argument `by` to produce
  sequences over a covariate that increment in units of `by`.

- [`ref_level()`](https://gavinsimpson.github.io/gratia/reference/ref_level.md)
  and
  [`level()`](https://gavinsimpson.github.io/gratia/reference/ref_level.md)
  are new utility functions for extracting the reference or a specific
  level of a factor respectively. These will be most useful when
  specifying covariate values to condition on in a data slice.

- [`model_vars()`](https://gavinsimpson.github.io/gratia/reference/model_vars.md)
  is a new, public facing way of returning a vector of variables that
  are used in a model.

- [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  will now use the user-supplied data as points at which to evaluate a
  pair of smooths. Also note that the argument `newdata` has been
  renamed `data`.
  [\#175](https://github.com/gavinsimpson/gratia/issues/175)

- The
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  now uses better labels for plot titles to avoid long labels with even
  modest factor levels.

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now works for factor-smooth interaction (`"fs"`) smooths.

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  methods now allow the angle of tick labels on the x axis of plots to
  be rotated using argument `angle`. Requested by
  [@tamas-ferenci](https://github.com/tamas-ferenci)
  [\#87](https://github.com/gavinsimpson/gratia/issues/87)

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and related functions
  ([`draw.parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/draw.parametric_effects.md),
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md))
  now add the basis to the plot using a caption.
  [\#155](https://github.com/gavinsimpson/gratia/issues/155)

- [`smooth_coefs()`](https://gavinsimpson.github.io/gratia/reference/smooth_coefs.md)
  is a new utility function for extracting the coefficients for a
  particular smooth from a fitted model.
  [`smooth_coef_indices()`](https://gavinsimpson.github.io/gratia/reference/smooth_coef_indices.md)
  is an associated function that returns the indices (positions) in the
  vector of model coefficients (returned by `coef(gam_model)`) of those
  coefficients that pertain to the stated smooth.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  now better handles patchworks of plots where one or more of those
  plots has fixed aspect ratios.
  [\#190](https://github.com/gavinsimpson/gratia/issues/190)

### Bug fixes

- `draw.posterior_smooths` now plots posterior samples with a fixed
  aspect ratio if the smooth is isotropic.
  [\#148](https://github.com/gavinsimpson/gratia/issues/148)

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now ignores random effect smooths (for which derivatives don’t make
  sense anyway).
  [\#168](https://github.com/gavinsimpson/gratia/issues/168)

- `confint.gam(...., method = "simultaneous")` now works with factor by
  smooths where `parm` is passed the full name of a specific smooth
  `s(x)faclevel`.

- The order of plots produced by
  [`gratia::draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  again matches the order in which the smooths entered the model
  formula. Recent changes to the internals of
  [`gratia::draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  when the switch to
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  was undertaken lead to a change in behaviour resulting from the use of
  [`dplyr::group_split()`](https://dplyr.tidyverse.org/reference/group_split.html),
  and it’s coercion internally of a character vector to a factor. This
  factor is now created explicitly, and the levels set to the correct
  order. [\#154](https://github.com/gavinsimpson/gratia/issues/154)

- Setting the `dist` argument to set response or smooth values to `NA`
  if they lay too far from the support of the data in multivariate
  smooths, this would lead an incorrect scale for the response guide.
  This is now fixed.
  [\#193](https://github.com/gavinsimpson/gratia/issues/193)

- Argument `fun` to
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  was not being applied to any parametric terms. Reported by
  [@grasshoppermouse](https://github.com/grasshoppermouse)
  [\#195](https://github.com/gavinsimpson/gratia/issues/195)

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  was adding the uncertainty for all linear predictors to smooths when
  `overall_uncertainty = TRUE` was used. Now
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  only includes the uncertainty for those linear predictors in which a
  smooth takes part.
  [\#158](https://github.com/gavinsimpson/gratia/issues/158)

- [`partial_derivatives()`](https://gavinsimpson.github.io/gratia/reference/partial_derivatives.md)
  works when provided with a single data point at which to evaluate the
  derivative. [\#199](https://github.com/gavinsimpson/gratia/issues/199)

- [`transform_fun.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/transform_fun.md)
  was addressing the wrong variable names when trying to transform the
  confidence interval.
  [\#201](https://github.com/gavinsimpson/gratia/issues/201)

- [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  doesn’t fail with an error when used with a model that contains an
  offset term.
  [\#198](https://github.com/gavinsimpson/gratia/issues/198)

- [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  no longer uses
  [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md),
  which is soft deprecated.
  [\#167](https://github.com/gavinsimpson/gratia/issues/167)

- [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  and
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md)
  could compute the wrong deviance residuals used to generate the
  theoretical quantiles for some of the more exotic families
  (distributions) available in *mgcv*. This also affected
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  but only for the QQ plot; the residuals shown in the other plots and
  the deviance residuals shown on the y-axis of the QQ plot were
  correct. Only the generation of the reference intervals/quantiles was
  affected.

## gratia 0.7.3

CRAN release: 2022-05-09

### User visible changes

- Plots of smooths now use “Partial effect” for the y-axis label in
  place of “Effect”, to better indicate what is displayed.

### New features

- [`confint.fderiv()`](https://gavinsimpson.github.io/gratia/reference/confint.fderiv.md)
  and
  [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  now return their results as a tibble instead of a common-or-garden
  data frame. The latter mostly already did this.

- Examples for
  [`confint.fderiv()`](https://gavinsimpson.github.io/gratia/reference/confint.fderiv.md)
  and
  [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  were reworked, in part to remove some inconsistent output in the
  examples when run on M1 macs.

### Bug fixes

- [`compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/compare_smooths.md)
  failed when passed non-standard model “names” like
  `compare_smooths(m_gam, m_gamm$gam)` or
  `compare_smooths(l[[1]], l[[2]])` even if the evaluated objects were
  valid GAM(M) models. Reported by Andrew Irwin
  [\#150](https://github.com/gavinsimpson/gratia/issues/150)

## gratia 0.7.2

CRAN release: 2022-03-17

### New features

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  can now handle splines on the sphere (`s(lat, long, bs = "sos")`) with
  special plotting methods using
  [`ggplot2::coord_map()`](https://ggplot2.tidyverse.org/reference/coord_map.html)
  to handle the projection to spherical coordinates. An orthographic
  projection is used by default, with an essentially arbitrary (and
  northern hemisphere-centric) default for the orientation of the view.

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  insures that `data` (and hence the returned object) is a tibble rather
  than a common or garden data frame.

### Bug fixes

- `draw.posterior_smooths()` was redundantly plotting duplicate data in
  the rug plot. Now only the unique set of covariate values are used for
  drawing the rug.

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  was not passing the `scale` argument in the bivariate example setting
  (`"eg2"`).

- [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  methods for [`gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) and
  [`gamm4::gamm4()`](https://rdrr.io/pkg/gamm4/man/gamm4.html) fits were
  not passing arguments on to
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md).

- [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  would produce a subtitle with data for a continuous by smooth as if it
  were a factor by smooth. Now the subtitle only contains the name of
  the continuous by variable.

## gratia 0.7.1

Due to an issue with the size of the package source tarball, which
wasn’t discovered until after submission to CRAN, 0.7.1 was never
released.

### New features

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md):
  {gratia} can now handle smooths of 3 or 4 covariates when plotting.
  For smooths of 3 covariates, the third covariate is handled with
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  and a set (default `n` = 16) of small multiples is drawn, each a 2d
  surface evaluated at the specified value of the third covariate. For
  smooths of 4 covariates,
  [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html)
  is used to draw the small multiples, with the default producing 4 rows
  by 4 columns of plots at the specific values of the third and fourth
  covariates. The number of small multiples produced is controlled by
  new arguments `n_3d` (default = `n_3d = 16`) and `n_4d` (default
  `n_4d = 4`, yielding `n_4d * n_4d` = 16 facets) respectively.

  This only affects plotting;
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  has been able to handle smooths of any number of covariates for a
  while.

  When handling higher-dimensional smooths, actually drawing the plots
  on the default device can be slow, especially with the default value
  of `n = 100` (which for 3D or 4D smooths would result in 160,000 data
  points being plotted). As such it is recommended that you reduce `n`
  to a smaller value: `n = 50` is a reasonable compromise of resolution
  and speed.

- [`model_concurvity()`](https://gavinsimpson.github.io/gratia/reference/model_concurvity.md)
  returns concurvity measures from
  [`mgcv::concurvity()`](https://rdrr.io/pkg/mgcv/man/concurvity.html)
  for estimated GAMs in a tidy format. The synonym
  [`concrvity()`](https://gavinsimpson.github.io/gratia/reference/model_concurvity.md)
  is also provided. A
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method is provided which produces a bar plot or a heatmap of the
  concurvity values depending on whether the overall concurvity of each
  smooth or the pairwise concurvity of each smooth in the model is
  requested.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  gains argument `resid_col = "steelblue3"` that allows the colour of
  the partial residuals (if plotted) to be changed.

### Bug fixes

- [`model_edf()`](https://gavinsimpson.github.io/gratia/reference/edf.md)
  was not using the `type` argument. As a result it only ever returned
  the default EDF type.

- [`add_constant()`](https://gavinsimpson.github.io/gratia/reference/add_constant.md)
  methods weren’t applying the constant to all the required variables.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md),
  [`draw.parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/draw.parametric_effects.md)
  now actually work for a model with only parametric effects.
  [\#142](https://github.com/gavinsimpson/gratia/issues/142) Reported by
  [@Nelson-Gon](https://github.com/Nelson-Gon)

- [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md)
  would fail for a model with only parametric terms because
  [`predict.gam()`](https://rdrr.io/pkg/mgcv/man/predict.gam.html)
  returns empty arrays when passed `exclude = character(0)`.

## gratia 0.7.0

CRAN release: 2022-02-07

### Major changes

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  now uses
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  internally and consequently uses its
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method and underlying plotting code. This has simplified the code
  compared to
  [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md)
  and its methods, which will allow for future development and addition
  of features more easily than if
  [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md)
  had been retained.

  Similarly, `evaluate_parametric_terms()` is now deprecated in favour
  of
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md),
  which is also used internally by
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  if parametric terms are present in the model (and
  `parametric = TRUE`).

  While a lot of code has been reused so differences between plots as a
  result of this change should be minimal, some corner cases may have
  been missed. File an Issue if you notice something that has changed
  that you think shouldn’t.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  now plots 2D isotropic smooths (TPRS and Duchon splines) with
  equally-scaled x and y coordinates using `coord_equal(ratio = 1)`.
  Alignment of these plots will be a little different now when plotting
  models with multiple smooths. See Issue
  [\#81](https://github.com/gavinsimpson/gratia/issues/81).

#### Deprecated functions

From version 0.7.0, the following functions are considered deprecated
and their use is discouraged:

- [`fderiv()`](https://gavinsimpson.github.io/gratia/reference/fderiv.md)
  is *soft*-deprecated in favour of
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md),
- [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md)
  is *soft*-deprecated in favour of
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md),
- [`evaluate_parametric_term()`](https://gavinsimpson.github.io/gratia/reference/evaluate_parametric_term.md)
  is *soft*-deprecated in favour of
  [`parametric_effects()`](https://gavinsimpson.github.io/gratia/reference/parametric_effects.md).

The first call to one of these functions will generate a warning,
pointing to the newer, alternative, function. It is safe to ignore these
warnings, but these deprecated functions will no longer receive updates
and are thus at risk of being removed from the package at some future
date. The newer alternatives can handle more types of models and
smooths, especially so in the case of
[`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md).

### New features

- [`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md)
  provides a tidy wrapper around
  [`predict.gam()`](https://rdrr.io/pkg/mgcv/man/predict.gam.html) for
  generating fitted values from the model. New covariate values can be
  provided via argument `data`. A credible interval on the fitted values
  is returned, and values can be on the link (linear predictor) or
  response scale.

  Note that this function returns expected values of the response.
  Hence, “fitted values” is used instead of “predictions” in the case of
  new covariate values to differentiate these values from the case of
  generating new response values from a fitted model.

- [`rootogram()`](https://gavinsimpson.github.io/gratia/reference/rootogram.md)
  and its
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method produce rootograms as diagnostic plots for fitted models.
  Currently only for models fitted with
  [`poisson()`](https://rdrr.io/r/stats/family.html),
  [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html),
  [`negbin()`](https://rdrr.io/pkg/mgcv/man/negbin.html),
  [`gaussian()`](https://rdrr.io/r/stats/family.html) families.

- New helper functions
  [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md),
  [`factor_combos()`](https://gavinsimpson.github.io/gratia/reference/factor_combos.md)
  and
  [`data_combos()`](https://gavinsimpson.github.io/gratia/reference/data_combos.md)
  for quickly creating data sets for producing predictions from fitted
  models where some covariates are fixed at come typical or
  representative values.

  [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md)
  is a new helper function to return typical values for the covariates
  of a fitted model. It returns the value of the observation closest to
  the median for numerical covariates or the modal level of a factor
  while preserving the levels of that factor.
  [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md)
  is useful in preparing data slices or scenarios for which fitted
  values from the estimated model are required.

  [`factor_combos()`](https://gavinsimpson.github.io/gratia/reference/factor_combos.md)
  extracts and returns the combinations of levels of factors found in
  data used to fit a model. Unlike
  [`typical_values()`](https://gavinsimpson.github.io/gratia/reference/typical_values.md),
  [`factor_combos()`](https://gavinsimpson.github.io/gratia/reference/factor_combos.md)
  returns all the combinations of factor levels observed in the data,
  not just the modal level. Optionally, all combinations of factor
  levels can be returned, not just those in the observed data.

  [`data_combos()`](https://gavinsimpson.github.io/gratia/reference/data_combos.md)
  combines returns the factor data from
  [`factor_combos()`](https://gavinsimpson.github.io/gratia/reference/factor_combos.md)
  plus the typical values of numerical covariates. This is useful if you
  want to generate predictions from the model for each combination of
  factor terms while holding any continuous covariates at their median
  values.

- [`nb_theta()`](https://gavinsimpson.github.io/gratia/reference/nb_theta.md)
  is a new extractor function that returns the theta parameter of a
  fitted negative binomial GAM (families
  [`nb()`](https://rdrr.io/pkg/mgcv/man/negbin.html) or
  [`negbin()`](https://rdrr.io/pkg/mgcv/man/negbin.html)). Additionally,
  [`theta()`](https://gavinsimpson.github.io/gratia/reference/theta.md)
  and
  [`has_theta()`](https://gavinsimpson.github.io/gratia/reference/has_theta.md)
  provide additional functionality.
  [`theta()`](https://gavinsimpson.github.io/gratia/reference/theta.md)
  is an experimental function for extracting any additional parameters
  from the model or family.
  [`has_theta()`](https://gavinsimpson.github.io/gratia/reference/has_theta.md)
  is useful for checking if any additional parameters are available from
  the family or model.

- [`edf()`](https://gavinsimpson.github.io/gratia/reference/edf.md)
  extracts the effective degrees of freedom (EDF) of a fitted model or a
  specific smooth in the model. Various forms for the EDF can be
  extracted.

- [`model_edf()`](https://gavinsimpson.github.io/gratia/reference/edf.md)
  returns the EDF of the overall model. If supplied with multiple
  models, the EDFs of each model are returned for comparison.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  can now show a “rug” plot on a bivariate smooth by drawing small
  points with high transparency over the smooth surface at the data
  coordinates.

  In addition, the rugs on plots of factor by smooths now show the
  locations of covariate values for the specific level of the factor and
  not over all levels. This better reflects what data were used to
  estimate the smooth, even though the basis for each smooth was set up
  using all of the covariate locations.

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`draw.smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/draw.smooth_estimates.md)
  now allow some aspects of the plot to be changed: the fill (but not
  colour) and alpha attributes of the credible interval, and the line
  colour for the smooth can now be specified using arguments `ci_col`,
  `ci_alpha`, and `smooth_col` respectively.

- Partial residuals can now be plotted on factor by smooths. To allow
  this, the partial residuals are filtered so that only residuals
  associated with a particular level’s smooth are drawn on the plot of
  the smooth.

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  uses
  [`check_user_select_smooths()`](https://gavinsimpson.github.io/gratia/reference/check_user_select_smooths.md)
  to handle user-specified selection of smooth terms. As such it is more
  flexible than previously, and allows for easier selection of smooths
  to evaluate.

- [`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html) is now
  imported (and re-exported) from the *nlme* package, with methods for
  models fitted with [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html)
  and [`gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html), to extract
  fixed effects estimates from fitted models.
  [`fixed_effects()`](https://gavinsimpson.github.io/gratia/reference/fixed_effects.gam.md)
  is an alias for
  [`fixef()`](https://rdrr.io/pkg/nlme/man/fixed.effects.html).

- The
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  can now handle 2D smooths. Additionally, the number of posterior draws
  to plot can now be specified when plotting using new argument
  `n_samples`, which will result in `n_samples` draws being selected at
  random from the set of draws for plotting. New argument `seed` allows
  the selection of draws to be repeatable.

### Bug fixes

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  was not filtering user-supplied data for the by level of the specific
  smooth when used with by factor smooths. This would result in the
  smooth being evaluated at all rows of the user-supplied data, and
  therefore would result in `nrow(user_data) * nlevels(by_variable)`
  rows in the returned object instead of `nrow(user_data)` rows.

- The
  [`add_confint()`](https://gavinsimpson.github.io/gratia/reference/add_confint.md)
  method for
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  had the upper and lower intervals reversed.
  [\#107](https://github.com/gavinsimpson/gratia/issues/107) Reported by
  [@Aariq](https://github.com/Aariq)

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  were both ignoring the `dist` argument that allows covariate values
  that lie too far from the support of the data to be excluded when
  returning estimated values from the smooth and plotting it.
  [\#111](https://github.com/gavinsimpson/gratia/issues/111) Reported by
  [@Aariq](https://github.com/Aariq)

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  with a factor by GAM would return samples for the first factor level
  only. Reported by [@rroyaute](https://github.com/rroyaute) in
  discussion of
  [\#121](https://github.com/gavinsimpson/gratia/issues/121)

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  would fail if the model contained random effect “smooths”. These are
  now ignored with a message when running
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md).
  Reported by [@isabellaghement](https://github.com/isabellaghement) in
  [\#121](https://github.com/gavinsimpson/gratia/issues/121)

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  were failing on models fitted with `family = scat()`. Reported by
  [@Aariq](https://github.com/Aariq)
  [\#130](https://github.com/gavinsimpson/gratia/issues/130)

## gratia 0.6.0

CRAN release: 2021-04-18

### Major changes

- The {cowplot} package has been replaced by the {patchwork} package for
  producing multi-panel figures in
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md).
  This shouldn’t affect any code that used {gratia} only, but if you
  passed additional arguments to
  [`cowplot::plot_grid()`](https://wilkelab.org/cowplot/reference/plot_grid.html)
  or used the `align` or `axis` arguments of
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  and
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md),
  you’ll need to adapt code accordingly.

  Typically, you can simply delete the `align` or `axis` arguments and
  {patchwork} will just work and align plots nicely. Any arguments
  passed via `...` to
  [`cowplot::plot_grid()`](https://wilkelab.org/cowplot/reference/plot_grid.html)
  will just be ignored by
  [`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html)
  unless those passed arguments match any of the arguments of
  [`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html).

### New features

- The {patchwork} package is now used for multi-panel figures. As such,
  {gratia} no longer Imports from the {cowplot} package.

- Worm plot diagnostic plots are available via new function
  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md).
  Worm plots are detrended Q-Q plots, where deviation from the Q-Q
  reference line are emphasized as deviations around the line occupy the
  full height of the plot.

  [`worm_plot()`](https://gavinsimpson.github.io/gratia/reference/worm_plot.md)
  methods are available for models of classes `"gam"`, `"glm"`, and
  `"lm"`. ([\#62](https://github.com/gavinsimpson/gratia/issues/62))

- Smooths can now be compared across models using
  [`compare_smooths()`](https://gavinsimpson.github.io/gratia/reference/compare_smooths.md),
  and comparisons visualised with the associated
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method. ([\#85](https://github.com/gavinsimpson/gratia/issues/85)
  [@dill](https://github.com/dill))

  This feature is a bit experimental; the returned object uses nested
  lists and may change in the future if users find this confusing.

- The reference line in
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  with `method = "normal"` was previously drawn as a line with intercept
  0 and slope 1, to match the other methods. This was inconsistent with
  [`stats::qqplot()`](https://rdrr.io/r/stats/qqnorm.html) which drew
  the line through the 1st and 3rd quartiles.
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  with `method = "normal"` now uses this robust reference line.
  Reference lines for the other methods remain drawn with slope 1 and
  intercept 0.

- [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  with `method = "normal"` now draws a point-wise reference band using
  the standard error of the order statistic.

- The
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for
  [`penalty()`](https://gavinsimpson.github.io/gratia/reference/penalty.md)
  now plots the penalty matrix heatmaps in a more-logical orientation,
  to match how the matrices might be written down or printed to the R
  console.

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  now work for models fitted with the
  [`gumbls()`](https://rdrr.io/pkg/mgcv/man/gumbls.html) and
  [`shash()`](https://rdrr.io/pkg/mgcv/man/shash.html) families.
  ([\#84](https://github.com/gavinsimpson/gratia/issues/84))

- [`extract_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  is a lower level utility function related to
  [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  and is now exported.

### User visible changes

- The default method name for generating reference quantiles in
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md)
  was changed from `"direct"` to `"uniform"`, to avoid confusion with
  the [`mgcv::qq.gam()`](https://rdrr.io/pkg/mgcv/man/qq.gam.html) help
  page description of the methods. Accordingly using `method = "direct"`
  is deprecated and a message to this effect is displayed if used.

- The way smooths/terms are selected in
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  has been switched to use the same mechanism as
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)’s
  `select` argument. To get a partial match to `term`, you now need to
  also specify `partial_match = TRUE` in the call to
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md).

### Bug fixes

- [`transform_fun()`](https://gavinsimpson.github.io/gratia/reference/transform_fun.md)
  had a copy paste bug in the definition of the then generic.
  ([\#96](https://github.com/gavinsimpson/gratia/issues/96)
  [@Aariq](https://github.com/Aariq))

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  with user-supplied `newdata` would fail for factor by smooths with
  `interval = "simultaneous"` and would introduce rows with derivative
  == 0 with `interval = "confidence"` because it didn’t subset the rows
  of `newdata` for the specific level of the by factor when computing
  derivatives.
  ([\#102](https://github.com/gavinsimpson/gratia/issues/102)
  [@sambweber](https://github.com/sambweber))

- [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md)
  can now handle random effect smooths defined using an ordered factor.
  ([\#99](https://github.com/gavinsimpson/gratia/issues/99)
  [@StefanoMezzini](https://github.com/StefanoMezzini))

## gratia 0.5.1

CRAN release: 2021-01-23

### New features

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  can now handle

  - bivariate and multivariate thinplate regression spline smooths,
    e.g.  `s(x, z, a)`,
  - tensor product smooths
    ([`te()`](https://rdrr.io/pkg/mgcv/man/te.html),
    [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html), &
    [`ti()`](https://rdrr.io/pkg/mgcv/man/te.html)), e.g. `te(x, z, a)`
  - factor smooth interactions, e.g. `s(x, f, bs = "fs")`
  - random effect smooths, e.g. `s(f, bs = "re")`

- [`penalty()`](https://gavinsimpson.github.io/gratia/reference/penalty.md)
  provides a tidy representation of the penalty matrices of smooths. The
  tidy representation is most suitable for plotting with
  [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html).

  A [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method is provided, which represents the penalty matrix as a heatmap.

### User visible changes

- The `newdata` argument to
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  has been changed to `data` as was originally intended.

## gratia 0.5.0

CRAN release: 2021-01-10

### New features

- Partial residuals for models can be computed with
  [`partial_residuals()`](https://gavinsimpson.github.io/gratia/reference/partial_residuals.md).
  The partial residuals are the weighted residuals of the model added to
  the contribution of each smooth term (as returned by
  `predict(model, type = "terms")`.

  Wish of [\#76](https://github.com/gavinsimpson/gratia/issues/76)
  ([@noamross](https://github.com/noamross))

  Also, new function
  [`add_partial_residuals()`](https://gavinsimpson.github.io/gratia/reference/add_partial_residuals.md)
  can be used to add the partial residuals to data frames.

- Users can now control to some extent what colour or fill scales are
  used when plotting smooths in those
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  methods that use them. This is most useful to change the fill scale
  when plotting 2D smooths, or to change the discrete colour scale used
  when plotting random factor smooths (`bs = "fs"`).

  The user can pass scales via arguments `discrete_colour` and
  `continuous_fill`.

- The effects of certain smooths can be excluded from data simulated
  from a model using
  [`simulate.gam()`](https://gavinsimpson.github.io/gratia/reference/simulate.md)
  and
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md)
  by passing `exclude` or `terms` on to
  [`predict.gam()`](https://rdrr.io/pkg/mgcv/man/predict.gam.html). This
  allows for excluding random effects, for example, from model predicted
  values that are then used to simulate new data from the conditional
  distribution. See the example in
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md).

  Wish of [\#74](https://github.com/gavinsimpson/gratia/issues/74)
  ([@hgoldspiel](https://github.com/hgoldspiel))

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  and related functions gain arguments `constant` and `fun` to allow for
  user-defined constants and transformations of smooth estimates and
  confidence intervals to be applied.

  Part of wish of Wish of
  [\#79](https://github.com/gavinsimpson/gratia/issues/79).

- [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  now works for 2D smooths also.

- [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  is an early version of code to replace (or more likely supersede)
  [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md).
  [`smooth_estimates()`](https://gavinsimpson.github.io/gratia/reference/smooth_estimates.md)
  can currently only handle 1D smooths of the standard types.

### User visible changes

- The meaning of `parm` in `confint.gam` has changed. This argument now
  requires a smooth label to match a smooth. A vector of labels can be
  provided, but partial matching against a smooth label only works with
  a single `parm` value.

  The default behaviour remains unchanged however; if `parm` is `NULL`
  then all smooths are evaluated and returned with confidence intervals.

- `data_class()` is no longer exported; it was only ever intended to be
  an internal function.

### Bug Fixes

- [`confint.gam()`](https://gavinsimpson.github.io/gratia/reference/confint.gam.md)
  was failing on a tensor product smooth due to matching issues.
  Reported by [@tamas-ferenci](https://github.com/tamas-ferenci)
  [\#88](https://github.com/gavinsimpson/gratia/issues/88)

  This also fixes
  [\#80](https://github.com/gavinsimpson/gratia/issues/80)

  1.  which was a related issue with selecting a specific smooth.

- The **vdiffr** package is now used conditionally in package tests.
  Reported by Brian Ripley
  [\#93](https://github.com/gavinsimpson/gratia/issues/93)

## gratia 0.4.1

CRAN release: 2020-05-30

### User visible changes

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  with `scales = "fixed"` now applies to all terms that can be plotted,
  including 2d smooths.

  Reported by [@StefanoMezzini](https://github.com/StefanoMezzini)
  [\#73](https://github.com/gavinsimpson/gratia/issues/73)

### Bug fixes

- [`dplyr::combine()`](https://dplyr.tidyverse.org/reference/defunct.html)
  was deprecated. Switch to
  [`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html).

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  with `scales = "fixed"` wasn’t using fixed scales where 2d smooths
  were in the model.

  Reported by [@StefanoMezzini](https://github.com/StefanoMezzini)
  [\#73](https://github.com/gavinsimpson/gratia/issues/73)

## gratia 0.4.0

### New features

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  can include partial residuals when drawing univariate smooths. Use
  `residuals = TRUE` to add partial residuals to each univariate smooth
  that is drawn. This feature is not available for smooths of more than
  one variable, by smooths, or factor-smooth interactions (`bs = "fs"`).

- The coverage of credible and confidence intervals drawn by
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  can be specified via argument `ci_level`. The default is arbitrarily
  `0.95` for no other reason than (rough) compatibility with
  [`plot.gam()`](https://rdrr.io/pkg/mgcv/man/plot.gam.html).

  This change has had the effect of making the intervals slightly
  narrower than in previous versions of *gratia*; intervals were drawn
  at ± 2 × the standard error. The default intervals are now drawn at ±
  ~1.96 × the standard error.

- New function
  [`difference_smooths()`](https://gavinsimpson.github.io/gratia/reference/difference_smooths.md)
  for computing differences between factor smooth interactions. Methods
  available for [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html),
  [`gamm()`](https://rdrr.io/pkg/mgcv/man/gamm.html) and
  [`gamm4::gamm4()`](https://rdrr.io/pkg/gamm4/man/gamm4.html). Also has
  a [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method, which can handle differences of 1D and 2D smooths currently
  (handling 3D and 4D smooths is planned).

- New functions
  [`add_fitted()`](https://gavinsimpson.github.io/gratia/reference/add_fitted.md)
  and
  [`add_residuals()`](https://gavinsimpson.github.io/gratia/reference/add_residuals.md)
  to add fitted values (expectations) and model residuals to an existing
  data frame. Currently methods available for objects fitted by
  [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) and
  [`bam()`](https://rdrr.io/pkg/mgcv/man/bam.html).

- [`data_sim()`](https://gavinsimpson.github.io/gratia/reference/data_sim.md)
  is a tidy reimplementation of
  [`mgcv::gamSim()`](https://rdrr.io/pkg/mgcv/man/gamSim.html) with the
  added ability to use sampling distributions other than the Gaussian
  for all models implemented. Currently Gaussian, Poisson, and Bernoulli
  sampling distributions are available.

- [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  can handle continuous by variable smooths such as in varying
  coefficient models.

- [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  now work for all families available in *mgcv*, including the location,
  scale, shape families, and the more specialised families described in
  [`?mgcv::family.mgcv`](https://rdrr.io/pkg/mgcv/man/family.mgcv.html).

- [`evaluate_smooth()`](https://gavinsimpson.github.io/gratia/reference/evaluate_smooth.md),
  [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md),
  [`family()`](https://rdrr.io/r/stats/family.html),
  [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md),
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  methods for models fitted using
  [`gamm4()`](https://rdrr.io/pkg/gamm4/man/gamm4.html) from the
  **gamm4** package.

- [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  can generate data for a 1-d slice (a single variable varying).

- The colour of the points, reference lines, and simulation band in
  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  can now be specified via arguments

  - `point_col`,
  - `point_alpha`,
  - `ci_col`
  - `ci_alpha`
  - `line_col`

  These are passed on to
  [`qq_plot()`](https://gavinsimpson.github.io/gratia/reference/qq_plot.md),
  [`observed_fitted_plot()`](https://gavinsimpson.github.io/gratia/reference/observed_fitted_plot.md),
  [`residuals_linpred_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_linpred_plot.md),
  and
  [`residuals_hist_plot()`](https://gavinsimpson.github.io/gratia/reference/residuals_hist_plot.md),
  which also now take the new arguments were applicable.

- Added utility functions
  [`is_factor_term()`](https://gavinsimpson.github.io/gratia/reference/is_factor_term.md)
  and
  [`term_variables()`](https://gavinsimpson.github.io/gratia/reference/term_variables.md)
  for working with models.
  [`is_factor_term()`](https://gavinsimpson.github.io/gratia/reference/is_factor_term.md)
  identifies is the named term is a factor using information from the
  [`terms()`](https://rdrr.io/r/stats/terms.html) object of the fitted
  model.
  [`term_variables()`](https://gavinsimpson.github.io/gratia/reference/term_variables.md)
  returns a character vector of variable names that are involved in a
  model term. These are strictly for working with parametric terms in
  models.

- [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  now works for models fitted by
  [`glm()`](https://rdrr.io/r/stats/glm.html) and
  [`lm()`](https://rdrr.io/r/stats/lm.html), as do the underlying
  functions it calls, especially `qq_plot`.

  [`appraise()`](https://gavinsimpson.github.io/gratia/reference/appraise.md)
  also works for models fitted with family
  [`gaulss()`](https://rdrr.io/pkg/mgcv/man/gaulss.html). Further
  location scale models and models fitted with extended family functions
  will be supported in upcoming releases.

### User visible changes

- [`datagen()`](https://gavinsimpson.github.io/gratia/reference/datagen.md)
  is now an *internal* function and is no longer exported. Use
  [`data_slice()`](https://gavinsimpson.github.io/gratia/reference/data_slice.md)
  instead.

- [`evaluate_parametric_term()`](https://gavinsimpson.github.io/gratia/reference/evaluate_parametric_term.md)
  is now much stricter and can only evaluate main effect terms,
  i.e. those whose order, as stored in the `terms` object of the model
  is `1`.

### Bug fixes

- The
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for
  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  was not getting the x-axis label for factor by smooths correctly, and
  instead was using `NA` for the second and subsequent levels of the
  factor.

- The
  [`datagen()`](https://gavinsimpson.github.io/gratia/reference/datagen.md)
  method for class `"gam"` couldn’t possibly have worked for anything
  but the simplest models and would fail even with simple factor by
  smooths. These issues have been fixed, but the behaviour of
  [`datagen()`](https://gavinsimpson.github.io/gratia/reference/datagen.md)
  has changed, and the function is now not intended for use by users.

- Fixed an issue where in models terms of the form `factor1:factor2`
  were incorrectly identified as being numeric parametric terms.
  [\#68](https://github.com/gavinsimpson/gratia/issues/68)

## gratia 0.3.1

CRAN release: 2020-03-29

### New features

- New functions
  [`link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  and
  [`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
  to access the link function and its inverse from fitted models and
  family functions.

  Methods for classes: `"glm"`, `"gam"`, `"bam"`, `"gamm"` currently.
  [\#58](https://github.com/gavinsimpson/gratia/issues/58)

- Adds explicit [`family()`](https://rdrr.io/r/stats/family.html)
  methods for objects of classes `"gam"`, `"bam"`, and `"gamm"`.

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now handles non-numeric when creating shifted data for finite
  differences. Fixes a problem with `stringsAsFactors = FALSE` default
  in R-devel. [\#64](https://github.com/gavinsimpson/gratia/issues/64)

### Bug fixes

- Updated *gratia* to work with *tibble* versions \>= 3.0

## gratia 0.3.0

CRAN release: 2020-01-19

### New features

- *gratia* now uses the *mvnfast* package for random draws from a
  multivariate normal distribution
  ([`mvnfast::rmvn()`](https://rdrr.io/pkg/mvnfast/man/rmvn.html)).
  Contributed by Henrik Singmann

  2.  [\#28](https://github.com/gavinsimpson/gratia/issues/28)

- New function
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  for generating tidy representations of basis expansions from an
  *mgcv*-like definition of a smooth,
  e.g. [`s()`](https://rdrr.io/pkg/mgcv/man/s.html),
  [`te()`](https://rdrr.io/pkg/mgcv/man/te.html),
  [`ti()`](https://rdrr.io/pkg/mgcv/man/te.html), or
  [`t2()`](https://rdrr.io/pkg/mgcv/man/t2.html). The basic smooth types
  also have a simple
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for plotting the basis.
  [`basis()`](https://gavinsimpson.github.io/gratia/reference/basis.md)
  is a simple wrapper around
  [`mgcv::smoothCon()`](https://rdrr.io/pkg/mgcv/man/smoothCon.html)
  with some post processing of the basis model matrix into a tidy
  format. [\#42](https://github.com/gavinsimpson/gratia/issues/42)

- New function
  [`smooth_samples()`](https://gavinsimpson.github.io/gratia/reference/smooth_samples.md)
  to draw samples of entire smooth functions from their posterior
  distribution. Also has a
  [`draw()`](https://gavinsimpson.github.io/gratia/reference/draw.md)
  method for plotting the posterior samples.

### Bug fixes

- [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  would produce empty plots between the panels for the parametric terms
  if there were 2 or more parametric terms in a model. Reported by
  [@sklayn](https://github.com/sklayn)
  [\#39](https://github.com/gavinsimpson/gratia/issues/39).

- [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  now works with factor by smooths, including ordered factor by smooths.
  The function also now works correctly for complex models with multiple
  covariates/smooths.
  [\#47](https://github.com/gavinsimpson/gratia/issues/47)

  [`derivatives()`](https://gavinsimpson.github.io/gratia/reference/derivatives.md)
  also now handles `'fs'` smooths. Reported by
  [@tomand-uio](https://github.com/tomand-uio)
  [\#57](https://github.com/gavinsimpson/gratia/issues/57).

- [`evaluate_parametric_term()`](https://gavinsimpson.github.io/gratia/reference/evaluate_parametric_term.md)
  and hence
  [`draw.gam()`](https://gavinsimpson.github.io/gratia/reference/draw.gam.md)
  would fail on a [`ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html)
  model because i) *gratia* didn’t handle parametric terms in models
  with multiple linear predictors correctly, and ii) *gratia* didn’t
  convert to the naming convention of *mgcv* for terms in higher linear
  predictors. Reported by [@pboesu](https://github.com/pboesu)
  [\#45](https://github.com/gavinsimpson/gratia/issues/45)
