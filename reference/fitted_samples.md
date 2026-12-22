# Draw fitted values from the posterior distribution

Distribution parameters or expected responses drawn from the posterior
distribution of a fitted model.

## Usage

``` r
# S3 method for class 'gamm4'
fitted_samples(model, ...)

fitted_samples(model, ...)

# S3 method for class 'gam'
fitted_samples(
  model,
  ...,
  data = NULL,
  n_draws = NULL,
  chains = NULL,
  seed = NULL,
  method = c("gaussian", "mh", "inla", "user"),
  n_cores = 1L,
  n_threads = 1L,
  burnin = 1000,
  thin = 1L,
  t_df = 40,
  rw_scale = 0.25,
  frequentist = FALSE,
  unconditional = FALSE,
  draws = NULL,
  diagnostics = FALSE,
  mh_backend = c("mgcv", "gratia", "family"),
  mvn_method = c("mvnfast", "mgcv"),
  block_size = 10000L,
  dense_limit = 5e+06,
  scale = c("response", "linear_predictor"),
  family_index = NULL,
  quantity = c("parameters", "expectation"),
  marginalise = NULL,
  integration = c("quadrature", "monte_carlo"),
  n_quad = 40L,
  n_integrate = 5000L,
  group = NULL,
  category = NULL,
  totals = NULL
)

# S3 method for class 'scam'
fitted_samples(
  model,
  ...,
  data = NULL,
  n_draws = NULL,
  chains = NULL,
  seed = NULL,
  method = c("gaussian", "mh", "inla", "user"),
  n_cores = 1L,
  n_threads = 1L,
  burnin = 1000,
  thin = 1L,
  t_df = 40,
  rw_scale = 0.25,
  frequentist = FALSE,
  unconditional = FALSE,
  draws = NULL,
  diagnostics = FALSE,
  mh_backend = c("mgcv", "gratia", "family"),
  mvn_method = c("mvnfast", "mgcv"),
  block_size = 10000L,
  dense_limit = 5e+06,
  scale = c("response", "linear_predictor"),
  quantity = c("parameters", "expectation")
)
```

## Arguments

- model:

  a fitted model of the supported types; see
  [diagnostic_support](https://gavinsimpson.github.io/gratia/reference/diagnostic_support.md).

- ...:

  arguments passed to other methods. For `fitted_samples()`, these are
  passed on to
  [`mgcv::predict.gam()`](https://rdrr.io/pkg/mgcv/man/predict.gam.html).
  For
  [`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md)
  these are passed on to `fitted_samples()`. For
  [`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md)
  these are passed on to the relevant
  [`stats::simulate()`](https://rdrr.io/r/stats/simulate.html) method.

- data:

  data frame; new observations at which the posterior draws from the
  model should be evaluated. If not supplied, the data used to fit the
  model will be used for `data`, if available in `model`.

- n_draws:

  positive integer; total retained draws across all chains. Required
  when generating draws. With `method = "user"`, the supplied matrix
  determines the count; an explicit count must agree with its rows.

- chains:

  positive integer or `NULL`; number of chains. `NULL` uses one chain,
  or the chain mapping in supplied draws. `n_draws` must be divisible by
  `chains`. Burn-in is applied separately to each MH chain.

- seed:

  numeric or `NULL`; seed for the complete sampling operation. An
  explicit seed restores the caller's random-number state on exit.
  Without a seed, sampling advances the caller's random-number stream.

- method:

  character; which method should be used to draw samples from the
  posterior distribution. `"gaussian"` uses a Gaussian (Laplace)
  approximation to the posterior. `"mh"` uses a Metropolis Hastings
  sampler that alternates t proposals with proposals based on a shrunken
  version of the posterior covariance matrix. `"inla"` uses a variant of
  Integrated Nested Laplace Approximation due to Wood (2019), (currently
  not implemented). `"user"` allows for user-supplied posterior draws as
  a coefficient matrix.

- n_cores:

  positive integer; maximum concurrent MH chains using mirai, capped at
  `chains`. Existing workers are reused; otherwise temporary workers are
  created and cleaned up. Only used by `method = "mh"`.

- n_threads:

  positive integer; threads within Gaussian sampling using mvnfast.
  Defaults to one. This is separate from concurrent MH chains.

- burnin:

  numeric; number of samples to discard as the burnin draws. Only used
  with `method = "mh"`.

- thin:

  positive integer; retain every `thin` iterations after burn-in.

- t_df:

  numeric; degrees of freedom for t distribution proposals. Only used
  with `method = "mh"`.

- rw_scale:

  numeric; Factor by which to scale posterior covariance matrix when
  generating random walk proposals. Negative or non finite to skip the
  random walk step. Only used with `method = "mh"`.

- frequentist:

  logical; `TRUE` to use the frequentist covariance matrix of the
  parameter estimators, `FALSE` to use the Bayesian posterior covariance
  matrix of the parameters.

- unconditional:

  logical; if `TRUE` (and `frequentist == FALSE`) then the Bayesian
  smoothing parameter uncertainty corrected covariance matrix is used,
  if available.

- draws:

  matrix of posterior coefficient draws for `method = "user"`. For
  grouped responses, supply finite numeric values. Named columns must
  match the model coefficient names exactly once each, in any order.
  Supply unnamed columns in the order returned by `coef(model)`.

- diagnostics:

  logical; calculate coefficient R-hat, effective sample sizes, and
  Monte Carlo standard errors using the optional posterior package.

- mh_backend:

  character; `"mgcv"` preserves
  [`mgcv::gam.mh()`](https://rdrr.io/pkg/mgcv/man/gam.mh.html).
  `"gratia"` uses compiled common-family likelihoods. `"family"` uses a
  compiled MH loop with callbacks to the fitted family object. Both
  support independent-observation bam fits. Smoothing parameters and
  parameters outside the fitted coefficient vector remain fixed. LSS
  scale and shape coefficients are sampled jointly with location. The
  family backend caches a full design matrix, smoothing penalty, and
  proposal factorisation once for all chains. Grouped response models
  without smooths default to `"family"` because
  [`mgcv::gam.mh()`](https://rdrr.io/pkg/mgcv/man/gam.mh.html) requires
  at least one smooth.

- mvn_method:

  character; one of `"mvnfast"` or `"mgcv"`. The default is uses
  [`mvnfast::rmvn()`](https://rdrr.io/pkg/mvnfast/man/rmvn.html), which
  can be considerably faster at generate large numbers of MVN random
  values than [`mgcv::rmvn()`](https://rdrr.io/pkg/mgcv/man/rmvn.html),
  but which might not work for some marginal fits, such as those where
  the covariance matrix is close to singular.

- block_size:

  positive integer; maximum observation rows per block in the gratia MH
  evaluator. Large designs are evaluated without storing a full matrix.

- dense_limit:

  numeric; maximum number of design-matrix elements to cache for the
  gratia MH backend. Use zero to force blockwise evaluation.

- scale:

  character; `"response"` returns natural distribution parameters;
  `"link"`, `"linear_predictor"` and `"linear predictor"` return their
  predictors. Expectations require `"response"`.

- family_index:

  numeric; optional family-list positions for grouped family
  ([`mgcv::gfam()`](https://rdrr.io/pkg/mgcv/man/gfam.html)) response
  predictions, with one integer per requested row. By default membership
  is recovered from the response/index expression in `data`, or the
  fitted membership when `data` is omitted. This is useful when
  predicting without responses or with a complex response expression. An
  explicit index must agree with membership recoverable from `data`.

- quantity:

  character; `"parameters"` (the default) returns all distribution
  parameters represented by predictors, including intercept-only
  predictors. `"expectation"` returns the expected response, using every
  parameter on which it depends, on the response scale only.

- marginalise:

  `NULL` retains the usual predictions. `TRUE` selects all supported
  `re` and `fs` terms; character vectors select exact smooth labels.
  Fitted predictions integrate response means over new zero-mean
  Gaussian effects. Response samplers draw new effects before sampling
  responses. Smoothing parameters and dispersion remain fixed. Only
  ordinary [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) and
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) fits with a
  scalar response mean are supported.

- integration:

  Integration method when `marginalise` is supplied: `"quadrature"` (the
  default) or `"monte_carlo"`. Both integrate over the Gaussian
  distribution of the selected effects at each row.

- n_quad:

  Initial Gauss-Hermite point count, between 2 and 1000. Successive
  doubled orders, up to four times this count, and an interlaced rule
  with one fewer point must agree within `1e-8 + 1e-6 * abs(value)` for
  means and derivatives. Where the random-effect variance exceeds one,
  an independent adaptive rule also checks agreement. Failure to agree
  reports an error. Identity, log and probit links use their closed-form
  Gaussian integrals; their metadata records zero quadrature points and
  zero integration error.

- n_integrate:

  Number of Monte Carlo integration draws, at least two. These are
  shared across rows and posterior coefficient draws. This count is
  separate from `n_draws`. Ignored for quadrature.

- group, category:

  Vectors identifying the group and category of each row when predicting
  a joint response at new `data`. Include each category once per group.
  Omit these arguments for the fitting data.

- totals:

  For multinomial counts at new `data`, one total per group in the order
  of first appearance in `group`. Required for response draws and
  expected counts. Predictions of category probabilities need no totals.

## Value

A tibble (data frame) in long format, with columns:

- `.row`: row of the evaluation data;

- `.draw`: globally unique draw identifier;

- `.parameter`: the distribution parameter name, or `"expectation"`;

- `.fitted`: the parameter, predictor or expected response requested.
  Multiple-chain output also includes `.chain` and `.iteration`.
  Attached coefficient diagnostics are available through
  [`sampling_diagnostics()`](https://gavinsimpson.github.io/gratia/reference/sampling_diagnostics.md).

## Details

For multinomial counts with one row per category,
`quantity = "parameters"` returns category probabilities that sum to one
per group in each draw. Use `quantity = "expectation"` for expected
counts conditional on each group's total. Supply `group` and `category`
for response-scale predictions at new `data`. Link-scale predictions use
the individual rows.

With `marginalise`, fitted samples contain posterior draws of the
integrated mean, rather than the variation among new groups. Selected
fitted effects are removed before integration. `exclude` cannot name a
selected term and `terms` is unsupported. Only response-scale means and
links defined over the whole Gaussian predictor distribution are
supported. Grouping columns can be omitted if they occur exclusively in
the selected terms. A factor also used as a selected smooth's `by`
variable must still be supplied with a fitted level, because it selects
the relevant curve distribution. Fits using `min.sp` are unsupported;
see
[`random_effect_samples()`](https://gavinsimpson.github.io/gratia/reference/random_effect_samples.md).
The `integration_info` attribute records fixed variance estimates, the
integration method, point or draw counts, and numerical error estimates.
For Monte Carlo these errors are standard errors of integration,
separate from uncertainty in model predictions. `unconditional` can
adjust the coefficient covariance; it does not draw random-effect
variance parameters.

Parameter names and definitions are available through
[`family_parameters()`](https://gavinsimpson.github.io/gratia/reference/family_parameters.md).
Gaussian LSS returns `mean` and `sd`, GEV returns `location`, `scale`
and `shape`, and sinh-arcsinh returns `location`, `scale`, `skewness`
and `tailweight`. These shape parameters are not response moments.
Natural parameters can differ from native mgcv predictions and
[`inv_link()`](https://gavinsimpson.github.io/gratia/reference/link.md)
values. Every parameter in one draw uses the same joint coefficient
draw. Global parameters outside the coefficient vector remain fixed and
are described in the metadata, rather than returned as fitted
parameters.

Use `quantity = "expectation"` for expected responses labelled
`"expectation"`. This includes Gumbel, GEV and sinh-arcsinh mean
adjustments and the zero-truncated Poisson adjustment in
[`mgcv::ziplss()`](https://rdrr.io/pkg/mgcv/man/ziplss.html). A GEV
expectation does not exist at shape \>= 1; parameter and response draws
remain available. Categorical expectations are category probabilities,
not numeric category scores. `.category` identifies categories, and `.y`
identifies multivariate responses. Multinomial link output includes a
zero reference predictor. Ordinal parameter output is the latent
location predictor; its thresholds are global parameters.

The `prediction_info` attribute records the quantity, scale and resolved
parameter descriptions. Unlike
[`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md),
these draws add no response noise.
[`predicted_samples()`](https://gavinsimpson.github.io/gratia/reference/predicted_samples.md)
instead simulates observations with coefficients held at their fitted
values.

For grouped counts in long format, `scale = "link"` returns every linear
predictor in formula order within each draw. The `.parameter` column
identifies the predictors. Omit `group`, `category` and `totals` on this
scale. On the response scale, the family combines all rows of each group
to calculate probabilities or expected counts. With
`method = "gaussian"` and `frequentist = FALSE`, coefficient draws use
the same covariance as
[`fitted_values()`](https://gavinsimpson.github.io/gratia/reference/fitted_values.md),
including any whole-group jackknife adjustment. Set
`unconditional = TRUE` to include uncertainty in the estimated smoothing
parameters when available.

For grouped families, coefficient draws preserve the joint model
covariance; each row is then transformed using its own fitted component
family. Explicit prediction data must identify each row's family: no
training-order fallback is used. A two-column response matrix supplies
its second column; a numeric column named for the response supplies
indices directly. For a response such as `cbind(y, index)`, the `index`
expression can be supplied without `y`. Missing indices behave like
missing required predictors. Link-scale draws do not require family
membership.

Grouped parameter output includes the latent location for ordinal
components. Grouped expectations include scalar fitted means and ordinal
category probabilities, with `.category` identifying the ordinal
category and `NA` for scalar components. Distributional nuisance
parameters are held at their fitted values. This does not add support
for general/location-scale families that
[`mgcv::gfam()`](https://rdrr.io/pkg/mgcv/man/gfam.html) itself rejects,
nor repair upstream fitting failures (including fixed-theta
negative-binomial components and some
[`mgcv::ziP()`](https://rdrr.io/pkg/mgcv/man/ziP.html) fits in some mgcv
versions).

Observation rows use the same missing-value convention as
[`posterior_samples()`](https://gavinsimpson.github.io/gratia/reference/posterior_samples.md):
default results restore
[`stats::na.exclude()`](https://rdrr.io/r/stats/na.fail.html)
observations in every draw, while explicit `data` are evaluated in their
own row order.

## Note

With `data = NULL`, fitting offsets are retained, including offsets
supplied through the fitting function's `offset` argument. Explicit
prediction data follow
[`mgcv::predict.gam()`](https://rdrr.io/pkg/mgcv/man/predict.gam.html):
offsets in formulas are evaluated from the prediction data, while
offsets supplied through the fitting function's `offset` argument are
not transferred to new observations. Include offsets in the formula when
predicting at new data; the required offset variables must then be
present in `data`.

## References

Wood, S.N., (2020). Simplified integrated nested Laplace approximation.
*Biometrika* **107**, 223–230.
[doi:10.1093/biomet/asz044](https://doi.org/10.1093/biomet/asz044)

## See also

[gamm4_support](https://gavinsimpson.github.io/gratia/reference/gamm4_support.md)

## Author

Gavin L. Simpson

## Examples

``` r
load_mgcv()
dat <- data_sim("eg1", n = 120, seed = 2)
m <- gam(y ~ s(x0, k = 6) + s(x2, k = 6), data = dat, method = "REML")

# Draw from the posterior of the expected response at the observed rows
fitted_samples(m, n_draws = 5, seed = 42)
#> # A tibble: 600 x 4
#>     .row .draw .parameter .fitted
#>    <int> <int> <chr>        <dbl>
#>  1     1     1 mean          5.15
#>  2     2     1 mean         13.1 
#>  3     3     1 mean          8.32
#>  4     4     1 mean          5.76
#>  5     5     1 mean          4.94
#>  6     6     1 mean          4.91
#>  7     7     1 mean         10.6 
#>  8     8     1 mean          7.43
#>  9     9     1 mean         13.0 
#> 10    10     1 mean         11.1 
#> # i 590 more rows
```
