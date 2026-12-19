# Compare the draws themselves, excluding saved seeds and elapsed times.
sampling_seed_cases <- list(
  post_draws = function(m, seed = NULL) {
    as.numeric(post_draws(m, n_draws = 4L, seed = seed))
  },
  post_draws_mh = function(m, seed = NULL) {
    as.numeric(post_draws(m, method = "mh", n_draws = 12L, burnin = 2L, seed = seed))
  },
  mh_draws = function(m, seed = NULL) {
    as.numeric(mh_draws(m, n_draws = 12L, burnin = 2L, chains = 2L, seed = seed))
  },
  smooth_samples = function(m, seed = NULL) {
    smooth_samples(m, n_draws = 4L, n_grid = 5L, seed = seed)$.value
  },
  fitted_samples = function(m, seed = NULL) {
    fitted_samples(m, n_draws = 4L, seed = seed)$.fitted
  },
  log_lik = function(m, seed = NULL) {
    as.numeric(log_lik(m, n_draws = 4L, seed = seed))
  }
)

test_that("consecutive unseeded calls advance the random-number stream", {
  m <- sampling_interface_model
  withr::local_seed(37)
  kind <- RNGkind()
  for (name in names(sampling_seed_cases)) {
    draw <- sampling_seed_cases[[name]]
    before <- .Random.seed
    first <- draw(m)
    expect_false(identical(.Random.seed, before), info = name)
    expect_false(identical(draw(m), first), info = name)
    expect_identical(RNGkind(), kind, info = name)
  }
})

test_that("explicit seeds reproduce draws and restore an existing or absent state", {
  m <- sampling_interface_model
  withr::local_preserve_seed()
  for (name in names(sampling_seed_cases)) {
    draw <- sampling_seed_cases[[name]]
    set.seed(37)
    before <- .Random.seed
    first <- draw(m, seed = 12L)
    expect_identical(.Random.seed, before, info = name)
    rm(".Random.seed", envir = .GlobalEnv)
    second <- draw(m, seed = 12L)
    expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE),
      info = name)
    expect_identical(second, first, info = name)
  }
})

test_that("evaluating supplied coefficients consumes no random numbers", {
  m <- sampling_interface_model
  draws <- rbind(coef(m), coef(m) + .01)
  withr::local_seed(37)
  before <- .Random.seed
  post_draws(m, method = "user", draws = draws)
  fitted_samples(m, method = "user", draws = draws)
  log_lik(m, method = "user", draws = draws)
  expect_identical(.Random.seed, before)
})
