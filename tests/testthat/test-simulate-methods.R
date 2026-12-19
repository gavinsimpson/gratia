## Test simulate() methods


test_that("simulate() works with a gam", {
  sims <- simulate(m_gam, nsim = 5, seed = 42)
  expect_identical(nrow(sims), 1000L)
  expect_identical(ncol(sims), 5L)

  expect_message(
    sims <- simulate(m_gam,
      nsim = 5, seed = 42,
      newdata = su_eg1
    ),
    "Use of the `newdata` argument is deprecated.
Instead, use the data argument `data`.\n"
  )
  expect_identical(nrow(sims), 1000L)
  expect_identical(ncol(sims), 5L)
})

test_that("simulate() works with a gamm", {
  sims <- simulate(m_gamm, nsim = 5, seed = 42)
  expect_identical(nrow(sims), 1000L)
  expect_identical(ncol(sims), 5L)
})

## monotonic spline age-depth model using scam() from pkg scam
test_that("simulate() works with a scam", {
  sims <- simulate(sw, nsim = 5, seed = 42)
  expect_identical(nrow(sims), 12L)
  expect_identical(ncol(sims), 5L)

  sims <- simulate(sw, nsim = 5, seed = 42, data = smallAges)
  expect_identical(nrow(sims), 12L)
  expect_identical(ncol(sims), 5L)
})

test_that("simulate() works with no .Random.seed", {
  withr::local_preserve_seed()
  models <- list(m_gam, m_gamm, sw)
  for (model in models) {
    if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
    sims <- simulate(model, nsim = 5, seed = 42)
    expect_identical(nrow(sims), if (inherits(model, "scam")) 12L else 1000L)
    expect_identical(ncol(sims), 5L)
    expect_false(exists(".Random.seed", .GlobalEnv, inherits = FALSE))
  }
})

test_that("simulate() works with out a seed", {
  sims <- simulate(m_gam, nsim = 5)
  expect_identical(nrow(sims), 1000L)
  expect_identical(ncol(sims), 5L)

  sims <- simulate(m_gamm, nsim = 5)
  expect_identical(nrow(sims), 1000L)
  expect_identical(ncol(sims), 5L)

  sims <- simulate(sw, nsim = 5)
  expect_identical(nrow(sims), 12L)
  expect_identical(ncol(sims), 5L)
})

test_that("simulate() fails if we don't have an rd function", {
  models <- secondary_models()
  skip_on_cran()

  expect_error(simulate(models$m_bcg),
    "^Don't yet know how to simulate from family <bcg\\(",
  )
})

test_that("simulate() works for a mvn GAM, 1 simulation", {
  skip_on_cran()

  sims <- simulate(m_mvn, nsim = 1)
  expect_identical(nrow(sims), 600L) # 300 data * 2 responses
  expect_identical(ncol(sims), 2L) # .yvar + 1 simulation
  expect_s3_class(sims, "simulate_gratia")
  expect_s3_class(sims, "data.frame")
})

test_that("simulate() works for a mvn GAM, 5 simulations", {
  skip_on_cran()

  n_sims <- 5L
  sims <- simulate(m_mvn, nsim = n_sims)
  expect_identical(nrow(sims), 600L) # 300 data * 2 responses
  expect_identical(ncol(sims), n_sims + 1L) # .yvar + 5 simulation
  expect_s3_class(sims, "simulate_gratia")
  expect_s3_class(sims, "data.frame")
})

test_that("ziP simulations use the log intensity on fitting and prediction rows", {
  m <- m_ziP
  for (nd in list(NULL, zip_df[10:1, ])) {
    eta <- if (is.null(nd)) m$linear.predictors else predict(m, nd, type = "link")
    expected <- withr::with_seed(19, replicate(3, m$family$rd(
      mu = eta, wt = rep(1, length(eta)), scale = m$sig2)))
    sims <- simulate(m, nsim = 3, seed = 19, data = nd)
    expect_equal(as.numeric(as.matrix(sims)), as.numeric(expected))
    draws <- predicted_samples(m, n_draws = 3, seed = 19, data = nd)
    expect_equal(draws$.response, as.numeric(expected))
  }
})
