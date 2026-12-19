test_that("multivariate posterior responses use the precision factor in each draw", {
  m <- m_mvn
  pars <- family_parameters(m)
  expect_identical(pars$uncertainty[pars$parameter == "covariance"],
    "joint coefficient draws")
  mu <- matrix(predict(m, type = "response"), ncol = 2L)
  # Hold the means fixed. The last three coefficients encode log(R11),
  # R12 and log(R22) for the upper triangular precision factor R.
  identity_draws <- rbind(coef(m), coef(m))
  index <- tail(seq_len(ncol(identity_draws)), 3L)
  identity_draws[, index] <- 0
  changed <- identity_draws
  changed[1, index] <- c(log(10), 0, log(10))
  changed[2, index] <- c(log(2), -3, log(1.5))

  # Match observations by their identifiers because the two interfaces
  # return the responses in different orders.
  residuals_by_draw <- function(samples) {
    lapply(1:2, function(i) {
      x <- samples[samples$.draw == i, ]
      y <- x$.response[order(x$.parameter, x$.row)]
      matrix(y, ncol = 2L) - mu
    })
  }
  retained <- function(draws) {
    posterior_samples(m, method = "user", draws = draws, seed = 42)
  }
  streamed <- function(draws) {
    withr::with_seed(42, {
      sampler <- diagnostic_posterior_sampler(m, n = 2L, method = "user", draws = draws)
      dplyr::bind_rows(lapply(1:2, sampler))
    })
  }
  # With the same seed, multiplying each residual by its precision factor
  # must recover the independent normal values from the identity draws.
  z <- residuals_by_draw(retained(identity_draws))
  R <- matrix(c(2, 0, -3, 1.5), 2L)
  for (sample_responses in list(retained, streamed)) {
    errors <- residuals_by_draw(sample_responses(changed))
    expect_equal(10 * errors[[1]], z[[1]], tolerance = 1e-10)
    expect_equal(errors[[2]] %*% t(R), z[[2]], tolerance = 1e-10)
  }
})
