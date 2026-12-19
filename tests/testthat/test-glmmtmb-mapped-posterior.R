test_that("conditional glmmTMB draws retain fixed dispersion and mean coefficients", {
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.15.2")
  # Vary only the free intercept. A fixed slope must still contribute to the
  # mean, and a fixed residual standard deviation must apply in every draw.
  shifts <- c(0, .25, -.1)
  testthat::local_mocked_bindings(
    diagnostic_joint_parameter_draws = function(p, n, ..., index = seq_along(p)) {
      draws <- matrix(rep(p[index], each = n), nrow = n)
      intercept <- which(names(p)[index] == "beta")[1L]
      draws[, intercept] <- draws[, intercept] + shifts
      draws
    }
  )
  for (fixed in c("dispersion", "slope")) {
    fit <- glmmtmb_mapped_fixture(fixed)
    mu <- as.numeric(predict(fit, type = "conditional"))
    sigma <- as.numeric(predict(fit, type = "disp"))
    expected <- withr::with_seed(11, unlist(lapply(shifts, function(shift) {
      rnorm(length(mu), mean = mu + shift, sd = sigma)
    })))
    samples <- posterior_samples(fit, n_draws = length(shifts), seed = 11,
      conditioning = "conditional")
    expect_equal(samples$.response, expected, tolerance = 1e-8, info = fixed)
  }
})
