test_that("GLM diagnostics recover the fitted response when y is omitted", {
  paired <- diagnostic_binomial_glm(TRUE)
  omitted <- diagnostic_binomial_glm(FALSE)
  expect_null(omitted$y)
  gaussian <- m_glm
  gaussian$y <- NULL
  for (pair in list(list(paired, omitted), list(m_glm, gaussian))) {
    a <- pair[[1L]]
    b <- pair[[2L]]
    expect_equal(observed_fitted_plot(b)$data, observed_fitted_plot(a)$data)
    for (type in c("pit", "quantile")) {
      expect_equal(quantile_residuals(b, type, seed = 5),
        quantile_residuals(a, type, seed = 5))
    }
    for (type in c("response", "quantile")) {
      expect_equal(diagnostic_data(b, type, seed = 5)$data,
        diagnostic_data(a, type, seed = 5)$data)
    }
  }
})

test_that("diagnostics preserve base lm weights and missing rows", {
  withr::local_seed(42)
  d <- data.frame(x = runif(100), w = rep(c(0.5, 2), 50))
  d$y <- 1 + d$x + rnorm(100, sd = 1 / sqrt(d$w))
  d_missing <- d
  d_missing$x[7] <- NA
  models <- list(
    lm(y ~ x, data = d, weights = w),
    lm(y ~ x, data = d),
    lm(y ~ x, data = d_missing, weights = w, na.action = na.exclude),
    lm(y ~ x, data = d_missing, na.action = na.exclude)
  )
  # Use the base default method as an independent reference.
  before <- lapply(models, getS3method("weights", "default"))
  for (i in seq_along(models)) {
    m <- models[[i]]
    expect_identical(weights(m), before[[i]])
    expected <- if (is.null(m$weights)) rep(1, nrow(model.frame(m))) else m$weights
    expected <- napredict(m$na.action, expected)
    expect_equal(gratia:::diagnostic_weights(m), expected)
  }
  # Check weighted and unweighted QQ and worm plot construction.
  for (m in models[1:2]) {
    for (method in c("uniform", "simulate")) {
      expect_s3_class(qq_plot(m, method = method), "ggplot")
      expect_s3_class(worm_plot(m, method = method), "ggplot")
    }
  }
  g <- glm(y ~ x, data = d, weights = w)
  expect_equal(gratia:::diagnostic_weights(g), weights(g, type = "prior"))
})

test_that("binomial response draws distinguish trials from replication weights", {
  for (encoding in c("binomial_matrix", "binomial_factor", "binomial")) {
    m <- smoothing_family_fixture(encoding)$model
    raw <- model.response(model.frame(m))
    trials <- switch(encoding,
      binomial_matrix = unname(rowSums(raw)),
      binomial_factor = rep(1, NROW(raw)),
      binomial = m$prior.weights)
    expect_equal(response_distribution(m)$cdf(m$y),
      pbinom(round(m$y * trials), trials, fitted(m)), ignore_attr = TRUE)
    simulate_pair <- function(weights = NULL) {
      list(simulate(m, nsim = 1, seed = 12, weights = weights)[[1]],
        posterior_samples(m, method = "user", draws = rbind(coef(m)),
          seed = 12, weights = weights)$.response)
    }
    default <- simulate_pair()
    expect_equal(default, simulate_pair(trials))
    for (x in default) expect_equal(x * trials, round(x * trials))
    for (x in simulate_pair(1)) expect_true(all(x %in% 0:1))
  }
})
