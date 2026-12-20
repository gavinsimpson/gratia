test_that("residual plots use probabilities for categories sharing a total", {
  m <- grouped_response_fixture()
  eta <- drop(predict(m, type = "lpmatrix") %*% coef(m))
  other <- seq_along(eta) + c(1L, -1L)
  p <- unname(plogis(eta - eta[other]))
  mu <- (m$y + m$y[other]) * p
  r <- m$y - mu

  # Adding a constant to both logits in each pair leaves the fitted
  # probabilities and signed residuals unchanged.
  shifted <- m
  shifted$linear.predictors <- eta + rep(seq_len(length(p) / 2L), each = 2L)
  raw <- residuals_linpred_plot(m)
  heat <- scalable_residuals_linpred_plot(m, density = "count")
  expect_equal(raw$data$eta, p)
  expect_equal(raw$data$residuals, r)
  expect_true(any(raw$data$residuals < 0))
  expect_length(m$family$residuals(m), length(p) / 2)
  expect_equal(observed_fitted_plot(m)$data$fitted, mu)
  expect_equal(residuals_linpred_plot(shifted)$data, raw$data)
  expect_equal(scalable_residuals_linpred_plot(shifted, density = "count")$data,
    heat$data)
  expect_equal(sum(heat$data$count), length(p))

  prepared <- diagnostic_data(shifted)
  expect_equal(prepared$data$eta, p)
  expect_equal(prepared$data$residuals, r)
  expect_equal(prepared$data$fitted, mu)
  for (plot in list(raw, heat)) {
    expect_identical(plot$labels$x, "Fitted category probability")
    expect_identical(plot$labels$title, "Residuals vs fitted category probability")
    expect_plot_render(plot)
  }
})

test_that("category probability axes respect rank and explicit labels", {
  m <- grouped_response_fixture()
  p <- fitted_values(m)$.fitted
  ranked <- residuals_linpred_plot(m, rank = TRUE)
  expect_equal(ranked$data$eta, (rank(p) - 0.5) / length(p))
  for (plot in list(residuals_linpred_plot, scalable_residuals_linpred_plot)) {
    expect_identical(plot(m, rank = TRUE)$labels$x, "Fitted category probability rank")
    custom <- plot(m, title = "Custom title", xlab = "Custom label")
    expect_identical(custom$labels$x, "Custom label")
    expect_identical(custom$labels$title, "Custom title")
    ordinary <- plot(m_tiny_eg1)
    expect_identical(ordinary$labels$x, "Linear predictor")
    expect_identical(ordinary$labels$title, "Residuals vs linear predictor")
  }
})

test_that("only grouped predictions labelled as probabilities use the probability axis", {
  m <- grouped_response_fixture()
  factory <- function(parameter) {
    force(parameter)
    function(object, ...) list(
      draw = function(beta) object$y,
      predict = function(beta, ...) list(parameter = parameter, fit = rep(2, length(object$y)))
    )
  }
  m$family$gratia_grouped <- factory("rate")
  expect_equal(residuals_linpred_plot(m)$data$eta, unname(m$linear.predictors))
  expect_identical(scalable_residuals_linpred_plot(m)$labels$x, "Linear predictor")
  m$family$gratia_grouped <- factory("probability")
  expect_error(residuals_linpred_plot(m), "category probabilities")
  expect_error(scalable_residuals_linpred_plot(m), "category probabilities")
})

test_that("appraisal panels share the grouped probability scale", {
  m <- grouped_response_fixture()
  for (scale in c(FALSE, TRUE)) {
    a <- appraise(m, type = "response", method = "simulate", scalable = scale,
      n_simulate = 5, seed = 12)
    panel <- a$patches$plots[[2L]]
    expect_identical(panel$labels$x, "Fitted category probability")
    expect_identical(panel$labels$title, "Residuals vs fitted category probability")
  }
  # DHARMa-style residuals prepare the diagnostic data even for a point plot.
  a <- appraise(m, type = "dharma", scalable = FALSE, n_dharma = 5, seed = 12)
  panel <- a$patches$plots[[2L]]
  expect_identical(panel$labels$x, "Fitted category probability")
  expect_identical(panel$labels$title, "Residuals vs fitted category probability")
})
