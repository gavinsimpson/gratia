test_that("grouped fitted probabilities and expected counts use the joint covariance", {
  m <- grouped_response_fixture()
  X <- predict(m, type = "lpmatrix")
  eta <- drop(X %*% coef(m))
  # Each group has two categories. A single logit contrast gives an
  # independent check of both probabilities and their derivatives.
  other <- seq_along(eta) + c(1L, -1L)
  p <- unname(plogis(eta - eta[other]))
  J <- p * (1 - p) * (X - X[other, , drop = FALSE])
  se <- unname(sqrt(rowSums((J %*% m$Vp) * J)))
  fit <- fitted_values(m, ci_level = 0.9)
  expect_identical(fit$.row, seq_along(p))
  expect_identical(unique(fit$.parameter), "probability")
  expect_equal(fit$.fitted, p)
  expect_equal(fit$.se, se)
  expect_equal(fit$.lower_ci, p - qnorm(0.95) * se)
  expect_equal(fit$.upper_ci, p + qnorm(0.95) * se)
  expect_identical(attr(fit, "prediction_info")$se_scale, "response")
  expect_identical(attr(fit, "prediction_info")$parameters$parameter, "probability")

  total <- m$y + m$y[other]
  counts <- fitted_values(m, quantity = "expectation")
  expect_identical(unique(counts$.parameter), "expectation")
  expect_equal(counts$.fitted, p * total)
  expect_equal(counts$.se, se * total)
  m$Vc <- 4 * m$Vp
  expect_equal(fitted_values(m, unconditional = TRUE)$.se, 2 * se)
  expect_equal(fitted_values(m, scale = "link")$.fitted, unname(eta))
})

test_that("grouped new data retain category order and take one total per group", {
  m <- grouped_response_fixture()
  i <- c(10L, 3L, 4L, 9L)
  d <- m$model[i, ]
  d$site <- c("z", "a", "a", "z")
  d$taxon <- c("b", "a", "b", "a")
  d$.row <- i
  fit <- fitted_values(m, data = d, group = d$site, category = d$taxon)
  training <- fitted_values(m)
  expect_identical(fit$.row, i)
  expect_identical(fit$taxon, d$taxon)
  expect_equal(fit$.fitted, training$.fitted[i])
  expect_equal(fit$.se, training$.se[i])
  counts <- fitted_values(m, data = d, group = d$site, category = d$taxon,
    quantity = "expectation", totals = c(17, 0))
  expect_equal(counts$.fitted, c(17, 0, 0, 17) * fit$.fitted)
  expect_equal(counts$.se, c(17, 0, 0, 17) * fit$.se)
  expect_equal(add_fitted(d, m, group = d$site, category = d$taxon)$.fitted,
    fit$.fitted)
  augmented <- add_fitted(d, m, value = "count", group = d$site,
    category = d$taxon, quantity = "expectation", totals = c(17, 0))
  expect_equal(augmented$count, counts$.fitted)
  expect_identical(augmented$.row, i)

  expect_error(fitted_values(m, data = d), "group and category")
  expect_error(fitted_values(m, data = d, group = d$site, category = d$taxon,
    quantity = "expectation"), "totals")
  expect_error(fitted_values(m, data = d[-1, ], group = d$site[-1],
    category = d$taxon[-1]), "complete groups")
  expect_error(fitted_values(m, scale = "link", group = d$site), "response scale")
  expect_error(fitted_values(m_tiny_eg1, group = d$site), "grouped response")
  expect_error(fitted_values(m, interval = "simultaneous"), "Simultaneous")
  expect_error(fitted_values(m, marginalise = TRUE), "Marginalisation")
  expect_error(fitted_values(m, exclude = "s(x0)"), "Additional prediction")
})

test_that("add_residuals returns signed marginal residuals on the fitting rows", {
  m <- grouped_response_fixture()
  expected <- m$y - fitted_values(m, quantity = "expectation")$.fitted
  expect_equal(length(m$family$residuals(m)), length(m$y) / 2)
  expect_equal(unname(add_residuals(m$model, m)$.residual), expected)
  for (type in c("deviance", "pearson", "response")) {
    augmented <- add_residuals(m$model, m, type = type, value = "r")
    expect_equal(unname(augmented$r), expected)
  }
  expect_error(add_residuals(m$model[-1, ], m), "number of rows")
})

test_that("grouped responses validate the callback and each row of its output", {
  m <- grouped_response_fixture()
  m$family$gratia_grouped <- TRUE
  expect_error(grouped_response_context(m), "must be a function")
  m$family$gratia_grouped <- function(...) list()
  expect_error(grouped_response_context(m), "draw and predict")
  m$family$gratia_grouped <- function(...) {
    list(draw = function(beta) 1, predict = function(beta, quantity, Vb) {
      list(fit = numeric(length(m$y)), parameter = "probability",
        se.fit = rep(-1, length(m$y)))
    })
  }
  ctx <- grouped_response_context(m)
  expect_error(ctx$draw(coef(m)), "one finite number per row")
  expect_error(ctx$predict(coef(m), Vb = m$Vp), "non-negative")
})
