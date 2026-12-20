test_that("grouped link predictions keep every equation and its uncertainty", {
  m <- grouped_link_fixture()
  labels <- c("logit", "log.concentration")
  expect_identical(family_parameters(m)$parameter, labels)
  expect_identical(family_parameters(m$family)$predictor, 1:2)
  reference <- predict(m, type = "link", se.fit = TRUE)
  fit <- fitted_values(m, scale = "link", ci_level = 0.9)
  expect_identical(fit$.row, rep(seq_len(nrow(m$model)), 2))
  expect_identical(fit$.parameter, rep(labels, each = nrow(m$model)))
  expect_identical(attr(fit, "prediction_info")$se_scale, "link")
  expect_equal(fit$.fitted, as.vector(reference$fit))
  expect_equal(fit$.se, as.vector(reference$se.fit))
  expect_equal(fit$.lower_ci, fit$.fitted - qnorm(0.95) * fit$.se)
  expect_equal(fit$.upper_ci, fit$.fitted + qnorm(0.95) * fit$.se)
  m$Vc <- 4 * m$Vp
  expect_equal(fitted_values(m, scale = "link", unconditional = TRUE)$.se,
    2 * fit$.se)
})

test_that("grouped link draws retain offsets, predictor order and missing rows", {
  m <- grouped_link_fixture()
  labels <- m$family$gratia_predictors
  d <- data.frame(x = c(0.4, -0.5, 0), z = c(0.3, 0.8, 0.1),
    off = c(-1, 0.2, 0.4))
  b <- rbind(coef(m), coef(m) + seq_along(coef(m)) / 10)
  expected <- vapply(seq_len(nrow(b)), function(i) {
    model <- m
    model$coefficients <- b[i, ]
    as.vector(predict(model, newdata = d, type = "link"))
  }, numeric(2L * nrow(d)))
  draw <- function(data) fitted_samples(m, data = data, scale = "linear_predictor",
    method = "user", draws = b[, rev(seq_len(ncol(b)))])
  out <- draw(d)
  expect_identical(out$.row, rep(1:3, 4L))
  expect_identical(out$.draw, rep(1:2, each = 6L))
  expect_identical(out$.parameter, rep(labels, each = 3L, times = 2L))
  expect_identical(attr(out, "prediction_info")$parameters$parameter, labels)
  expect_equal(out$.fitted, as.vector(expected))
  d$x[2L] <- NA_real_
  expected[seq(2, 6, 3), ] <- NA_real_
  expect_equal(draw(d)$.fitted, as.vector(expected))
  fit <- fitted_values(m, data = d, scale = "link")
  expect_equal(fit$.fitted, expected[, 1L])
  expect_identical(fit$.parameter, rep(labels, each = 3L))
  expect_identical(is.na(fit$.se), is.na(fit$.fitted))
})

test_that("grouped link values and draws keep fitting offsets only on training rows", {
  fixture <- smoothing_family_fixture("poisson", call_offset = TRUE)
  m <- fixture$model
  m$family$gratia_grouped <- grouped_link_fixture()$family$gratia_grouped
  train <- fitted_values(m, scale = "link")
  draws <- fitted_samples(m, method = "user", draws = rbind(coef(m)), scale = "link")
  expect_equal(train$.fitted, as.numeric(m$linear.predictors))
  expect_equal(train$.fitted, draws$.fitted)
  i <- c(5L, 3L, 1L)
  d <- fixture$data[i, ]
  fitted <- fitted_values(m, data = d, scale = "link")
  expect_equal(fitted$.fitted, train$.fitted[i] - d$o)
  expect_equal(fitted$.se, train$.se[i])
})

test_that("grouped predictors use native labels or numbered fallbacks", {
  m <- grouped_link_fixture()
  m$family$gratia_predictors <- NULL
  colnames(m$linear.predictors) <- c("first", "second")
  expect_identical(family_parameters(m)$parameter, c("first", "second"))
  expect_identical(family_parameters(m$family)$parameter, c("predictor1", "predictor2"))
  colnames(m$linear.predictors) <- NULL
  expect_identical(family_parameters(m)$parameter, c("predictor1", "predictor2"))
  for (bad in list("one", c("a", "a"), c("a", " "), c("a", NA), 1:2)) {
    m$family$gratia_predictors <- bad
    expect_error(family_parameters(m), "gratia_predictors")
  }
  m$family$gratia_grouped <- m$family$gratia_predictors <- NULL
  expect_identical(family_parameters(m)$parameter, "predictor1")
  expect_equal(fitted_values(m, scale = "link")$.fitted,
    as.numeric(predict(m, type = "link")[, 1L]))
})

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

test_that("grouped predictions retain the fitted covariance with either smoothing choice", {
  m <- grouped_covariance_fixture()
  i <- c(10L, 3L, 4L, 9L)
  d <- m$model[i, ]
  group <- c("z", "a", "a", "z")
  category <- c("b", "a", "b", "a")
  X <- predict(m, d, type = "lpmatrix")
  Z <- X - X[4:1, , drop = FALSE]
  p <- plogis(drop(Z %*% coef(m)))
  D <- p * (1 - p) * Z
  for (uc in c(FALSE, TRUE)) {
    V <- vcov(m, unconditional = uc)
    se <- unname(sqrt(rowSums((D %*% V) * D)))
    fit <- fitted_values(m, data = d, group = group, category = category,
      unconditional = uc)
    counts <- fitted_values(m, data = d, group = group, category = category,
      totals = c(17, 8), quantity = "expectation", unconditional = uc)
    expect_equal(fit$.fitted, unname(p))
    expect_equal(fit$.se, se)
    expect_equal(counts$.se, c(17, 8, 8, 17) * se)
    expect_equal(fitted_values(m, unconditional = uc)$.se[i], se)
  }
  # The fallback retains the jackknife adjustment to the conditional matrix.
  m$Vc <- NULL
  expect_warning(conditional <- fitted_values(m, unconditional = TRUE),
    "smoothness uncertainty not available")
  expect_equal(conditional$.se, fitted_values(m)$.se)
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
