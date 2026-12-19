## Test difference_smooths()

test_that("difference_smooths() works for a gam model", {
  expect_silent(ds <- difference_smooths(su_m_factor_by, select = "s(x2)"))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths gam", plt)
})

test_that("difference_smooths() works for a gam model including group means", {
  expect_silent(ds <- difference_smooths(su_m_factor_by,
    select = "s(x2)",
    group_means = TRUE
  ))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths gam inc grp means", plt)
})

test_that("difference_smooths() works for a gam model fixed scales", {
  expect_silent(ds <- difference_smooths(su_m_factor_by, select = "s(x2)"))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds, scales = "fixed")

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths gam fixed scales", plt)
})

test_that("difference_smooths() works for a gam model fixed scales", {
  expect_silent(ds <- difference_smooths(su_m_factor_by, select = "s(x2)"))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds, ref_line = TRUE)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths gam ref line", plt)
})

test_that("difference_smooths() works for a bam model", {
  skip_on_cran()
  expect_silent(ds <- difference_smooths(su_m_factor_by_bam,
    select = "s(x2)"
  ))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths bam", plt)
})

test_that("difference_smooths() works for a gamm model", {
  skip_on_cran()
  skip_on_os(c("windows"))
  expect_silent(ds <- difference_smooths(su_m_factor_by_gamm,
    select = "s(x2)"
  ))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds)
  expect_doppelganger("draw difference_smooths gamm", plt)
})

test_that("difference_smooths() works for a gamm4 model", {
  skip_on_cran()
  skip_on_os(c("windows"))
  expect_silent(ds <- difference_smooths(su_m_factor_by_gamm4,
    select = "s(x2)"
  ))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths gamm4", plt)
})

test_that("difference_smooths() works with user data", {
  df <- with(
    su_eg4,
    expand_grid(
      fac = factor(levels(fac), levels = levels(fac)),
      x2 = evenly(x2, n = 100),
      x0 = mean(x0)
    )
  )
  expect_silent(ds <-
    difference_smooths(su_m_factor_by, select = "s(x2)", data = df))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt <- draw(ds)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths gam user data", plt)
})

test_that("difference_smooths() works for a bivariate gam", {
  models <- secondary_models()
  skip_on_cran()
  expect_silent(ds <- difference_smooths(models$su_m_bivar_by_fac,
    select = "s(x,z)"
  ))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))

  ## plot
  plt1 <- draw(ds)

  ## plot
  plt2 <- draw(ds, contour = TRUE)

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw difference_smooths bivariate gam", plt1)
  expect_doppelganger("draw difference_smooths bivariate gam contours", plt2)
})

test_that("smooth arg is deprecated in difference_smooths()", {
  expect_warning(ds <- difference_smooths(su_m_factor_by, smooth = "s(x2)"),
    "deprecated")
})

test_that("difference smooths works with a decomposed model issue 223", {
  skip_on_cran()
  data("iris")
  m_223 <- gam(Petal.Width ~ Species +
    s(Sepal.Length, k = 4) +
    s(Sepal.Length, by = Species, k = 4) +
    s(Sepal.Width, k = 4) +
    s(Sepal.Width, by = Species, k = 4) +
    ti(Sepal.Length, Sepal.Width, k = 4) +
    ti(Sepal.Length, Sepal.Width, by = Species, k = 4),
  method = "REML",
  data = iris)
  sm_take <- "ti(Sepal.Length,Sepal.Width)"
  expect_silent(d <- difference_smooths(m_223, select = sm_take, n = 50))
  expect_identical(nrow(d), 7500L) # 3 comparisons * 50 * 50 grid

  # skip_on_ci() # testing without as moved to mac os x
  expect_snapshot(print(d))
})

expect_difference_from_prediction <- function(result, model, data, terms = NULL,
                                              predictor = NULL,
                                              fac = model$model$fac) {
  first <- second <- data
  first$fac <- factor(result$.level_1, levels = levels(fac),
    ordered = is.ordered(fac))
  second$fac <- factor(result$.level_2, levels = levels(fac),
    ordered = is.ordered(fac))
  X1 <- predict(model, first, type = "lpmatrix", terms = terms)
  X2 <- predict(model, second, type = "lpmatrix", terms = terms)
  X <- X1 - X2
  if (!is.null(predictor)) {
    X[, -attr(X1, "lpi")[[predictor]]] <- 0
  }
  estimate <- drop(X %*% coef(model))
  se <- sqrt(rowSums((X %*% vcov(model)) * X))
  expect_equal(unname(result$.diff), unname(estimate))
  expect_equal(unname(result$.se), unname(se))
}

test_that("difference_smooths() includes a random intercept in the group means", {
  model <- su_m_factor_by_re
  result <- difference_smooths(model, select = "s(x2)", group_means = TRUE, n = 3)
  expect_identical(nrow(result), 9L)
  terms <- c("s(fac)", "s(x2):fac1", "s(x2):fac2", "s(x2):fac3")
  expect_difference_from_prediction(result, model,
    data.frame(x2 = result$x2, x0 = 0.5), terms)
})

test_that("difference_smooths() works for a gam model with re for mean", {
  expect_silent(ds <- difference_smooths(su_m_factor_by_re, select = "s(x2)"))
  expect_s3_class(ds, c("difference_smooth", "tbl_df", "tbl", "data.frame"))
})

test_that("difference_smooths() selects only the requested smooth and group terms", {
  model <- su_m_difference_columns
  grid <- expand.grid(x2 = c(0.25, 0.5, 0.75), fac = levels(model$model$fac))
  grid$x0 <- 0.4
  grid$x1 <- grid$x2
  smooth_terms <- c("s(x2):fac1", "s(x2):fac10", "s(x2):fac2:3")
  take <- smooths(model) %in% smooth_terms[1:2]
  selections <- list(smooth_terms[1:2], which(take), take)
  pair_grid <- grid[grid$fac %in% c("1", "10"), ]

  for (group_means in c(FALSE, TRUE)) {
    result <- difference_smooths(model, select = "s(x2)", data = grid,
      group_means = group_means)
    expect_identical(result$.level_1, rep(c("1", "1", "10"), each = 3L))
    expect_identical(result$.level_2, rep(c("10", "2:3", "2:3"), each = 3L))
    terms <- c(smooth_terms, if (group_means) c("fac", "fac:x1"))
    expect_difference_from_prediction(result, model,
      data.frame(x2 = result$x2, x0 = 0.4, x1 = result$x2), terms)

    pair <- result$.level_1 == "1" & result$.level_2 == "10"
    for (select in selections) {
      exact <- difference_smooths(model, select = select, data = pair_grid,
        partial_match = FALSE, group_means = group_means)
      expect_identical(exact$.level_1, rep("1", 3L))
      expect_identical(exact$.level_2, rep("10", 3L))
      expect_identical(exact$.smooth, result$.smooth[pair])
      expect_equal(exact$.diff, result$.diff[pair])
      expect_equal(exact$.se, result$.se[pair])
    }
  }
})

test_that("difference_smooths() includes group means fitted with sum contrasts", {
  model <- su_m_difference_sum_contrasts
  result <- difference_smooths(model, select = "s(x2)", group_means = TRUE, n = 3)
  expect_identical(nrow(result), 9L)
  terms <- c("fac", "s(x2):facA", "s(x2):facB", "s(x2):facC")
  expect_difference_from_prediction(result, model, data.frame(x2 = result$x2),
    terms)
})

test_that("difference_smooths() uses group means from the compared predictor", {
  model <- su_m_difference_scale
  grid <- expand.grid(x2 = c(0.2, 0.5, 0.8), fac = levels(model$model$fac))
  result <- difference_smooths(model, select = "s.1(x2)", data = grid,
    group_means = TRUE)
  expect_identical(nrow(result), 9L)
  expect_difference_from_prediction(result, model,
    data.frame(x2 = result$x2), predictor = 2L)

  band <- difference_smooths(model, select = "s.1(x2)", data = grid,
    group_means = TRUE, interval = "simultaneous", simultaneous_method = "tube")
  expect_equal(band$.diff, result$.diff)
  expect_equal(band$.se, result$.se)
  expect_true(all(is.finite(band$.lower_ci) & is.finite(band$.upper_ci)))
  expect_identical(attr(band, "interval_info")$calibration, "tube")

  expect_error(difference_smooths(model,
    select = c("s(x2):fac1", "s.1(x2):fac2"), partial_match = FALSE),
    "same linear predictor")
})

test_that("difference_smooths() includes the ordered factor reference level", {
  model <- su_m_difference_ordered
  x <- c(0.2, 0.4, 0.6)
  grid <- expand.grid(x2 = x, fac = c("2", "1", "3"), stringsAsFactors = FALSE)
  for (group_means in c(FALSE, TRUE)) {
    for (data in list(NULL, grid)) {
      result <- difference_smooths(model, select = "s(x2)", data = data,
        group_means = group_means, n = length(x))
      expect_identical(result$.level_1, rep(c("3", "3", "1"), each = 3L))
      expect_identical(result$.level_2, rep(c("1", "2", "2"), each = 3L))
      if (!is.null(data)) expect_equal(result$x2, rep(x, 3L))
      terms <- c("s(x2):fac1", "s(x2):fac2", if (group_means) "fac")
      expect_difference_from_prediction(result, model,
        data.frame(x2 = result$x2), terms)
    }
  }
})

test_that("difference_smooths() includes group means for a factor defined in the formula", {
  model <- su_m_difference_ordered_call
  result <- difference_smooths(model, select = "s(x2)", group_means = TRUE, n = 3)
  expect_identical(nrow(result), 9L)
  expect_difference_from_prediction(result, model, data.frame(x2 = result$x2),
    fac = model$model[["ordered(fac)"]])
})
