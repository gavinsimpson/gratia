# test conditional_values() and related functions

# constants
cv_names <- c(".row", ".parameter", ".fitted", ".se", ".lower_ci", ".upper_ci")

# conditional_values()
test_that("conditional_values for a GAM with vector condition", {
  cv <- conditional_values(m_gam, condition = "x2", data = su_eg1)
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], paste0("x", c(2,0,1,3)), cv_names[-1]))

  plt <- cv |> draw()
  skip_on_cran()
  expect_doppelganger("conditional values m_gam numeric cond", plt)
})

test_that("conditional_values for a GAM with vector factor condition", {
  cv <- conditional_values(su_m_factor_by, condition = "fac", data = su_eg4)
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], "fac", "x2", "x0", cv_names[-1]))
})

test_that("conditional_values for a GAM with 2 element vector condition", {
  cv <- conditional_values(su_m_factor_by, condition = c("x2", "fac"),
    data = su_eg4
  )
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], "x2", "fac", "x0", cv_names[-1]))
})

test_that("conditional_values works with vector condition", {
  cv <- conditional_values(
    m_gam,
    condition = c("x2", "x1")
  )
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], "x2", "x1", "x0", "x3", cv_names[-1]))
  skip_on_cran()
  expect_snapshot(print(cv))
})

test_that("conditional_values works with complex list condition", {
  cv <- conditional_values(
    m_gam,
    condition = list("x2", x1 = "fivenum", x0 = "quartile", x3 = "threenum")
  )
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], "x2", "x1", "x0", "x3", cv_names[-1]))
  skip_on_cran()
  expect_snapshot(print(cv))
})

test_that("conditional_values works with factor by model", {
  cv <- conditional_values(
    su_m_factor_by,
    condition = list("fac", x2 = "fivenum")
  )
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], "fac", "x2", "x0", cv_names[-1]))
  skip_on_cran()
  expect_snapshot(print(cv))
})

test_that("conditional_values works with supplied factor levels", {
  cv <- conditional_values(
    su_m_factor_by,
    condition = list("x2", fac = 2:3)
  )
  expect_s3_class(cv, "conditional_values")
  expect_named(cv, c(cv_names[1], "x2", "fac", "x0", cv_names[-1]))
  skip_on_cran()
  expect_snapshot(print(cv))
})

test_that("format_to_signif works", {
  x <- withr::with_seed(123, runif(5))
  expect_snapshot(format_to_signif(x))
})

test_that("g_threenum works", {
  x <- withr::with_seed(1234, rnorm(100))
  expect_silent(summ <- g_threenum(x))

  skip_on_cran()
  expect_snapshot(print(summ))
})

test_that("g_fivenum works", {
  x <- withr::with_seed(1234, rnorm(100))
  expect_silent(summ <- g_fivenum(x))

  skip_on_cran()
  expect_snapshot(print(summ))
})

test_that("g_quartile works", {
  x <- withr::with_seed(1234, rnorm(100))
  expect_silent(summ <- g_quartile(x))

  skip_on_cran()
  expect_snapshot(print(summ))
})

test_that("g_decile works", {
  x <- withr::with_seed(1234, rnorm(100))
  expect_silent(summ <- g_decile(x))

  skip_on_cran()
  expect_snapshot(print(summ))
})

test_that("g_minmax works", {
  x <- withr::with_seed(1234, rnorm(100))
  expect_silent(summ <- g_minmax(x))

  skip_on_cran()
  expect_snapshot(print(summ))
})

test_that("literal levels take precedence over functions in conditional grids", {
  m <- covariate_plot_fixture()$model
  condition <- list(x = .5, f = "c")
  cv <- conditional_values(m, condition)
  expect_identical(as.character(cv$f), "c")
  expect_error(conditional_differences(m, by = "f", condition = condition),
    "At least two comparison groups")
  dif <- conditional_differences(m, by = "f", condition = list(x = .5, f = c("b", "c")))
  expect_identical(as.character(dif$.level_1), "b")
  expect_identical(as.character(dif$.level_2), "c")
  cv <- conditional_values(m, list(x = mean, f = "c"))
  expect_equal(cv$x, mean(m$model$x))
  d <- data.frame(f = factor(c("c", "mean", "quartile")))
  for (lev in levels(d$f)) {
    expect_identical(as.character(condition_to_data(lev, "f", d, "f")), lev)
  }
})

test_that("conditional curves and ribbons stay within each predicted quantity", {
  for (case in list(list(m_gaulss, "x0", ".parameter"),
      list(m_mvn, "x0", ".y"), list(m_multinom, "x1", ".category"))) {
    cv <- conditional_values(case[[1]], condition = case[[2]], n_vals = 4)
    built <- ggplot2::ggplot_build(draw(cv))
    id <- case[[3]]
    layout <- built$layout$layout
    expect_setequal(layout[[id]], unique(cv[[id]]))
    expect_gt(nrow(layout), 1L)
    for (i in seq_len(nrow(layout))) {
      rows <- cv[[id]] == layout[[id]][i]
      ribbon <- built$data[[1]]
      line <- built$data[[2]]
      expect_equal(line$y[line$PANEL == layout$PANEL[i]], cv$.fitted[rows])
      expect_equal(ribbon$ymin[ribbon$PANEL == layout$PANEL[i]], cv$.lower_ci[rows])
      expect_equal(ribbon$ymax[ribbon$PANEL == layout$PANEL[i]], cv$.upper_ci[rows])
    }
  }
  cv <- conditional_values(gfam_gaussian_model, "x", n_vals = 8,
    family_index = rep(1:2, 4))
  built <- ggplot2::ggplot_build(draw(cv))
  expect_setequal(built$layout$layout$.family, 1:2)
  expect_true(all(table(built$data[[1]]$PANEL) == 4L))

  cv <- conditional_values(m_gaulss, list("x0", x1 = 0:1, x2 = 0:1), n_vals = 4)
  built <- ggplot2::ggplot_build(draw(cv))
  expect_equal(nrow(built$layout$layout), 4L)
  expect_true(all(table(built$data[[2]]$PANEL, built$data[[2]]$group) == 4L))
})
