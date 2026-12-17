# Compare public entry points with the underlying GAM computation. Fixtures
# are shared through setup.R; this helper supplies only assertion machinery.
expect_gamm4_equivalent <- function(model, operation, ..., conditioning = NULL) {
  fun <- get(operation, envir = asNamespace("gratia"))
  actual <- if (is.null(conditioning)) fun(model, ...) else
    fun(model, ..., conditioning = conditioning)
  component <- model$gam
  component$residuals <- stats::residuals(model$mer, type = "working")
  expected <- fun(component, ...)
  # Captured calls/model expressions intentionally name different inputs.
  for (nm in c(".call", "model_name", "model")) {
    attr(actual, nm) <- attr(expected, nm) <- NULL
  }
  expect_equal(actual, expected, info = operation)
  invisible(actual)
}

# Different builds of lme4 can give slightly different smooths. Check the
# plotted values against predictions from the GAM component of the same fit.
expect_gamm4_panel <- function(panel, model, variable) {
  term <- paste0("s(", variable, ")")
  expect_equal(panel$labels$title, term)
  expect_silent(built <- ggplot2::ggplot_build(panel))
  expect_length(built$data, 2L)
  ribbon <- built$data[[1L]]
  line <- built$data[[2L]]
  expect_equal(line$x, panel$data[[variable]])
  expect_equal(ribbon$x, line$x)

  # Hold the other covariates fixed. The default bands include uncertainty
  # in the intercept, which predict.gam() includes for type = "iterms".
  nd <- model$gam$model[rep(1L, nrow(line)), , drop = FALSE]
  nd[[variable]] <- line$x
  pred <- predict(model$gam, newdata = nd, type = "iterms", se.fit = TRUE)
  fit <- unname(pred$fit[, term])
  half_width <- qnorm(0.975) * unname(pred$se.fit[, term])
  expect_equal(line$y, fit)
  expect_equal(ribbon$ymin, fit - half_width)
  expect_equal(ribbon$ymax, fit + half_width)
}
