# Several rows can describe a single response. The family owns the mapping
# from rows to groups and draws all categories of each group together.
check_grouped_sampling <- function(weights, family_index) {
  if (!is.null(weights)) {
    stop("Grouped responses do not support 'weights'. ",
      "Use 'totals' for sample sizes at new data.", call. = FALSE)
  }
  if (!is.null(family_index)) {
    stop("'family_index' is only supported for mgcv::gfam() models.", call. = FALSE)
  }
}

# Streaming checks and stored samples consume the same draws in the same order.
grouped_draw_sampler <- function(context, betas, rows) {
  out <- function(i) {
    diagnostic_response_table(context$draw(betas[i, ]), i, rows = rows)
  }
  attr(out, "sampling") <- attr(betas, "sampling")
  out
}

grouped_fitted_draws <- function(model, context, betas, quantity, rows) {
  output <- lapply(seq_len(nrow(betas)), function(i) {
    prediction <- context$predict(betas[i, ], quantity = quantity)
    tibble::tibble(.row = rows, .draw = i, .parameter = prediction$parameter,
      .fitted = as.numeric(prediction$fit))
  })
  out <- dplyr::bind_rows(output)
  spec <- grouped_response_spec(model, out$.parameter[[1L]])
  attach_prediction_spec(out, spec, quantity, "response")
}
