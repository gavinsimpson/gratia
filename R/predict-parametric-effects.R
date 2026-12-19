# Keep mgcv's term estimates, but optionally let each term carry its own
# linear predictor's intercept uncertainty. Use the fitted assignments rather
# than coefficient names so contrasts and multi-column terms remain intact.
predict_parametric_effects <- function(object, newdata, terms,
    unconditional, overall_uncertainty) {
  UseMethod("predict_parametric_effects")
}

#' @export
predict_parametric_effects.default <- function(object, newdata, terms,
    unconditional, overall_uncertainty) {
  # Native term predictions can be zero after mgcv drops redundant columns.
  # In that case recover the contribution from the fitted design itself.
  rebuild <- length(attr(object$nsdf, "drop.ind")) > 0L
  if (!rebuild) {
    pred <- predict_model(object, newdata = newdata, type = "terms",
      terms = terms, se.fit = TRUE, unconditional = unconditional)
    if (!isTRUE(overall_uncertainty)) return(pred)
  }
  design <- parametric_design_columns(object)
  if (!rebuild && !length(design$intercepts)) return(pred)
  X <- predict_model(object, newdata = newdata, type = "lpmatrix")
  lpi <- attr(X, "lpi") %||% lss_eta_index(object)
  if (rebuild) {
    fit <- matrix(0, nrow(X), length(terms), dimnames = list(NULL, terms))
    pred <- list(fit = fit, se.fit = fit)
  }
  # Native prediction already warns when corrected covariance is unavailable.
  V <- get_vcov(object,
    unconditional = isTRUE(unconditional) && (rebuild || !is.null(object$Vc)))
  for (term in terms) {
    columns <- design$terms[[term]]
    if (!length(columns) || !term %in% colnames(pred$se.fit)) next
    if (rebuild) {
      pred$fit[, term] <- X[, columns, drop = FALSE] %*% coef(object)[columns]
    }
    if (isTRUE(overall_uncertainty)) {
      # A shared term has one estimate. Only include intercepts common to
      # all predictors that use it, never another predictor's own intercept.
      belongs <- vapply(lpi, function(idx) all(columns %in% idx), logical(1))
      intercepts <- if (any(belongs))
        intersect(design$intercepts, Reduce(intersect, lpi[belongs]))
      if (!rebuild && !length(intercepts)) next
      columns <- c(intercepts, columns)
    }
    Xi <- X[, columns, drop = FALSE]
    variance <- rowSums((Xi %*% V[columns, columns, drop = FALSE]) * Xi)
    pred$se.fit[, term] <- sqrt(pmax(0, variance))
  }
  pred
}

# Assignments use positions in each parametric formula block. The starts and
# any dropped columns refer to the design before fitting.
parametric_design_columns <- function(model, suffix = TRUE) {
  multiple <- is.list(model$pterms)
  pterms <- if (multiple) model$pterms else list(model$pterms)
  assignments <- if (multiple) model$assign else list(model$assign)
  starts <- if (multiple) attr(model$nsdf, "pstart") else 1L
  dropped <- attr(model$nsdf, "drop.ind")
  kept <- setdiff(seq_len(length(coef(model)) + length(dropped)), dropped)
  retained <- function(i, j) {
    original <- which(assignments[[i]] == j) + starts[[i]] - 1L
    fitted <- match(original, kept, nomatch = 0L)
    fitted[fitted > 0L]
  }
  blocks <- lapply(seq_along(pterms), function(i) {
    labels <- attr(pterms[[i]], "term.labels")
    if (suffix && i > 1L && length(labels)) labels <- paste0(labels, ".", i - 1L)
    setNames(lapply(seq_along(labels), function(j) retained(i, j)), labels)
  })
  list(terms = unlist(blocks, recursive = FALSE),
    intercepts = unlist(lapply(seq_along(pterms), retained, j = 0L)))
}
