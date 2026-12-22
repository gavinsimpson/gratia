# Prepare once per prediction data set, then reuse the design for each draw.
grouped_response_context <- function(object, data = NULL, group = NULL,
                                     category = NULL, totals = NULL) {
  fam <- stats::family(object)
  factory <- fam$gratia_grouped
  if (is.null(factory)) return(NULL)
  fail <- function(message) stop("Family <", fam$family,
    "> gratia_grouped: ", message, call. = FALSE)
  if (!is.function(factory)) fail("must be a function.")
  context <- factory(object = object, data = data, group = group,
    category = category, totals = totals)
  if (!is.list(context) || !is.function(context$draw) ||
      !is.function(context$predict))
    fail("return a list with draw and predict functions.")
  if (!is.null(context$discrete) &&
      (!is.logical(context$discrete) || length(context$discrete) != 1L ||
       is.na(context$discrete)))
    fail("discrete must be TRUE or FALSE.")
  n <- if (is.null(data)) NROW(object$y) else NROW(data)
  check <- function(x, field) {
    if (!is.numeric(x) || !is.null(dim(x)) || length(x) != n ||
        any(!is.finite(x)))
      fail(paste0(field, " must return one finite number per row."))
  }
  context$rows <- seq_len(n)
  draw <- context$draw
  predict <- context$predict
  context$draw <- function(beta) {
    value <- draw(beta)
    check(value, "draw")
    value
  }
  context$predict <- function(beta, quantity = "parameters", Vb = NULL) {
    value <- predict(beta, quantity = quantity, Vb = Vb)
    if (!is.list(value) || !is.character(value$parameter) ||
        length(value$parameter) != 1L || is.na(value$parameter) ||
        !nzchar(value$parameter))
      fail("predict must supply one parameter name.")
    check(value$fit, "fit")
    if (!is.null(Vb)) {
      check(value$se.fit, "se.fit")
      if (any(value$se.fit < 0)) fail("standard errors must be non-negative.")
    }
    value
  }
  context
}
