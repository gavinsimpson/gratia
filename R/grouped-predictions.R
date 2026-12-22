# A grouped response needs all its rows together. Keep the usual prediction
# path for link-scale values, where each design row is evaluated separately.
grouped_prediction_context <- function(object, data = NULL, group = NULL,
                                       category = NULL, totals = NULL,
                                       scale = "response", marginalise = NULL, ...) {
  grouped <- !is.null(stats::family(object)$gratia_grouped)
  if (!grouped || scale != "response") {
    if (!is.null(group) || !is.null(category) || !is.null(totals)) {
      stop("'group', 'category' and 'totals' require a grouped response on the response scale.",
        call. = FALSE)
    }
    return(NULL)
  }
  if (!is.null(marginalise)) {
    stop("Marginalisation is not supported for grouped responses.", call. = FALSE)
  }
  if (...length()) {
    stop("Additional prediction arguments in '...' are not supported for grouped responses.",
      call. = FALSE)
  }
  grouped_response_context(object, data, group, category, totals)
}

# Grouped response predictions combine rows, but each native predictor
# remains available separately on the link scale.
grouped_predictor_names <- function(family, native = NULL) {
  n <- family$nlp %||% 1L
  valid <- function(x) is.character(x) && is.null(dim(x)) && length(x) == n &&
    !anyNA(x) && all(nzchar(trimws(x))) && !anyDuplicated(x)
  labels <- family[["gratia_predictors"]]
  if (is.null(labels)) {
    if (valid(native)) return(unname(native))
    return(paste0("predictor", seq_len(n)))
  }
  if (!valid(labels)) {
    stop("The family field 'gratia_predictors' must give one unique, ",
      "non-empty name per linear predictor.", call. = FALSE)
  }
  unname(labels)
}

# The family names the quantity after combining all predictors in a group.
# Describing just the first native predictor would mislabel these results.
grouped_response_spec <- function(object, parameter) {
  definition <- switch(parameter,
    probability = "Probability of this category within its group",
    expectation = "Expected response for this row given its group",
    "Parameter for this row given its group")
  symbol <- switch(parameter, probability = "p", expectation = "E(Y)", NA_character_)
  list(package = "mgcv", family = family_type(object),
    parameterisation = "One response distributed jointly over the rows of each group",
    capabilities = list(natural_parameters = TRUE, predictors = TRUE, expectation = TRUE),
    expectation_condition = "Complete groups and any totals required by the family",
    parameters = parameter_description(parameter, symbol, definition,
      NA_integer_, source = "derived"))
}
