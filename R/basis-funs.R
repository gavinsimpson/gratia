#' Basis expansions for smooths
#'
#' Basis expansions from a definition of a smoother using the syntax of *mgcv*'s
#' smooths via [mgcv::s()]., [mgcv::te()], [mgcv::ti()], and [mgcv::t2()], or
#' directly from a fitted GAM(M).
#'
#' @param object a smooth specification, the result of a call to one of
#'   [mgcv::s()]., [mgcv::te()], [mgcv::ti()], or [mgcv::t2()], or a fitted
#'   GAM(M) model.
#' @param select character; select smooths in a fitted model
#' @param term `r lifecycle::badge("deprecated")` This argument has been
#'   renamed `select`
#' @param data a data frame containing the variables used in `smooth`.
#' @param n numeric; the number of points over the range of the covariate at
#'   which to evaluate a univariate smooth.
#' @param n_2d numeric; the number of points along each of the first two axes
#'   of a smooth surface, including surface panels of higher-dimensional smooths.
#'   The default is 50 in plotting and plot-preparation functions. If `NULL`,
#'   use `n` instead. Ignored when evaluation `data` are supplied. Factor levels
#'   are retained, and curves with only one continuous covariate use `n`.
#' @param n_3d numeric; the number of new observations to generate for the third
#'   dimension of a 3D smooth.
#' @param n_4d numeric; the number of new observations to generate for the
#'   dimensions higher than 2 (!) of a *k*D smooth (*k* >= 4). For example, if
#'   the smooth is a 4D smooth, each of dimensions 3 and 4 will get `n_4d`
#'   new observations.
#' @param knots a list or data frame with named components containing
#'   knots locations. Names must match the covariates for which the basis
#'   is required. See [mgcv::smoothCon()].
#' @param constraints logical; should identifiability constraints be applied to
#'   the smooth basis. See argument `absorb.cons` in [mgcv::smoothCon()].
#' @param at a data frame containing values of the smooth covariate(s) at which
#'   the basis should be evaluated.
#' @param diagonalize logical; if `TRUE`, reparameterises the smooth such that
#'   the associated penalty is an identity matrix. This has the effect of
#'   turning the last diagonal elements of the penalty to zero, which highlights
#'   the penalty null space.
#' @param coefficients numeric; vector of values for the coefficients of the
#'   basis functions.
#' @param unweighted logical; for fitted models, return basis functions without
#'   multiplying by fitted coefficients? The default, `FALSE`, returns the
#'   coefficient-weighted contributions. With `TRUE`, [draw()] shows the shared
#'   basis once for each factor-by set.
#' @param variables character; smooth covariates in plotting order. Supply every
#'   covariate exactly once. The first two define surface axes and the remaining
#'   covariates define conditioning facets. Selected smooths must have the same
#'   covariates. If `NULL`, use the usual smooth plotting order.
#' @param ... other arguments passed to [mgcv::smoothCon()].
#'
#' @inheritParams smooth_estimates
#'
#' @return A tibble with class `basis`. Its `plot_variables` attribute stores
#'   covariate orders by smooth label for subsequent plotting. When the basis
#'   is shared across factor levels, `factor_by_groups` records the smooth
#'   labels that [draw()] combines. The returned rows retain each level.
#'
#' @author Gavin L. Simpson
#'
#' @details
#' When evaluating a fitted smooth at explicit data, missing covariates required
#' by that smooth produce `NA` basis values. Missing values in other model
#' variables do not discard otherwise evaluable rows.
#' The covariate order chosen by `variables` also determines which automatically
#' generated axes use `n_2d`, `n_3d`, and `n_4d`. Supplied `data` or `at` values
#' are unchanged. Set a resolution argument to `NULL` to use `n` instead.
#'
#' @export
#'
#' @importFrom mgcv smoothCon
#' @importFrom dplyr bind_rows
#' @importFrom lifecycle deprecated is_present
#'
#' @examples
#' load_mgcv()
#' \dontshow{
#' op <- options(pillar.sigfig = 3, cli.unicode = FALSE)
#' }
#' df <- data_sim("eg4", n = 400, seed = 42)
#'
#' bf <- basis(s(x0), data = df)
#' bf <- basis(s(x2, by = fac, bs = "bs"), data = df, constraints = TRUE)
#' \dontshow{
#' options(op)
#' }
`basis` <- function(object, ...) {
  UseMethod("basis")
}

#' @export
#'
#' @rdname basis
#'
#' @importFrom purrr map in_parallel
#' @importFrom dplyr bind_rows
#' @importFrom stats coef
`basis.gam` <- function(
  object,
  select = NULL,
  term = deprecated(),
  data = NULL,
  n = 100,
  n_2d = 50,
  n_3d = 16,
  n_4d = 4,
  partial_match = FALSE,
  envir = NULL,
  ..., variables = NULL, unweighted = FALSE
) {
  if (!is.logical(unweighted) || length(unweighted) != 1L || is.na(unweighted)) {
    cli::cli_abort("`unweighted` must be TRUE or FALSE.")
  }
  model_name <- expr_label(substitute(object))
  object <- with_model_envir(object, envir)
  if (lifecycle::is_present(term)) {
    lifecycle::deprecate_warn("0.8.9.9", "basis(term)", "basis(select)")
    select <- term
  }
  # if particular smooths selected
  sms <- smooths(object) # vector of smooth labels - "s(x)"

  # select smooths
  select <-
    check_user_select_smooths(
      smooths = sms, select = select,
      partial_match = partial_match,
      model_name = model_name
    )
  ids <- which(select)
  object <- plan_smooth_variables(object, ids, variables = variables)

  # extract the mgcv.smooth objects
  smooths <- get_smooths_by_id(object, ids)

  # if user data supplied, check for and remove response
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      stop("'data', if supplied, must be a numeric vector or data frame.",
        call. = FALSE
      )
    }
    # Basis construction needs evaluated covariates for selected smooths only.
    for (sm in smooths) data <- prepare_smooth_data(object, sm, data)
  }

  if (isTRUE(requireNamespace("mirai", quietly = TRUE)) && 
    isTRUE(mirai::daemons_set())) {
    # parallel version
    bfuns <- map(
      seq_along(smooths),
      in_parallel(
        \(i) {
          tidy_basis_wrapper(
            i, ids = ids, data = data, smooths = smooths, model = object, n = n,
            n_2d = n_2d, n_3d = n_3d, n_4d = n_4d, offset = NULL,
            unweighted = unweighted
          )
        },
        ids = ids, data = data, smooths = smooths, object = object,
        n = n, n_2d = n_2d, n_3d = n_3d, n_4d = n_4d,
        unweighted = unweighted,
        tidy_basis_wrapper = tidy_basis_wrapper
      )
    )
  } else {
    # sequential version
    bfuns <- map(
      seq_along(smooths),
      tidy_basis_wrapper,
      ids = ids, data = data, smooths = smooths, model = object, n = n,
      n_2d = n_2d, n_3d = n_3d, n_4d = n_4d, offset = NULL,
      unweighted = unweighted
    )
  }

  bfuns <- bind_rows(bfuns)

  ## class this up
  class(bfuns) <- append(class(bfuns), c("basis"), after = 0L)
  attr(bfuns, "plot_variables") <- stats::setNames(
    lapply(ids, smooth_plot_variables, model = object), sms[ids]
  )
  if (unweighted) {
    attr(bfuns, "factor_by_groups") <- factor_by_basis_groups(smooths)
  }

  bfuns # return
}

#' @export
#' @rdname basis
`basis.scam` <- function(
  object,
  select = NULL,
  term = deprecated(),
  data = NULL,
  n = 100, n_2d = 50, n_3d = 16, n_4d = 4,
  partial_match = FALSE,
  ..., variables = NULL, unweighted = FALSE
) {
  if (lifecycle::is_present(term)) {
    lifecycle::deprecate_warn("0.8.9.9", "basis(term)", "basis(select)")
    select <- term
  }

  bfuns <- basis.gam(
    object, select = select, data = data, n = n,
    n_2d = n_2d, n_3d = n_3d, n_4d = n_4d, partial_match = partial_match,
    ..., variables = variables, unweighted = unweighted
  )
  bfuns
}

#' @export
#' @rdname basis
`basis.gamm` <- function(
  object,
  select = NULL,
  term = deprecated(),
  data = NULL,
  n = 100,
  n_2d = 50,
  n_3d = 16,
  n_4d = 4,
  partial_match = FALSE,
  ..., variables = NULL, unweighted = FALSE
) {
  if (lifecycle::is_present(term)) {
    lifecycle::deprecate_warn("0.8.9.9", "basis(term)", "basis(select)")
    select <- term
  }
  basis(object[["gam"]],
    select = select, data = data, n = n,
    n_2d = n_2d, n_3d = n_3d, n_4d = n_4d, partial_match = partial_match,
    ..., variables = variables, unweighted = unweighted
  )
}

#' @export
#' @rdname basis
`basis.gamm4` <- function(
  object,
  select = NULL,
  term = deprecated(),
  data = NULL,
  n = 100,
  n_2d = 50,
  n_3d = 16,
  n_4d = 4,
  partial_match = FALSE,
  ..., variables = NULL, unweighted = FALSE
) {
  if (lifecycle::is_present(term)) {
    lifecycle::deprecate_warn("0.8.9.9", "basis(term)", "basis(select)")
    select <- term
  }
  basis(gamm4_gam(object),
    select = select, data = data, n = n,
    n_2d = n_2d, n_3d = n_3d, n_4d = n_4d, partial_match = partial_match,
    ..., variables = variables, unweighted = unweighted
  )
}

# wrapper for calling tidy_basis
`tidy_basis_wrapper` <- function(
  i, smooths, ids, data = NULL, model, n = 100, n_2d = NULL, n_3d = NULL,
  n_4d = NULL, offset = NULL, unweighted = FALSE
) {
  # which coefs belong to this smooth
  take <- smooth_coef_indices(smooths[[i]])
  betas <- if (unweighted) NULL else coef(model)[take]
  if (is.null(data)) {
    data <- smooth_data(
      model, ids[i],
      n = n, n_2d = n_2d, n_3d = n_3d, n_4d = n_4d, offset = offset
    )
  }

  data <- prepare_smooth_data(model, smooths[[i]], data)
  attr(data, "gratia.evaluated") <- TRUE
  smooth <- smooths[[i]]
  if (!is.null(model$dinfo)) smooth <- discrete_smooth_order(smooth)
  tbl <- gratia::tidy_basis(
    smooth,
    at = data, coefs = betas, envir = model_envir(model)
  )

  ## return
  tbl
}

#' @export
#' @rdname basis
#' @importFrom stringr str_detect fixed
#' @importFrom purrr map
#' @importFrom dplyr bind_rows
#' @importFrom cli format_error
`basis.default` <- function(
  object,
  data,
  knots = NULL,
  constraints = FALSE,
  at = NULL,
  diagonalize = FALSE,
  coefficients = NULL,
  envir = NULL,
  ..., variables = NULL
) {
  # class of object and check for ".smooth.spec"
  cls <- class(object)
  if (str_detect(cls, "smooth.spec", negate = TRUE)) {
    stop("'object' doesn't appear to be a smooth created by {mgcv}.")
  }
  # A standalone smooth specification has no fitted formula environment.
  # Evaluate its covariates explicitly before passing them to mgcv.
  labels <- c(object$term, if (!identical(object$by, "NA")) object$by)
  data <- evaluate_terms(data, labels, model = NULL, envir = envir)
  ## call smoothCon to create the basis as specified in `x`
  sm <- smoothCon(object,
    data = data, knots = knots,
    absorb.cons = constraints,
    diagonal.penalty = diagonalize
  )

  ## sm will be a list, even if a single smooth, bc we could have multiple
  ## smoothers in case of factor `by` smooths.
  ## Need to walk the list and convert the design matrix `X` to a tidy form
  if (is.null(at)) {
    at <- data
  }
  bfuns <- map(sm, tidy_basis, data = data, at = at, envir = envir)

  ## rebind
  bfuns <- bind_rows(bfuns)
  orders <- lapply(sm, function(smooth) {
    order <- if (inherits(smooth, "fs.interaction")) {
      reorder_fs_smooth_terms(smooth)
    } else if (!is.null(smooth[["margin"]])) {
      reorder_tensor_smooth_terms(smooth)
    } else smooth_variable(smooth)
    order <- tensor_plot_variables(order, bfuns)
    resolved <- validate_plot_variables(variables, order)
    if (!is.null(variables)) validate_plot_variable_types(resolved, bfuns)
    if (inherits(smooth, "sos.smooth") &&
        !identical(unname(resolved), unname(order))) {
      cli::cli_abort("`variables` cannot reorder latitude and longitude in a spline on the sphere.")
    }
    resolved
  })

  # if coefficients not null, then weight the respective basis functions
  if (isFALSE(is.null(coefficients))) {
    # check we have enough coefs
    n_bfs <- length(unique(bfuns$.bf))
    n_coefs <- length(coefficients)
    if (isFALSE(identical(n_bfs, n_coefs))) {
      msg <- c(
        "Incorrect number of {.var coefficients} ",
        "x" =
          "Provided {n_coefs} coefficient{?s} for {n_bfs} basis function{?s}."
      )
      stop(format_error(msg), call. = FALSE)
    }
    # make a lookup
    bfs <- seq_len(n_coefs)
    lkp_up <- tibble(
      .bf = factor(bfs, levels = bfs),
      .coefficient = coefficients
    )

    bfuns <- bfuns |>
      left_join(
        lkp_up, by = join_by(".bf" == ".bf")
      ) |>
      mutate(
        .value = .data$.value * .data$.coefficient
      ) |>
      select(!c(".coefficient"))
  }

  ## class
  class(bfuns) <- c("basis", class(bfuns))

  ## store the basis definition as an attribute
  attr(bfuns, "smooth_object") <- deparse(substitute(object))
  attr(bfuns, "plot_variables") <- stats::setNames(
    orders, vapply(sm, smooth_label, character(1))
  )
  attr(bfuns, "factor_by_groups") <- factor_by_basis_groups(sm)

  ## return
  bfuns
}

# A factor-by construction repeats the same basis for each factor level.
# Keep the level-specific rows in basis(); only drawing combines these groups.
factor_by_basis_groups <- function(smooths) {
  groups <- lapply(smooths, function(sm) {
    if (!is_factor_by_smooth(sm)) return(NULL)
    if (by_variable(sm) %in% smooth_variable(sm)) return(NULL)
    label <- smooth_label(sm)
    level <- as.character(by_level(sm))
    if (!endsWith(label, level)) return(NULL)
    stats::setNames(substr(label, 1L, nchar(label) - nchar(level)), label)
  })
  unlist(groups, use.names = TRUE)
}

#' A tidy basis representation of a smooth object
#'
#' Takes an object of class `mgcv.smooth` and returns a tidy representation
#' of the basis.
#'
#' @param smooth a smooth object of or inheriting from class `"mgcv.smooth"`.
#'   Typically, such objects are returned as part of a fitted GAM or GAMM in
#'   the `$smooth` component of the model object or the `$gam$smooth` component
#'   if the model was fitted by [mgcv::gamm()] or [gamm4::gamm4()].
#' @param data a data frame containing the variables used in `smooth`.
#' @param at a data frame containing values of the smooth covariate(s) at which
#'   the basis should be evaluated.
#' @param coefs numeric; an optional vector of coefficients for the smooth
#' @inheritParams smooth_estimates
#' @param p_ident retained for compatibility. Fitted SCAM smooths use their
#'   stored coefficient constraints to match basis columns to coefficients.
#'
#' @return A tibble.
#' @author Gavin L. Simpson
#'
#' @importFrom tibble as_tibble add_column
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr bind_cols everything select matches
#'
#' @export
#'
#' @examples
#' load_mgcv()
#' \dontshow{
#' op <- options(pillar.sigfig = 3, cli.unicode = FALSE)
#' }
#' df <- data_sim("eg1", n = 400, seed = 42)
#'
#' # fit model
#' m <- gam(y ~ s(x0) + s(x1) + s(x2) + s(x3), data = df, method = "REML")
#'
#' # tidy representaition of a basis for a smooth definition
#' # extract the smooth
#' sm <- get_smooth(m, "s(x2)")
#' # get the tidy basis - need to pass where we want it to be evaluated
#' bf <- tidy_basis(sm, at = df)
#'
#' # can weight the basis by the model coefficients for this smooth
#' bf <- tidy_basis(sm, at = df, coefs = smooth_coefs(sm, model = m))
#' \dontshow{
#' options(op)
#' }
`tidy_basis` <- function(
  smooth,
  data = NULL,
  at = NULL,
  coefs = NULL,
  p_ident = NULL,
  envir = NULL
) {
  check_is_mgcv_smooth(smooth) # check `smooth` is of the correct type
  if (is_mgcv_smooth(smooth) && is.null(at)) {
    if (!is.null(data)) {
      warning(
        "'smooth' is an \"mgcv.smooth\" but you supplied 'data'\n",
        "'at' needs to be supplied; using 'data' as 'at'."
      )
      at <- data
    } else {
      stop("When 'smooth' is an \"mgcv.smooth\", 'at' must be supplied.")
    }
  }
  if (is.null(at)) {
    if (is.null(data)) {
      stop("One of 'data' or 'at' must be supplied.")
    }
    tbl <- smooth[["X"]] # extract the model matrix
  } else {
    at <- evaluate_terms(at, terms_in_smooth(smooth), model = NULL,
      envir = envir, evaluated = isTRUE(attr(at, "gratia.evaluated")))
    tbl <- predict_mat_rows(smooth, data = at)
    if (is_scam_smooth(smooth)) {
      tbl <- scam_smooth_matrix(smooth, tbl)
    }
    data <- at
    if (!is.null(coefs)) {
      stopifnot(identical(NCOL(tbl), length(coefs)))
      # weight the basis functions at supplied coefficients
      tbl <- sweep(tbl, MARGIN = 2, STATS = coefs, FUN = "*")
    }
  }
  nfun <- NCOL(tbl) # the number of basis functions
  colnames(tbl) <- seq_len(nfun)
  tbl <- as_tibble(tbl) # convert to tibbles
  data <- as_tibble(data)
  is_by_fac <- is_factor_by_smooth(smooth) # is this a factor by smooth?

  ## If we have a factor by smooth, the model matrix `X` contains 0 everywhere
  ##   that an observation is not from the level for the selected smooth.
  ## Here we filter out those observations from `X` and the `data`
  by_var <- NA_character_
  if (is_by_fac) {
    by_var <- by_variable(smooth)
    by_lev <- by_level(smooth)
    take <- is.na(data[[by_var]]) | data[[by_var]] == by_lev
    tbl <- tbl[take, ]
    data <- data[take, ]
  }

  ## Add the data to `tbl`; need it later for plotting etc, but only keep
  ##  the variables involved in this smooth
  sm_data <- data[, smooth_variable(smooth)]
  tbl <- bind_cols(tbl, sm_data)

  ## convert to long-form; select the first nfun cols to be gathered,
  ##   rest should be the variable(s) involved in the smooth
  tbl <- tbl |>
    pivot_longer(seq_len(nfun), names_to = ".bf", values_to = ".value") |>
    mutate(.bf = factor(.data[[".bf"]], levels = seq_len(nfun)))

  ## reorder cols so we have the basis function & value first, data last
  tbl <- select(tbl, matches(".bf"), matches(".value"), everything())

  ## Add on an identifier for the smooth
  tbl <- add_column(tbl, .smooth = smooth_label(smooth), .before = 1L)

  ## Need a column for by smooths; will be NA for most smooths
  if (is_by_smooth(smooth)) {
    ## If we have a factor by we need to store the factor. Not needed
    ##   for other by variable smooths.
    if (is_by_fac) {
      tbl <- add_column(
        tbl,
        {{ by_var }} := rep(by_level(smooth), nrow(tbl))
      )
      names(tbl)[NCOL(tbl)] <- by_var
    }
  }

  # add add on the by variable info
  tbl <- add_by_var_column(tbl, by_var = by_var)

  # add on the smooth type
  tbl <- add_smooth_type_column(tbl, sm_type = smooth_type(smooth))

  ## class this up
  class(tbl) <- append(class(tbl), gsub("\\.", "_", class(smooth)),
    after = 0L
  )

  ## return
  tbl
}
