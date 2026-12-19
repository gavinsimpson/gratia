#' @title Derivatives of estimated smooths via finite differences
#'
#' @param object an R object to compute derivatives for.
#' @param ... arguments passed to other methods.
#'
#' @author Gavin L. Simpson
#'
#' @export
`derivatives` <- function(object, ...) {
  UseMethod("derivatives")
}

#' @rdname derivatives
#' @export
`derivatives.default` <- function(object, ...) {
  ## want to bail with a useful error;
  ## see Jenny Bryan's Code Smells UseR 2018 talk: rstd.io/code-smells
  stop("Don't know how to calculate derivatives for <",
    class(object)[[1L]], ">",
    call. = FALSE
  ) # don't show the call, simpler error
}

#' @rdname derivatives
#'
#' @export
`derivatives.gamm` <- function(object, ...) {
  derivatives(object[["gam"]], ...)
}

#' @param select character; select which smooth's posterior to draw from.
#'   The default (`NULL`) means the posteriors of all smooths in `model`
#'   will be sampled from. If supplied, a character vector of requested terms.
#'   Can be a partial match to a smooth term; see argument `partial_match`
#'   below.
#' @param term `r lifecycle::badge("deprecated")` Use `select` instead.
#' @param data a data frame containing the values of the model covariates
#'   at which to evaluate the first derivatives of the smooths.
#' @param order numeric; the order of derivative.
#' @param type character; the type of finite difference used. One of
#'   `"forward"`, `"backward"`, or `"central"`.
#' @param n numeric; the number of points to evaluate the derivative at.
#' @param eps a positive finite number giving the absolute finite-difference
#'   step, or `NULL` (the default) to choose it automatically. The automatic
#'   step is the fitted range of the differentiation coordinate multiplied by
#'   `.Machine$double.eps^(1 / (order + p))`, where `p = 2` for central
#'   differences and `p = 1` for forward or backward differences. A constant
#'   coordinate uses its absolute value (or one if zero) instead of its range.
#'   The step is rounded upwards and bounded below so that adding it to the
#'   coordinates produces a representable change. Stored transformed values
#'   or raw covariate summaries supply the range; supplied `data` are used if
#'   neither is available. This is a scale-aware heuristic, not an error bound;
#'   unusual function scales or domain boundaries may require explicit `eps`.
#'   For first central differences the two points are separated by `eps`;
#'   for second central differences they are each `eps` from the target.
#' @param interval character; the type of interval to compute. One of
#'   `"confidence"` for point-wise intervals, or `"simultaneous"` for
#'   simultaneous intervals.
#' @inheritParams smooth_estimates
#' @param interval_method character; use stored [mgcv::scasm()] bootstrap draws for
#'   pointwise intervals with `"auto"` (the default), or explicitly select
#'   `"gaussian"` or `"bootstrap"`. Bootstrap simultaneous bands are unavailable.
#' @param n_sim integer; the number of simulations used in computing the
#'   simultaneous intervals.
#' @param level numeric; `0 < level < 1`; the confidence level of the
#'   point-wise or simultaneous interval. The default is `0.95` for a 95%
#'   interval.
#' @param unconditional logical; use smoothness selection-corrected Bayesian
#'   covariance matrix?
#' @param frequentist logical; use the frequentist covariance matrix?
#' @param offset numeric; a value to use for any offset term
#' @param ncores number of cores for generating random variables from a
#'   multivariate normal distribution. Passed to [mvnfast::rmvn()].
#'   Parallelisation will take place only if OpenMP is supported (but appears
#'   to work on Windows with current `R`).
#' @param partial_match logical; should smooths be selected by partial matches
#'   with `term`? If `TRUE`, `term` can only be a single string to match
#'   against.
#' @param newdata Deprecated: use `data` instead.
#'
#' @note `derivatives()` will ignore any random effect smooths it encounters in
#'   `object`.
#'
#' @export
#'
#' @importFrom dplyr filter relocate
#' @importFrom tidyselect last_col
#' @importFrom lifecycle deprecated is_present
#' @importFrom vctrs vec_slice
#' @importFrom cli cli_abort cli_alert_info
#'
#' @rdname derivatives
#'
#' @return A tibble, currently with the following variables:
#' * `.smooth`: the smooth each row refers to,
#' * `.by`: the name of any factor by variable involved in the smooth,
#' * `.fs`: the name of any random factor variable involved in the smooth,
#' * `.derivative`: the estimated derivative,
#' * `.se`: the standard error of the estimated derivative,
#' * `.crit`: the critical value such that `.derivative` ± `(.crit * .se)` gives
#'   the upper and lower bounds of the requested confidence or simultaneous
#'   interval (given `level`); `NA` for bootstrap limits,
#' * `.lower_ci`: the lower bound of the confidence or simultaneous interval,
#' * `.upper_ci`: the upper bound of the confidence or simultaneous interval.
#' * plus one or more columns of data containing the values of covariates at
#'   which the derivative was evaluated.
#'
#' @param envir optional environment for functions and constants in model
#'   expressions; see [smooth_estimates()].
#' @param wrt differentiation coordinate: `"smooth"` (the default) uses the
#'   smooth expression, such as `log(x)`; `"covariate"` uses a raw covariate,
#'   such as `x`, and reevaluates expressions at each finite-difference point.
#' @param focal name of the differentiation coordinate, or a vector with one
#'   name per selected smooth. For raw-covariate derivatives it must be supplied
#'   when a smooth depends on multiple raw inputs. A single name can be used
#'   for all selected univariate smooths.
#'
#' @seealso [difference_smooths()] to compute derivatives of differences
#'   between factor-by smooths with `order = 1` or `order = 2`.
#'
#' @section Parallel calculation:
#' With mirai and carrier installed, configure workers with
#' [mirai::daemons()] to distribute calculations across selected smooths.
#' [difference_smooths()] distributes factor-level comparisons instead.
#' Without configured workers, or with only one calculation, evaluation is
#' serial. These functions leave the caller's worker pool running.
#'
#' Model selection, evaluation of model expressions and random draws are
#' prepared in the caller. Workers receive the coordinates and coefficient
#' columns needed for their calculation. Custom prediction methods are evaluated
#' in the caller, including custom tensor margins and factor-smooth bases;
#' workers receive their prediction matrices. Simulated simultaneous intervals
#' use the same joint coefficient draws for all selected smooths or comparisons.
#' Each smooth or comparison still has its own critical value. With the same
#' seed, results are independent of selection order and the number of workers.
#' `derivatives()` uses [base::set.seed()]. The other functions also accept `seed`,
#' which restores the caller's random number state on exit.
#'
#' [smooth_samples()] draws coefficients jointly once, then reuses those draws
#' for every smooth, preserving dependence and chain identities. Sampling
#' finishes before smooth calculations start, so MH chains and smooth workers
#' are not nested. Sampling thread controls keep their existing meanings.
#' Workers use their configured BLAS thread settings; when using a threaded
#' BLAS, limit its threads before starting daemons to avoid competing threads.
#'
#' Parallel work is most useful for expensive bases or interval calculations.
#' Small grids can be slower because of transfer and scheduling costs. Large
#' grids and many draws also require memory for worker inputs and returned
#' results, in addition to the final output.
#'
#' @examples
#'
#' load_mgcv()
#' \dontshow{
#' op <- options(pillar.sigfig = 3, cli.unicode = FALSE)
#' }
#' dat <- data_sim("eg1", n = 400, dist = "normal", scale = 2, seed = 42)
#' mod <- gam(y ~ s(x0) + s(x1) + s(x2) + s(x3), data = dat, method = "REML")
#'
#' ## first derivatives of all smooths using central finite differences
#' derivatives(mod, type = "central")
#'
#' \donttest{
#' if (requireNamespace("mirai", quietly = TRUE) &&
#'     requireNamespace("carrier", quietly = TRUE)) {
#'   library("mirai")
#'   library("gratia")
#'   local({
#'     mirai::daemons(2)
#'     on.exit(mirai::daemons(0))
#'     derivatives(mod, type = "central")
#'   })
#' }
#' }
#'
#' ## derivatives for a selected smooth
#' derivatives(mod, type = "central", select = "s(x1)")
#' ## or via a partial match
#' derivatives(mod, type = "central", select = "x1", partial_match = TRUE)
#' \dontshow{
#' options(op)
#' }
`derivatives.gam` <- function(
  object,
  select = NULL,
  term = deprecated(),
  data = newdata,
  order = 1L,
  type = c("forward", "backward", "central"),
  n = 100,
  eps = NULL,
  interval = c("confidence", "simultaneous"),
  n_sim = 10000,
  level = 0.95,
  unconditional = FALSE,
  frequentist = FALSE,
  offset = NULL,
  ncores = 1,
  partial_match = FALSE,
  ...,
  newdata = NULL, envir = NULL, wrt = c("smooth", "covariate"),
  focal = NULL, interval_method = c("auto", "gaussian", "bootstrap"),
  simultaneous_method = c('simulation', 'tube'),
  simultaneous_domain = NULL, tube_control = list()
) {
  check_interval_level(level, "level", ...names())
  object_name <- deparse(substitute(object))
  object <- with_model_envir(object, envir)
  wrt <- match.arg(wrt)
  if (lifecycle::is_present(term)) {
    lifecycle::deprecate_warn("0.8.9.9", "derivatives(term)",
      "derivativess(select)")
    select <- term
  }
  ## handle term
  smooth_ids <- if (!is.null(select)) {
    ## which smooths match 'term'
    sms <- check_user_select_smooths(smooths(object), select,
      partial_match = partial_match
    )
    ## need to skip random effect smooths
    take <- vapply(object$smooth[sms], smooth_type, character(1)) %in%
      "Random effect"
    sms[which(sms)[take]] <- FALSE
    which(sms)
  } else {
    s <- seq_len(n_smooths(object))
    ## need to skip random effect smooths
    take <- vapply(
      object$smooth, smooth_type,
      character(1)
    ) %in% "Random effect"
    s[!take]
  }

  ## handle type
  type <- match.arg(type)

  ## handle order
  if (!order %in% c(1L, 2L)) {
    stop("Only 1st or 2nd derivatives are supported: `order %in% c(1,2)`")
  }

  if (!is.null(newdata)) {
    newdata_deprecated()
  }

  ## handle data
  need_data <- FALSE
  if (is.null(data)) {
    need_data <- TRUE
  }

  ## handle interval
  interval <- match.arg(interval)
  interval_method <- scasm_interval_method(object, interval_method, interval)
  simultaneous_method <- resolve_simultaneous_method(simultaneous_method, interval,
    simultaneous_domain, tube_control)
  if (simultaneous_method == 'tube') tube_check_model(object, interval_method)

  # we only do derivatives with this function for univariate smooths
  # check the dimensionality here, drop any sm with dim > 1,
  # display a message if we drop any, throw error if we can't do anything
  sm_dims <- vapply(
    get_smooths_by_id(object, smooth_ids),
    FUN = smooth_dim,
    FUN.VALUE = numeric(1L)
  )
  not_multivar <- c("sz.interaction")
  sm_class <- vapply(
    get_smooths_by_id(object, smooth_ids),
    FUN = \(x) inherits(x, not_multivar),
    FUN.VALUE = logical(1L)
  )
  chk_multivar <- (sm_dims > 1L) & (!sm_class)
  if (any(chk_multivar)) {
    if (all(chk_multivar)) {
      cli_abort(
        c(
          "Can't compute derivatives for any smooths in {.var {object_name}}.",
          "x" = "All smooths are either random effects or multivariate",
          "!" = "See {.fun partial_derivatives} for one solution for multivariate smooths."
        )
      )
    } else {
      sm_labs <- vapply(
        get_smooths_by_id(object, smooth_ids),
        FUN = smooth_label,
        FUN.VALUE = character(1L)
      )
      sm_labs <- sm_labs[chk_multivar]
      cli_alert_info("Can't compute derivatives of multivariate smooths")
      cli_alert_info("Ignoring: {.val {sm_labs}}")
      cli_alert_info(
        "See {.fun partial_derivatives} for a solution."
      )
    }
  }

  # filter out more smooths that we can't handle
  smooth_ids <- smooth_ids[!chk_multivar]

  ## get the required covariance matrix
  Vb <- get_vcov(object,
    unconditional = unconditional,
    frequentist = frequentist
  )
  ## extract model coefs
  betas <- coef(object)

  ## how many smooths need working on
  ns <- length(smooth_ids)
  tasks <- vector(mode = "list", length = ns)

  ## Prepare coordinates and random draws in term order before dispatch.
  for (i in seq_along(smooth_ids)) {
    sm <- get_smooths_by_id(object, id = smooth_ids[[i]])[[1]]
    focal_i <- derivative_focal(object, sm,
      if (is.null(focal)) NULL else focal[[if (length(focal) == 1L) 1L else i]], wrt)
    if (simultaneous_method == 'tube' && !identical(focal_i, sm$term)) {
      cli::cli_abort("Tube derivative bands currently differentiate on the smooth coordinate; use wrt = 'smooth' or simulation.")
    }
    h <- derivative_step(object, focal_i, data, eps, order, type)
    # Prepare coordinates once, then recompute raw transformations per step.
    newd <- if (need_data) {
      smooth_derivative_data(object, sm, n, focal_i, wrt, order, type, h)
    } else data
    newd <- prepare_smooth_data(object, sm, newd)
    if (is_factor_by_smooth(sm)) {
      newd <- vec_slice(newd, is.na(newd[[sm$by]]) | newd[[sm$by]] == by_level(sm))
    }
    tasks[[i]] <- prepare_derivative_task(object, sm, newd, focal_i,
      wrt, type, order, h, betas, Vb, interval, interval_method, level,
      n_sim, ncores, simultaneous_method = simultaneous_method)
  }
  result <- smooth_task_map(tasks, "calculate_smooth_derivative")
  tube_records <- NULL
  if (interval == 'simultaneous' && simultaneous_method == 'tube') {
    result <- tube_derivative_intervals(result, tasks, object, level,
      simultaneous_domain, tube_control)
    tube_records <- attr(result, 'tube_records')
  } else if (interval == "simultaneous") {
    result <- smooth_interval_map(result, lapply(tasks, function(x) smooth_coef_indices(x$sm)),
      Vb, level, n_sim, ncores, estimate = ".derivative", critical = TRUE)
  }

  ## results in a list of tibbles that we need to bind row-wise
  result <- bind_rows(result)

  ## reorder the columns
  result <- result |>
    relocate(any_of(c(
      ".smooth", ".var", ".by", ".fs",
      ".derivative", ".se", ".crit", ".lower_ci", ".upper_ci"
    )), .before = 1) # |>
  # relocate(all_of(c(".derivative", ".se", ".crit", ".lower_ci",
  #    ".upper_ci")), .after = last_col())

  attr(result, "wrt") <- wrt
  attr(result, "interval_info") <- scasm_interval_info(object, interval_method, interval, level)
  if (simultaneous_method == 'tube') {
    attr(result, 'interval_info') <- c(attr(result, 'interval_info'),
      tube_info(tube_records, 'smooth', unconditional, frequentist))
  }
  class(result) <- c("derivatives", class(result)) # add class
  result # return
}

#' @importFrom tibble add_column
`derivative_pointwise_int` <- function(x, level, distrib = c("normal", "t"),
                                       df) {
  distrib <- match.arg(distrib)
  crit <- if (distrib == "normal") {
    coverage_normal(level = level)
  } else {
    coverage_t(level = level, df = df)
  }
  adj <- (crit * x[[".se"]])
  derivative <- add_column(x,
    .crit = rep(crit, nrow(x)),
    .lower_ci = x[[".derivative"]] - adj,
    .upper_ci = x[[".derivative"]] + adj
  )
  derivative
}

#' @importFrom tibble add_column
#' @importFrom stats quantile
#' @importFrom mvnfast rmvn
`derivative_simultaneous_int` <- function(x, Xi, level, Vb, n_sim, ncores) {
  intervals <- simultaneous_intervals(
    estimate = x[[".derivative"]], se = x[[".se"]], X = Xi, V = Vb,
    level = level, n_sim = n_sim, n_cores = ncores
  )
  crit <- rep(intervals$critical, nrow(x))
  crit[is.na(intervals$lower)] <- NA_real_
  add_column(x,
    .crit = crit,
    .lower_ci = intervals$lower,
    .upper_ci = intervals$upper
  )
}

## fd is a list of predicted values returned by the various foo_finite_diffX
## functions below
`finite_difference` <- function(fd, order, type, eps) {
  if (isTRUE(order == 1L)) {
    xf <- fd[["xf"]]
    xb <- fd[["xb"]]
    X <- (xf - xb) / eps
  } else {
    xf <- fd[["xf"]]
    xb <- fd[["xb"]]
    x <- fd[["x"]]
    X <- switch(type,
      forward  = (xb - (2 * xf) + x) / eps^2,
      backward = (x - (2 * xf) + xb) / eps^2,
      central  = (xf - (2 * x) + xb) / eps^2
    )
  }

  X
}

#' @importFrom rlang eval_tidy parse_expr
#' @importFrom tibble tibble
`compute_derivative` <- function(
    sm, lpmatrix, betas, Vb, data,
    focal = NULL) {
  sm_var <- smooth_variable(sm)
  if (!is.null(focal)) {
    # fix the focal variable
    sm_var <- focal
  }
  by_var <- by_variable(sm)
  ## handle fs smooths
  fs_var <- NULL
  if (is_fs_smooth(sm)) {
    fs_var <- smooth_variable(sm)[-1L]
    sm_var <- sm_var[1L]
  }
  ## handle sz smooths
  if (is_sz_smooth(sm)) {
    fs_var <- sm$fterm
    sm_var <- sm_var[!sm_var %in% fs_var]
  }
  sm_lab <- smooth_label(sm)
  want <- grep(sm_lab, colnames(lpmatrix), fixed = TRUE)
  Xi <- lpmatrix * 0 # zero out the Xp matrix
  Xi[, want] <- lpmatrix[, want] # copy bits of Xp we need
  d <- drop(Xi %*% betas) # estimate derivative
  # Known soap-film boundary values contribute to the estimate, but have no
  # fitted coefficients and therefore add no coefficient uncertainty.
  offset <- attr(lpmatrix, "offset", exact = TRUE)
  if (!is.null(offset)) d <- d + offset
  se <- rowSums(Xi %*% Vb * Xi)^0.5 # standard errors
  ## build return tibble
  deriv <- tibble(
    .smooth = rep(sm_lab, length(d)),
    # .var = rep(sm_var, length(d)),
    {{ sm_var }} := data[[sm_var]],
    # .data = eval_tidy(parse_expr(sm_var), data = data),
    .derivative = d,
    .se = se
  )
  fs_var <- if (is.null(fs_var)) {
    rep(NA_character_, nrow(deriv))
  } else {
    for (i in seq_along(fs_var)) {
      add_var <- fs_var[i]
      deriv <- add_column(
        deriv, {{ add_var }} := data[[add_var]],
        .after = 2L
      )
    }
    rep(paste(fs_var, collapse = ":"), nrow(deriv))
  }
  deriv <- add_column(deriv, .fs = fs_var, .after = 2L)

  by_var <- if (by_var == "NA") {
    rep(NA_character_, nrow(deriv))
  } else {
    deriv <- add_column(deriv, {{ by_var }} := data[[by_var]],
      .after = 2L
    )
    rep(by_var, nrow(deriv))
  }
  deriv <- add_column(deriv, .by = by_var, .after = 2L)
  result <- list(deriv = deriv, Xi = Xi)
  result
}

`finite_diff_lpmatrix` <- function(
    object, type, order, data = NULL, h = 1e-7,
    focal = NULL) {
  result <- if (order == 1L) {
    switch(type,
      forward  = forward_finite_diff1(object, data, h, focal = focal),
      backward = backward_finite_diff1(object, data, h, focal = focal),
      central  = central_finite_diff1(object, data, h, focal = focal)
    )
  } else {
    switch(type,
      forward  = forward_finite_diff2(object, data, h, focal = focal),
      backward = backward_finite_diff2(object, data, h, focal = focal),
      central  = central_finite_diff2(object, data, h, focal = focal)
    )
  }

  result
}

`forward_finite_diff1` <- function(model, data, h = 1e-7, focal = NULL) {
  ## need to exclude anything not numeric (from R's point of view)
  ## negate result as TRUE == numeric and we want opposite
  ind <- !is_numeric_var(data) # exclude non numerics
  if (all(ind)) {
    stop("Can't compute finite differences for all non-numeric data.")
  }

  ## create data2 as data + h - negate ind as TRUE == numeric
  data2 <- shift_values(data, h = h, i = ind, FUN = `+`, focal = focal)

  ## predict for x
  x0 <- predict(model, data, type = "lpmatrix")

  ## predict for x + h
  x1 <- predict(model, data2, type = "lpmatrix")

  list(xf = x1, xb = x0)
}

`backward_finite_diff1` <- function(model, data, h = 1e-7, focal = NULL) {
  ## need to exclude anything not numeric (from R's point of view)
  ## negate result as TRUE == numeric and we want opposite
  ind <- !is_numeric_var(data) # exclude non numerics
  if (all(ind)) {
    stop("Can't compute finite differences for all non-numeric data.")
  }

  ## create data2 as data - h
  data2 <- shift_values(data, h = h, i = ind, FUN = `-`, focal = focal)

  ## predict for x
  x0 <- predict(model, data, type = "lpmatrix")

  ## predict for x - h
  x1 <- predict(model, data2, type = "lpmatrix")

  list(xf = x0, xb = x1) # intentionally flipped order
}

`central_finite_diff1` <- function(model, data, h = 1e-7, focal = NULL) {
  ## need to exclude anything not numeric (from R's point of view)
  ## negate result as TRUE == numeric and we want opposite
  ind <- !is_numeric_var(data) # exclude non numerics
  if (all(ind)) {
    stop("Can't compute finite differences for all non-numeric data.")
  }

  ## create data as data + 0.5h
  data1 <- shift_values(data, h = h / 2, i = ind, FUN = `+`, focal = focal)
  ## create data2 as data - 0.5h
  data2 <- shift_values(data, h = h / 2, i = ind, FUN = `-`, focal = focal)

  ## predict for x + 0.5h
  x0 <- predict(model, data1, type = "lpmatrix")

  ## predict for x - 0.5h
  x1 <- predict(model, data2, type = "lpmatrix")

  list(xf = x0, xb = x1)
}

`forward_finite_diff2` <- function(model, data, h = 1e-7, focal = NULL) {
  ## need to exclude anything not numeric (from R's point of view)
  ## negate result as TRUE == numeric and we want opposite
  ind <- !is_numeric_var(data) # exclude non numerics
  if (all(ind)) {
    stop("Can't compute finite differences for all non-numeric data.")
  }

  ## create data as data + h
  data1 <- shift_values(data, h = h, i = ind, FUN = `+`, focal = focal)
  ## create data2 as data + 2h
  data2 <- shift_values(data, h = 2 * h, i = ind, FUN = `+`, focal = focal)

  ## predict for x + h
  x0 <- predict(model, data1, type = "lpmatrix")

  ## predict for x + 2h
  x1 <- predict(model, data2, type = "lpmatrix")

  ## predict for x
  x2 <- predict(model, data, type = "lpmatrix")

  list(xf = x0, xb = x1, x = x2)
}

`backward_finite_diff2` <- function(model, data, h = 1e-7, focal = NULL) {
  ## need to exclude anything not numeric (from R's point of view)
  ## negate result as TRUE == numeric and we want opposite
  ind <- !is_numeric_var(data) # exclude non numerics
  if (all(ind)) {
    stop("Can't compute finite differences for all non-numeric data.")
  }

  ## create data as data - h
  data1 <- shift_values(data, h = h, i = ind, FUN = `-`, focal = focal)
  ## create data2 as data - 2h
  data2 <- shift_values(data, h = 2 * h, i = ind, FUN = `-`, focal = focal)

  ## predict for x - h
  x0 <- predict(model, data1, type = "lpmatrix")

  ## predict for x - 2h
  x1 <- predict(model, data2, type = "lpmatrix")

  ## predict for x
  x2 <- predict(model, data, type = "lpmatrix")

  list(xf = x0, xb = x1, x = x2)
}

`central_finite_diff2` <- function(model, data, h = 1e-7, focal = NULL) {
  ## need to exclude anything not numeric (from R's point of view)
  ## negate result as TRUE == numeric and we want opposite
  ind <- !is_numeric_var(data) # exclude non numerics
  if (all(ind)) {
    stop("Can't compute finite differences for all non-numeric data.")
  }

  ## create data as data + h
  data1 <- shift_values(data, h = h, i = ind, FUN = `+`, focal = focal)
  ## create data2 as data - h
  data2 <- shift_values(data, h = h, i = ind, FUN = `-`, focal = focal)

  ## predict for x + h
  x0 <- predict(model, data1, type = "lpmatrix")

  ## predict for x - h
  x1 <- predict(model, data2, type = "lpmatrix")

  ## predict for x
  x2 <- predict(model, data, type = "lpmatrix")

  list(xf = x0, xb = x1, x = x2)
}

#' @importFrom dplyr bind_cols setdiff
#' @importFrom tibble as_tibble
#' @importFrom rlang exec !!!
#' @importFrom tidyr expand_grid
#' @importFrom stringr str_detect
`derivative_data` <- function(model, id, n, offset = NULL,
                              order = NULL, type = NULL, eps = NULL,
                              focal = NULL) {
  mf <- model.frame(model) # model.frame used to fit model

  ## remove response
  respvar <- attr(model$terms, "response")
  if (!identical(respvar, 0)) {
    mf <- mf[, -respvar, drop = FALSE]
  }

  # remove offset() var; model.frame returns both `offset(foo(var))` & `var`,
  # so we can just remove the former, but we also want to set the offset
  # variable `var` to something constant. FIXME - think this should be 0
  if (is.null(offset)) {
    offset <- 1L
  }
  mf <- fix_offset(model, mf, offset_val = offset)
  ff <- vapply(mf, is.factor, logical(1L)) # which, if any, are factors vars

  ## need a list of terms used in current smooth
  sm <- get_smooths_by_id(model, id)[[1L]]
  smooth_vars <- unique(smooth_variable(sm))

  ## list of model terms (variable names); extract these from `var.summary`
  ## because model.frame() on a gamm() contains extraneous variables, related
  ## to the mixed model form for lme()
  all_m_vars <- m_vars <- model_vars(model)
  # want <- str_detect(smooth_vars, m_vars)
  want <- m_vars %in% smooth_vars
  m_vars <- m_vars[want]

  # now get rid of all but the focal variable *if set* in m_vars
  if (!is.null(focal)) {
    m_vars <- m_vars[str_detect(focal, m_vars)]
  }

  ## Handle special smooths, like 'fs', which involves a factor
  fs_var <- NULL
  if (is_fs_smooth(sm)) {
    ## second element of smooth_var will be a factor
    fs_var <- smooth_vars[ff]
    smooth_vars <- smooth_vars[!ff]
  }
  ## is smooth a factor by? If it is, extract the by variable
  by_var <- if (is_factor_by_smooth(sm)) {
    by_variable(sm)
  } else {
    NULL
  }
  used_vars <- unique(c(m_vars, by_var, fs_var))

  ## generate covariate values for the smooth
  ## This handles terms of the form log(conc)
  newlist <- deriv_ref_data(m_vars,
    model = model, n = n, order = order,
    type = type, eps = eps
  )
  ## handle fs smooths? --- handled by the above now automagically

  ## handle factor by --- FIXME: what about numeric by?
  if (!is.null(by_var)) {
    ## ordered or simple factor? Grab class as a function to apply below
    FUN <- match.fun(data.class(mf[[by_var]]))
    ## extract levels of factor by var,
    levs <- levels(mf[[by_var]])
    ## coerce level for this smooth to correct factor type with FUN
    ##   return as a list with the correct names
    newfac <- setNames(list(FUN(by_level(sm), levels = levs)), by_var)
    ## append this list to the list of new smooth covariate values
    newlist <- append(newlist, newfac)
  }

  data <- expand_grid(!!!{
    newlist
  }) # actually compute expand.grid-alike

  ## need to provide single values for all other covariates in data
  unused_vars <- dplyr::setdiff(all_m_vars, used_vars)
  ## only processed unusaed_vars if length() > 0L
  if (length(unused_vars) > 0L) {
    unused_summ <- model[["var.summary"]][unused_vars]
    # FIXME: put this in utils.R with a better name!
    # this basically just reps the data (scalar) for the closest observation
    # to the median over all observations
    `rep_fun` <- function(x, n) {
      ## if `x` isn't a factor, select the second element of `x` which
      ## is the value of the observation in the data closest to median
      ## of set of observations in data used to fit the model.
      if (!is.factor(x)) {
        x <- x[2L]
      }
      ## repeat `x` as many times as is needed
      rep(x, times = n)
    }
    n_new <- NROW(data)
    unused_data <- as_tibble(lapply(unused_summ, FUN = rep_fun, n = n_new))
    ## add unnused_data to data so we're ready to predict
    data <- bind_cols(data, unused_data)
  }

  data <- data[, all_m_vars, drop = FALSE] # re-arrange
  data
}

`deriv_ref_data` <- function(vars, model, n, order, type, eps) {
  var_sum <- model[["var.summary"]][vars]
  l <- map(var_sum, expand_ref_data,
    n = n, order = order, type = type, eps = eps
  )
  l
}

`expand_ref_data` <- function(x, n, order, type, eps = 0) {
  if (is.factor(x) || is.character(x)) {
    out <- factor(levels(x), levels = levels(x))
  } else {
    out <- seq_min_max_eps(x[c(1, 3)],
      n = n, eps = eps, order = order, type = type
    )
  }
  out
}

#' @title Partial derivatives of estimated multivariate smooths via finite
#' differences
#'
#' @param object an R object to compute derivatives for.
#' @param ... arguments passed to other methods.
#'
#' @author Gavin L. Simpson
#'
#' @export
`partial_derivatives` <- function(object, ...) {
  UseMethod("partial_derivatives")
}

#' @rdname partial_derivatives
#' @export
`partial_derivatives.default` <- function(object, ...) {
  ## want to bail with a useful error;
  ## see Jenny Bryan's Code Smells UseR 2018 talk: rstd.io/code-smells
  stop("Don't know how to calculate partial derivatives for <",
    class(object)[[1L]], ">",
    call. = FALSE
  ) # don't show the call, simpler error
}

#' @rdname partial_derivatives
#'
#' @export
`partial_derivatives.gamm` <- function(object, ...) {
  partial_derivatives(object[["gam"]], ...)
}

#' @param select character; vector of one or more smooth terms for which
#'   derivatives are required. If missing, derivatives for all smooth terms
#'   will be returned. Can be a partial match to a smooth term; see argument
#'   `partial_match` below.
#' @param term `r lifecycle::badge("deprecated")` Use `select` instead.
#' @param focal character; name of the focal variable. The partial derivative
#'   of the estimated smooth with respect to this variable will be returned.
#'   All other variables involved in the smooth will be held at constant. This
#'   can be missing if supplying `data`, in which case, the focal variable will
#'   be identified as the one variable that is not constant.
#' @param data a data frame containing the values of the model covariates
#'   at which to evaluate the first derivatives of the smooths. If supplied,
#'   all but one variable must be held at a constant value.
#' @param order numeric; the order of derivative.
#' @param type character; the type of finite difference used. One of
#'   `"forward"`, `"backward"`, or `"central"`.
#' @param n numeric; the number of points to evaluate the derivative at.
#' @param interval character; the type of interval to compute. One of
#'   `"confidence"` for point-wise intervals, or `"simultaneous"` for
#'   simultaneous intervals.
#' @param interval_method character; use stored [mgcv::scasm()] bootstrap draws for
#'   pointwise intervals with `"auto"` (the default), or explicitly select
#'   `"gaussian"` or `"bootstrap"`. Bootstrap simultaneous bands are unavailable.
#' @param n_sim integer; the number of simulations used in computing the
#'   simultaneous intervals.
#' @param level numeric; `0 < level < 1`; the confidence level of the
#'   point-wise or simultaneous interval. The default is `0.95` for a 95%
#'   interval.
#' @param unconditional logical; use smoothness selection-corrected Bayesian
#'   covariance matrix?
#' @param frequentist logical; use the frequentist covariance matrix?
#' @param offset numeric; a value to use for any offset term
#' @param ncores number of cores for generating random variables from a
#'   multivariate normal distribution. Passed to [mvnfast::rmvn()].
#'   Parallelisation will take place only if OpenMP is supported (but appears
#'   to work on Windows with current `R`).
#' @param partial_match logical; should smooths be selected by partial matches
#'   with `term`? If `TRUE`, `term` can only be a single string to match
#'   against.
#' @param seed numeric; RNG seed to use.
#' @param newdata Deprecated: use `data` instead.
#'
#' @note `partial_derivatives()` will ignore any random effect smooths it
#'   encounters in `object`.
#'   For soap-film smooths with known boundary values, derivatives include the
#'   fixed boundary contribution. This shifts the estimates and interval limits
#'   without adding uncertainty from fitted coefficients.
#'
#' @seealso [difference_smooths()] with `order > 0` and `focal` to compute
#'   partial derivatives of differences across full smooth surfaces.
#'
#' @export
#'
#' @importFrom dplyr filter relocate
#' @importFrom tidyselect last_col
#' @importFrom lifecycle deprecated is_present
#' @importFrom vctrs vec_slice
#' @importFrom cli cli_alert_warning cli_abort
#'
#' @rdname partial_derivatives
#'
#' @return A tibble, currently with the following variables:
#' * `.smooth`: the smooth each row refers to,
#' * `.partial_deriv`: the estimated partial derivative,
#' * `.se`: the standard error of the estimated partial derivative,
#' * `.crit`: the critical value such that `derivative` ± `(crit * se)` gives
#'   the upper and lower bounds of the requested confidence or simultaneous
#'   interval (given `level`); `NA` for bootstrap limits,
#' * `.lower_ci`: the lower bound of the confidence or simultaneous interval,
#' * `.upper_ci`: the upper bound of the confidence or simultaneous interval.
#'
#' @inheritParams derivatives
#' @inheritSection derivatives Parallel calculation
#'
#' @examples
#' load_mgcv()
#' # Simulate a smooth surface with Gaussian noise and fit a tensor-product smooth
#' df <- data_sim("eg2", n = 400, scale = 0.1, seed = 42)
#' m <- gam(y ~ te(x, z, k = c(7, 7)), data = df, method = "REML")
#'
#' # Estimate change along x while holding z at 0.4
#' ds <- data_slice(m, x = evenly(x, n = 100), z = 0.4)
#' pd_x <- partial_derivatives(m, data = ds, type = "central", focal = "x")
#' pd_x
#' draw(pd_x)
`partial_derivatives.gam` <- function(
    object,
    select = NULL,
    term = deprecated(),
    focal = NULL,
    data = newdata,
    order = 1L,
    type = c("forward", "backward", "central"),
    n = 100, eps = NULL,
    interval = c("confidence", "simultaneous"),
    n_sim = 10000, level = 0.95,
    unconditional = FALSE, frequentist = FALSE,
    offset = NULL, ncores = 1,
    partial_match = FALSE, seed = NULL, ..., newdata = NULL,
    envir = NULL, wrt = c("smooth", "covariate"),
    interval_method = c("auto", "gaussian", "bootstrap"),
    simultaneous_method = c("simulation", "tube"),
    simultaneous_domain = NULL, tube_control = list()) {
  check_interval_level(level, "level", ...names())
  simultaneous_method <- match.arg(simultaneous_method)
  if (simultaneous_method != "simulation" || !is.null(simultaneous_domain) || length(tube_control)) {
    cli::cli_abort("Tube bands are supported by derivatives() for one-dimensional smooths; use simulation for partial derivatives.")
  }
  object <- with_model_envir(object, envir)
  wrt <- match.arg(wrt)
  if (lifecycle::is_present(term)) {
    lifecycle::deprecate_warn("0.8.9.9", "partial_derivatives(term)",
      "partial_derivatives(select)")
    select <- term
  }
  ## handle seed
  if (is.null(seed)) {
    if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) runif(1)
    RNGstate <- get(".Random.seed", envir = .GlobalEnv)
  } else {
    withr::local_seed(seed)
    RNGstate <- structure(seed, kind = as.list(RNGkind()))
  }

  ## handle term
  smooth_ids <- if (!is.null(select)) {
    ## which smooths match 'term'
    sms <- check_user_select_smooths(smooths(object), select,
      partial_match = partial_match
    )
    ## need to skip random effect smooths
    take <- vapply(object$smooth[sms], smooth_type, character(1)) %in%
      "Random effect"
    # need to check that the selected smooths are multivariate
    mv_sm <- vapply(object$smooth[sms], smooth_dim, integer(1)) < 2L
    sms[which(sms)[take | mv_sm]] <- FALSE
    which(sms)
  } else {
    seq_len(n_smooths(object))
  }

  # # need to skip random effect smooths
  take <- vapply(
    object$smooth[smooth_ids], is_ranef_smooth,
    logical(1)
  )
  # need to check that the selected smooths are multivariate
  uv_sm <- vapply(object$smooth[smooth_ids], smooth_dim, integer(1)) < 2L
  # report of ignoring any smooths
  if (any(take | uv_sm)) {
    #cat("\n")
    #cli_alert_warning(
    #  "Ignoring univariate smooths & those involving random effects.\n\n",
    #  wrap = TRUE
    #)
    #cat("\n")
    uv_re_warn_msg <- "Ignoring univariate smooths & those involving random effects."
  }
  smooth_ids <- smooth_ids[!(take | uv_sm)]
  n_sm <- length(smooth_ids)

  # are there any smooths left? If not, throw and error and abort
  if (n_sm < 1L) {
    cli_abort(
      c(
        "x" = "No suitable smooths available for partial derivatives.",
        "!" = uv_re_warn_msg,
        "i" = "{.fun partial_derivatives} is only suitable for multivariate smooths",
        "i" = "Only smooths of forms {.code s(x,z)} or {.code te(x,z,w)} (incl. {.fun ti} or {.fun t2})",
        " " = "for two or more continuous variables are supported."
      )
    )
  } else if (any(take | uv_sm)) {
    cli_alert_warning(
      "Ignoring univariate smooths & those involving random effects.",
      wrap = TRUE
    )
  }

  # handle focal - it should be a vector as long as the number of smooths
  # we are handling. If it is NULL, then we loop over the smooths, extract
  # the names of the variables and set the first to be the focal variable
  if (is.null(focal)) {
    focal <- vapply(
      object[["smooth"]][smooth_ids],
      function(s) {
        derivative_focal(object, s, wrt = wrt)
      }, character(1L)
    )
  } else {
    # if not NULL then we should check that it is of the same length as the
    # smooths we are evaluating
    n_focal <- length(focal)
    if (isFALSE(identical(n_focal, n_sm))) {
      sm_names <- smooths(object)[smooth_ids]
      msg <- paste(sm_names, collapse = ", ")
      cli_abort(
        c(
          "!" = "{.var focal} must have same length as number of chosen smooths",
          "i" = "The relevant smooths are: {sm_names}",
          "i" = "The supplied {.var focal} should be length: {.strong {n_sm}}",
          "x" = "Your supplied {.var focal} was length: {.strong {length(focal)}}"
        )
      )
    }
  }

  if (!is.character(focal) || anyNA(focal)) {
    cli_abort("{.arg focal} must be a character vector without missing values.")
  }
  for (i in seq_along(smooth_ids)) {
    sm <- object[["smooth"]][[smooth_ids[[i]]]]
    if (!identical(focal[[i]], derivative_focal(object, sm, focal[[i]], wrt))) {
      cli_abort(paste0(
        "Focal variable {.val {focal[[i]]}} is not in smooth ",
        "{.val {smooths(object)[smooth_ids[[i]]]}}."
      ))
    }
  }

  ## handle type
  type <- match.arg(type)

  ## handle order
  if (!order %in% c(1L, 2L)) {
    stop(
      "Only 1st or 2nd order partial derivatives are supported: ",
      "`order %in% c(1,2)`"
    )
  }

  if (!is.null(newdata)) {
    newdata_deprecated()
  }

  ## handle data
  need_data <- is.null(data)

  ## handle interval
  interval <- match.arg(interval)
  interval_method <- scasm_interval_method(object, interval_method, interval)

  ## get the required covariance matrix
  Vb <- get_vcov(object,
    unconditional = unconditional,
    frequentist = frequentist
  )
  ## extract model coefs
  betas <- coef(object)

  ## how many smooths need working on
  ns <- length(smooth_ids)
  tasks <- vector(mode = "list", length = ns)

  ## Prepare coordinates and random draws in term order before dispatch.
  for (i in seq_along(smooth_ids)) {
    focal_i <- focal[[i]]
    sm <- get_smooths_by_id(object, id = smooth_ids[[i]])[[1L]]
    h <- derivative_step(object, focal_i, data, eps, order, type)
    newd <- if (need_data) {
      smooth_derivative_data(object, sm, n, focal_i, wrt, order, type, h)
    } else data
    # For partial derivatives, all other independent coordinates are fixed.
    check <- prepare_smooth_data(object, sm, newd)
    # Transformed columns derived from the focal input may vary with it;
    # other user-supplied numeric columns must remain fixed on a slice.
    exempt <- focal_i
    if (wrt == "smooth") exempt <- union(exempt, all.vars(term_expression(focal_i, object)))
    bad <- setdiff(names(newd), exempt)
    if (wrt == "covariate") bad <- setdiff(bad, smooth_variable(sm)[smooth_variable(sm) != focal_i])
    bad <- bad[vapply(newd[bad], function(x) length(unique(x)) > 1L && !is.factor(x), logical(1))]
    if (!need_data && length(bad)) {
      stop("For partial derivatives only 'focal' can be varying in 'data'. Problematic variables: ", paste(bad, collapse = ", "))
    }
    newd <- check
    if (is_factor_by_smooth(sm)) {
      newd <- vec_slice(newd, is.na(newd[[sm$by]]) | newd[[sm$by]] == by_level(sm))
    }
    tasks[[i]] <- prepare_derivative_task(object, sm, newd, focal_i,
      wrt, type, order, h, betas, Vb, interval, interval_method, level,
      n_sim, ncores)
  }
  result <- smooth_task_map(tasks, "calculate_smooth_derivative")
  if (interval == "simultaneous") {
    result <- smooth_interval_map(result, lapply(tasks, function(x) smooth_coef_indices(x$sm)),
      Vb, level, n_sim, ncores, estimate = ".derivative", critical = TRUE)
  }
  result <- Map(function(x, focal_i) add_column(x, .focal = focal_i, .after = 1L),
    result, focal)

  ## results in a list of tibbles that we need to bind row-wise
  result <- bind_rows(result)

  ## reorder the columns
  result <- result |>
    rename(.partial_deriv = ".derivative") |>
    relocate(
      any_of(c(
        ".smooth", ".focal", ".by", ".fs",
        ".partial_deriv", ".se", ".crit", ".lower_ci", ".upper_ci"
      )),
      .before = 1
    )

  attr(result, "wrt") <- wrt
  attr(result, "interval_info") <- scasm_interval_info(object, interval_method, interval, level)
  class(result) <- c(
    "partial_derivatives", "derivatives",
    class(result)
  ) # add class
  result # return
}

#' @title Derivatives on the response scale from an estimated GAM
#'
#' @param object an R object to compute derivatives for.
#'
#' @author Gavin L. Simpson
#'
#' @export
`response_derivatives` <- function(object, ...) {
  UseMethod("response_derivatives")
}

#' @rdname response_derivatives
#' @export
`response_derivatives.default` <- function(object, ...) {
  ## want to bail with a useful error;
  ## see Jenny Bryan's Code Smells UseR 2018 talk: rstd.io/code-smells
  stop("Don't know how to calculate response derivatives for <",
    class(object)[[1L]], ">",
    call. = FALSE
  ) # don't show the call, simpler error
}

#' @rdname response_derivatives
#'
#' @export
`response_derivatives.gamm` <- function(object, ...) {
  response_derivatives(object[["gam"]], ...)
}

#' @param focal character; name of the focal variable. The response derivative
#'   of the response with respect to this variable will be returned.
#'   All other variables involved in the model will be held at constant values.
#'   This must be supplied.
#' @param data a data frame containing the values of the model covariates
#'   at which to evaluate derivatives of fitted values. If supplied,
#'   all but one variable must be held at a constant value.
#' @param order numeric; the order of derivative.
#' @param type character; the type of finite difference used. One of
#'   `"forward"`, `"backward"`, or `"central"`.
#' @param method character; which method should be used to draw samples from
#'   the posterior distribution. `"gaussian"` uses a Gaussian (Laplace)
#'   approximation to the posterior. `"mh"` uses a Metropolis Hastings sample
#'   that alternates t proposals with proposals based on a shrunken version of
#'   the posterior covariance matrix. `"inla"` uses a variant of Integrated
#'   Nested Laplace Approximation due to Wood (2019), (currently not
#'   implemented). `"user"` allows for user-supplied posterior draws
#'   via `draws` in `...`.
#' @param scale character; should the derivative be estimated on the response
#'   or the linear predictor (link) scale? One of `"response"` (the default),
#'   or `"linear_predictor"`.
#' @param n numeric; the number of points to evaluate the derivative at (if
#'   `data` is not supplied).
#' @inheritParams derivatives eps
#' @param n_sim integer; number of posterior draws. Ignored when using
#'   user-supplied draws.
#' @param uncertainty character; `"simulation"` (default) uses posterior draws
#'   and equal-tailed intervals; `"delta"` uses the delta method and normal
#'   intervals. Both methods return pointwise intervals. Sampler controls,
#'   including `n_sim`, `method`, and `seed`, are ignored for delta uncertainty.
#' @param unconditional logical; include smoothing-parameter uncertainty in the
#'   Bayesian covariance, if available, for delta intervals and Gaussian draws.
#'   This does not modify MH or user-supplied draws.
#' @param frequentist logical. Set to `TRUE` to use the frequentist coefficient
#'   covariance for delta uncertainty or Gaussian draws. The default uses
#'   the Bayesian covariance.
#' @param freq An alias for `frequentist`. Supply only one spelling.
#' @param ... arguments passed to posterior sampling or prediction, such as
#'   `draws`, `envir`, and `exclude`. For delta uncertainty,
#'   `newdata`, `se.fit`, and `terms` are not supported; use `data` and `exclude`.
#' @param level numeric; `0 < level < 1`; the coverage level of the
#'   credible interval. The default is `0.95` for a 95% interval.
#'   Supply one finite numeric value. Use `level` for both uncertainty methods;
#'   `ci_level` and `coverage` are not accepted, even when `level` is also supplied.
#' @param seed numeric; a random seed for the simulations.
#' @param mvn_method character; one of `"mvnfast"` or `"mgcv"`. The default is
#'   uses [mvnfast::rmvn()], which can be considerably faster at generate large
#'   numbers of MVN random values than [mgcv::rmvn()], but which might not work
#'   for some marginal fits, such as those where the covariance matrix is close
#'   to singular.
#'
#' @export
#'
#' @importFrom dplyr distinct pick group_by mutate
#'
#' @rdname response_derivatives
#'
#' @return A tibble, currently with the following variables:
#' * `.row`: integer, indexing the row of `data` each row in the output
#'   represents
#' * `.focal`: the name of the variable for which the partial derivative was
#'   evaluated,
#' * `.derivative`: the posterior median for simulation uncertainty, or the
#'   finite difference of fitted predictions for delta uncertainty,
#' * `.se`: posterior standard deviation for simulation uncertainty (`NA` with
#'   only one draw), or the delta-method standard error,
#' * `.lower_ci`: the lower bound of the pointwise interval,
#' * `.upper_ci`: the upper bound of the pointwise interval,
#' * additional columns containing the covariate values at which the derivative
#'   was evaluated.
#'
#' @details
#' Delta uncertainty uses the same shifted prediction rows and finite-difference
#' formulas as simulation, for both first and second derivatives. It applies
#' those formulas to the coefficient gradients of fitted means and propagates
#' their full joint covariance. Formula offsets are included in predictions.
#' Intervals concern derivatives of the conditional mean, not future observations.
#' With Bayesian coefficient covariance, delta intervals have an approximate
#' posterior interpretation. They are symmetric and may differ from simulation
#' intervals when posterior transformations are strongly nonlinear; the two
#' methods' point estimates can also differ.
#'
#' Delta uncertainty supports single-linear-predictor `gam` and `bam` models
#' with an ordinary scalar inverse-link mean (including negative binomial,
#' Tweedie, beta regression, and scaled t families), and `gamm` via its GAM
#' component. SCAM models use transformed-coefficient covariance conditional on
#' the fitted smoothing parameters. General multi-predictor families do not
#' support delta uncertainty; their existing simulation support is unchanged.
#' The `uncertainty` attribute records the selected method.
#'
#' By default, all supplied prediction rows are returned in their original
#' order. Rows with missing or non-finite required covariates have `NA`
#' derivatives, standard errors and interval limits. Category, response and
#' family identifiers are retained. An explicit `na.action` follows the
#' prediction convention: [stats::na.omit()] drops unavailable rows with missing
#' covariates, [stats::na.exclude()] and [stats::na.pass()] retain them, and [stats::na.fail()] reports
#' missing covariates as an error. Undefined calculations at available rows,
#' including in only some coefficient draws, raise an error; draws are never
#' removed to form a summary.
#'
#' Response-scale derivatives require the expected response to exist. For a
#' scaled t family, fitted degrees of freedom must exceed one, whether fixed
#' or estimated. A finite response variance is not required. Linear-predictor
#' derivatives remain available when the response mean does not exist.
#'
#' @examples
#'
#' library("ggplot2")
#' load_mgcv()
#'
#' # Simulate counts whose mean varies smoothly with four covariates.
#' dat <- data_sim("eg1", n = 120, dist = "negbin", scale = 0.25, seed = 42)
#' m <- gam(y ~ s(x0, k = 5) + s(x1, k = 5) + s(x2, k = 5) + s(x3, k = 5),
#'   data = dat, family = nb(), method = "REML"
#' )
#'
#' # Estimate how the expected count changes with x2 at typical values
#' # of the other covariates.
#' slice <- data_slice(m, x2 = evenly(x2, n = 30))
#' derivatives <- response_derivatives(m,
#'   data = slice, type = "central", focal = "x2",
#'   eps = 0.01, seed = 21, n_sim = 200
#' )
#'
#' # Plot the derivative and its pointwise credible interval.
#' ggplot(derivatives, aes(x = x2, y = .derivative)) +
#'   geom_ribbon(aes(ymin = .lower_ci, ymax = .upper_ci), alpha = 0.2) +
#'   geom_line() +
#'   labs(y = "First derivative of the expected count")
`response_derivatives.gam` <- function(
  object,
  focal = NULL,
  data = NULL,
  order = 1L,
  type = c("forward", "backward", "central"),
  scale = c("response", "linear_predictor"),
  method = c("gaussian", "mh", "inla", "user"),
  n = 100, eps = NULL,
  n_sim = 10000, level = 0.95,
  seed = NULL,
  mvn_method = c("mvnfast", "mgcv"),
  ...,
  uncertainty = c("simulation", "delta"),
  unconditional = FALSE, frequentist = NULL, freq = NULL
) {

  do_response_derivatives(
    object = object,
    focal = focal,
    data = data,
    order = order,
    type = type,
    scale = scale,
    method = method,
    n = n,
    eps = eps,
    n_sim = n_sim,
    level = level,
    seed = seed,
    mvn_method = mvn_method,
    uncertainty = uncertainty, unconditional = unconditional,
    frequentist = frequentist, freq = freq, ...
  )
}

#' @export
#' @rdname response_derivatives
`response_derivatives.scam` <- function(
  object,
  focal = NULL,
  data = NULL,
  order = 1L,
  type = c("forward", "backward", "central"),
  scale = c("response", "linear_predictor"),
  method = c("gaussian", "mh", "inla", "user"),
  n = 100, eps = NULL,
  n_sim = 10000, level = 0.95,
  seed = NULL,
  mvn_method = c("mvnfast", "mgcv"),
  ...,
  uncertainty = c("simulation", "delta"),
  unconditional = FALSE, frequentist = NULL, freq = NULL
) {
  check_scam_unconditional(object, unconditional)
  do_response_derivatives(
    object = object, focal = focal, data = data, order = order, type = type,
    scale = scale, method = method, n = n, eps = eps, n_sim = n_sim,
    level = level, seed = seed, mvn_method = mvn_method,
    uncertainty = uncertainty, unconditional = unconditional,
    frequentist = frequentist, freq = freq, ...
  )
}

`do_response_derivatives`  <- function(
  object,
  focal = NULL,
  data = NULL,
  order = 1L,
  type = c("forward", "backward", "central"),
  scale = c("response", "linear_predictor"),
  method = c("gaussian", "mh", "inla", "user"),
  n = 100, eps = NULL,
  n_sim = 10000, level = 0.95,
  seed = NULL,
  mvn_method = c("mvnfast", "mgcv"),
  ...,
  uncertainty = c("simulation", "delta"),
  unconditional = FALSE, frequentist = NULL, freq = NULL
) {
  check_interval_level(level, "level", ...names())
  uncertainty <- match.arg(uncertainty)
  type <- match.arg(type)
  scale <- match.arg(scale)
  if (!is.logical(unconditional) || length(unconditional) != 1L ||
      is.na(unconditional)) {
    cli::cli_abort("{.arg unconditional} must be {.val TRUE} or {.val FALSE}.")
  }
  if (!is.null(freq) && !is.null(frequentist)) {
    cli::cli_abort("Supply only one of {.arg frequentist} and {.arg freq}.")
  }
  frequentist <- frequentist %||% freq %||% FALSE
  if (!is.logical(frequentist) || length(frequentist) != 1L || is.na(frequentist)) {
    cli::cli_abort("{.arg frequentist} must be {.val TRUE} or {.val FALSE}.")
  }
  if (uncertainty == "delta") {
    return(response_derivatives_delta(object, focal, data, order, type,
      scale, n, eps, level, unconditional, frequentist = frequentist, ...))
  }
  method <- match.arg(method)
  if (frequentist) sampling_check_options(method, "frequentist")
  mvn_method <- match.arg(mvn_method)
  yd <- sampling_call(derivative_samples, list(object,
    focal = focal, data = data, order = order,
    type = type, scale = scale, method = method, n_grid = n, eps = eps,
    n_draws = if (method == "user") NULL else n_sim, seed = seed, mvn_method = mvn_method,
    unconditional = unconditional, frequentist = frequentist, ...
  ))

  qq <- (1 - level) / 2
  quantity_id <- intersect(
    c(".row", ".focal", ".category", ".y", ".family"), names(yd)
  )

  # derivative_samples() rejects non-finite calculations at available rows;
  # an all-missing group therefore represents unavailable predictions.
  yd <- yd |>
    group_by(pick(all_of(quantity_id))) |>
    mutate(
      .se = stats::sd(.data[[".derivative"]]),
      .lower_ci = if (all(is.na(.data[[".derivative"]]))) NA_real_ else
        quantile(.data[[".derivative"]], probs = qq),
      .upper_ci = if (all(is.na(.data[[".derivative"]]))) NA_real_ else
        quantile(.data[[".derivative"]], probs = 1 - qq),
      .derivative = median(.data[[".derivative"]])
    ) |>
    distinct(pick(all_of(quantity_id)), .keep_all = TRUE) |>
    ungroup() |>
    select(!any_of(c(".draw", ".chain", ".iteration"))) |>
    arrange(.data[[".row"]]) |>
    relocate(all_of(c(
      ".row", ".focal", ".derivative", ".se", ".lower_ci",
      ".upper_ci"
    )))

  class(yd) <- c("response_derivatives", class(yd))
  attr(yd, "sampling") <- NULL
  attr(yd, "uncertainty") <- uncertainty
  yd
}

# The idea is that the prepare_fdiff_data_X functions compute lists of data
# frames containing the data `x`, and shifted variants `xf` and `xb` for
# different combinations depending on the type ond order of the finite
# difference.
#
# Then these lists are joined row-wise to stack the original and shifted data
# locations on top of one another. We need them stacked because we want to
# get a posterior of fitted values (fitted_samples) for each of them.
#
# It is OK that these are stacked here. Late, in the compute_y_fdiff_X()
# functions, we pivot these wider so that we can do vector math differencing
# the required columns.
`prepare_fdiff_data` <- function(data, eps = 1e-7, order, type, focal) {
  fd_fun <- if (isTRUE(identical(as.integer(order), 1L))) {
    prepare_fdiff_data_1
  } else {
    prepare_fdiff_data_2
  }
  fd_fun(data = data, eps = eps, type = type, focal = focal)
}

#' @importFrom dplyr mutate bind_rows rename
#' @importFrom tibble add_column
`prepare_fdiff_data_1` <- function(data, eps = 1e-7, type, focal) {
  n <- nrow(data)
  h <- eps
  fd_data <- if (isTRUE(identical(type, "central"))) {
    h <- eps / 2
    xf <- mutate(data, .x = .data[[".x"]] + h, ..type = rep("xf", n))
    xb <- mutate(data, .x = .data[[".x"]] - h, ..type = rep("xb", n))
    list(xf = xf, xb = xb)
  } else if (isTRUE(identical(type, "forward"))) {
    xf <- mutate(data, .x = .data[[".x"]] + h, ..type = rep("xf", n))
    data <- mutate(data, ..type = "x")
    list(xf = xf, xb = data)
  } else { # backward
    xb <- mutate(data, .x = .data[[".x"]] - h, ..type = rep("xb", n))
    data <- mutate(data, ..type = "x")
    list(xf = data, xb = xb)
  }
  fd_data <- fd_data |>
    bind_rows() |>
    rename("{focal}" := ".x") |>
    mutate(
      .row = seq_len(NROW(data) * 2), .before = 1L,
      ..orig = rep(seq_len(n), times = 2)
    )
  fd_data
}


#' @importFrom dplyr mutate bind_rows rename
#' @importFrom tibble add_column
`prepare_fdiff_data_2` <- function(data, eps = 1e-7, type, focal) {
  n <- nrow(data)
  h <- eps
  data <- mutate(data, ..type = rep("x", n))
  fd_data <- if (isTRUE(identical(type, "central"))) {
    # h <- eps / 2 # no, not for 2nd order
    xf <- mutate(data, .x = .data[[".x"]] + h, ..type = rep("xf", n))
    xb <- mutate(data, .x = .data[[".x"]] - h, ..type = rep("xb", n))
    list(xf = xf, xb = xb, x = data)
  } else if (isTRUE(identical(type, "forward"))) {
    xf <- mutate(data, .x = .data[[".x"]] + h, ..type = rep("xf", n))
    xb <- mutate(data, .x = .data[[".x"]] + (2 * h), ..type = rep("xb", n))
    list(xf = xf, xb = xb, x = data)
  } else { # backward
    xf <- mutate(data, .x = .data[[".x"]] - h, ..type = rep("xf", n))
    xb <- mutate(data, .x = .data[[".x"]] - (2 * h), ..type = rep("xb", n))
    list(xf = xf, xb = xb, x = data)
  }
  fd_data <- fd_data |>
    bind_rows() |>
    rename("{focal}" := ".x") |>
    mutate(
      .row = seq_len(NROW(data) * 3), .before = 1L,
      ..orig = rep(seq_len(n), times = 3)
    )
  fd_data
}

`compute_y_fdiff` <- function(samples, order, type, eps = 1e-7) {
  if (!nrow(samples)) {
    return(samples |>
      select(any_of(c("..orig", ".draw", ".category", ".y", ".family"))) |>
      mutate(..fd = numeric()))
  }
  y_fd <- if (isTRUE(identical(as.integer(order), 1L))) {
    compute_y_fdiff_1(samples = samples, eps = eps, type = type)
  } else {
    compute_y_fdiff_2(samples = samples, eps = eps, type = type)
  }
  y_fd
}

#' @importFrom tidyr pivot_wider
#' @importFrom dplyr mutate
#' @importFrom tidyselect matches
`compute_y_fdiff_1` <- function(samples, type, eps = 1e-7) {
  samples <- samples |>
    pivot_wider(
      id_cols = any_of(c("..orig", ".draw", ".category", ".y", ".family")),
      names_from = "..type", values_from = ".fitted",
      names_prefix = ".."
    )
  fun <- response_fdiff_function(1L, type)
  samples |>
    mutate(..fd = fun(.data, eps = eps))
}

#' @importFrom tidyr pivot_wider
#' @importFrom dplyr mutate
#' @importFrom tidyselect matches
`compute_y_fdiff_2` <- function(samples, type, eps = 1e-7) {
  samples <- samples |>
    pivot_wider(
      id_cols = any_of(c("..orig", ".draw", ".category", ".y", ".family")),
      names_from = "..type", values_from = ".fitted",
      names_prefix = ".."
    )
  fun <- response_fdiff_function(2L, type)
  samples |>
    mutate(..fd = fun(.data, eps = eps))
}

# These come from https://en.wikipedia.org/wiki/Finite_difference
`y_forward_diff_1` <- function(x, eps = 1e-7) {
  # ..xf = x + h,
  # h = eps
  (x[["..xf"]] - x[["..x"]]) / eps
}
`y_backward_diff_1` <- function(x, eps = 1e-7) {
  # ..xb = x - h,
  # h = eps
  (x[["..x"]] - x[["..xb"]]) / eps
}
`y_central_diff_1` <- function(x, eps = 1e-7) {
  # ..xf = x + h/2,
  # ..xb = x - h/2,
  # h = eps
  (x[["..xf"]] - x[["..xb"]]) / eps
}

`y_forward_diff_2` <- function(x, eps = 1e-7) {
  # ..xf = x + h,
  # ..xb = x + 2h,
  # h = eps
  (x[["..xb"]] - (2 * x[["..xf"]]) + x[["..x"]]) / eps^2
}
`y_backward_diff_2` <- function(x, eps = 1e-7) {
  # ..xf = x - h,
  # ..xb = x - 2h,
  # h = eps
  (x[["..x"]] - (2 * x[["..xf"]]) + x[["..xb"]]) / eps^2
}
`y_central_diff_2` <- function(x, eps = 1e-7) {
  # ..xf = x + h,
  # ..xb = x - h,
  # h = eps
  (x[["..xf"]] - (2 * x[["..x"]]) + x[["..xb"]]) / eps^2
}
