#' @export
`vcov.scam` <- function(
    object, freq = FALSE, dispersion = NULL,
    parametrized = TRUE, ..., untransformed = !parametrized) {
  # scam uses the third positional argument for a logical scale choice.
  # Earlier gratia versions used this position for a numeric dispersion.
  if (is.logical(dispersion) && missing(untransformed)) {
    untransformed <- dispersion
    dispersion <- NULL
  }
  if (!missing(parametrized) && !missing(untransformed) &&
      !identical(parametrized, !untransformed)) {
    stop("Arguments 'parametrized' and 'untransformed' specify different ",
      "coefficient scales.", call. = FALSE)
  }
  parametrized <- !untransformed
  if (freq) {
    vc <- if (parametrized) {
      object$Ve.t
    } else {
      object$Ve
    }
  } else {
    vc <- if (parametrized) {
      object$Vp.t
    } else {
      object$Vp
    }
  }
  if (!is.null(dispersion)) {
    vc <- dispersion * vc / object$sig2
  }
  name <- names(object$edf)
  dimnames(vc) <- list(name, name)
  vc
}

#' Extract coefficients from a fitted `scam` model.
#'
#' @param object a model object fitted by [scam::scam()]
#' @param parametrized logical; extract parametrised coefficients, which
#'   respect the linear inequality constraints of the model.
#' @param ... other arguments.
#'
#' @export
`coef.scam` <- function(object, parametrized = TRUE, ...) {
  coefs <- if (parametrized) {
    object$coefficients.t
  } else {
    object$coefficients
  }
  if (!is.null(nms <- dimnames(coefs))) {
    dimnames(coefs) <- NULL
    coefs <- as.numeric(coefs)
    names(coefs) <- unlist(nms)
  }
  coefs
}
