spherical_test_grid <- function(lat = seq(-89.9, 89.9, length.out = 7),
    lon = seq(-179.9, 179.9, length.out = 9)) {
  d <- expand.grid(north = lat, east = lon)
  d$.estimate <- sin(d$east * pi / 180) * cos(d$north * pi / 180)
  d$.se <- rep(0.2, nrow(d))
  d$.lower_ci <- d$.estimate - 0.4
  d$.upper_ci <- d$.estimate + 0.4
  d$.smooth <- "s(north,east)"
  d$.type <- "Spherical spline"
  d$.by <- NA_character_
  class(d) <- c("mgcv_smooth", class(d))
  d
}

spherical_plot <- function(object = spherical_test_grid(), ...) {
  plot_smooth.sos(object, variables = c("north", "east"), ...)
}

expect_valid_spherical_geometry <- function(object) {
  expect_true(all(sf::st_is_valid(object)))
  expect_false(any(sf::st_is_empty(object)))
  expect_true(all(is.finite(unlist(sf::st_geometry(object)))))
}

# The same projection can succeed in a fresh R session. Record the actual
# objects in this test before sos_project() checks or repairs the result.
local_projection_capture <- function(label) {
  path <- Sys.getenv("GRATIA_GEOMETRY_DIR")
  if (!nzchar(path)) return(invisible(NULL))

  transform <- getS3method("st_transform", "sf", envir = asNamespace("sf"))
  index <- 0L
  record <- function(object, prefix, stage) {
    # A problem writing the diagnostic must not hide the projection error.
    file <- file.path(path, paste0(prefix, "-", stage, ".rds"))
    report <- function(e) {
      cat("Could not save", file, conditionMessage(e), "\n", file = stderr())
    }
    tryCatch({
      if (!dir.exists(path)) dir.create(path, recursive = TRUE)
      saveRDS(object, file)
    }, warning = report, error = report)
  }
  capture <- function(x, crs, ...) {
    if (!identical(sys.function(sys.parent()), sos_project)) {
      return(transform(x, crs, ...))
    }
    index <<- index + 1L
    prefix <- sprintf("%s-%02d", label, index)
    record(x, prefix, "before")
    result <- withCallingHandlers(transform(x, crs, ...), error = function(e) {
      record(list(crs = crs, message = conditionMessage(e)), prefix, "error")
    })
    record(result, prefix, "after")
    result
  }
  testthat::local_mocked_bindings(st_transform.sf = capture,
    .package = "sf", .env = parent.frame())
}
