# Run from the gratia checkout with Rscript --vanilla .github/scripts/diagnose-orthographic.R.
# Reuse the plotting helpers and test grids without fitting any models.
source("R/spherical-geometry.R")
source("tests/testthat/helper-spherical.R")

cat(R.version.string, R.version$platform, "\n")
for (pkg in c("sf", "s2", "wk", "units", "vctrs", "Rcpp", "RcppParallel")) {
  if (!length(find.package(pkg, quiet = TRUE))) {
    cat(pkg, "unavailable\n")
    next
  }
  info <- utils::packageDescription(pkg)
  cat(pkg, info$Version, info$Built, "\n")
}
print(sf::sf_extSoftVersion())
cat("PROJ search path", sf::sf_proj_info("path"), "\n")
cat("Authority axis order", sf::st_axis_order(), "S2", sf::sf_use_s2(), "\n")
print(Sys.getenv(c("CHECK_WITH_INVERT_PROJ", "OGR_ENABLE_PARTIAL_REPROJECTION")))

probe <- function(grid, lat, lon, sphere = FALSE, full_disc = FALSE) {
  crs <- sprintf("+proj=ortho +lat_0=%d +lon_0=%d%s", lat, lon,
    if (sphere) " +R=6371000" else "")
  cat("\nGrid rows", nrow(grid), crs, "\n")
  cells <- sos_cells(grid, "east", "north")
  cat("Cells use geographic coordinates", sf::st_is_longlat(cells), "\n")
  tryCatch({
    p <- sos_project(cells, crs)
    cat("sos_project() returned", nrow(p), "features\n")
    if (sphere && full_disc) {
      cat("Fraction of disc", sum(as.numeric(sf::st_area(p))) / (pi * 6371000^2), "\n")
    }
  }, error = function(e) cat("sos_project() failed", conditionMessage(e), "\n"))

  # Repeat the clipping and projection separately so we can inspect each stage.
  view <- sos_ortho_view(crs)
  if (is.null(view)) stop("Orthographic projection was not recognised")
  cat("Parsed longitude and latitude in degrees", view * 180 / pi, "\n")
  old <- sf::sf_use_s2()
  if (!old) {
    sf::sf_use_s2(TRUE)
    on.exit(sf::sf_use_s2(old))
  }
  horizon <- sos_horizon(view)
  points <- sf::st_as_sf(data.frame(x = c(lon, lon - 180), y = c(lat, -lat)),
    coords = c("x", "y"), crs = "OGC:CRS84")
  cat("Horizon contains centre and antipode",
    lengths(sf::st_intersects(points, horizon)) > 0, "\n")
  clipped <- sf::st_intersection(sf::st_set_agr(cells, "constant"), horizon)
  if (any(sf::st_geometry_type(clipped) == "GEOMETRYCOLLECTION")) {
    clipped <- sf::st_collection_extract(clipped, "POLYGON")
    clipped <- clipped[!sf::st_is_empty(clipped), , drop = FALSE]
  }
  cat("Cell count before and after intersection", nrow(cells), nrow(clipped), "\n")
  if (!nrow(clipped)) return(invisible(NULL))
  cat("Empty features before st_transform()", sum(sf::st_is_empty(clipped)), "\n")

  vertices <- function(x) sf::st_coordinates(x)[, 1:2, drop = FALSE]
  rings <- lapply(sf::st_geometry(clipped), vertices)
  id <- rep(seq_along(rings), vapply(rings, nrow, integer(1)))
  xy <- do.call(rbind, rings)
  finite <- is.finite(xy[, 1]) & is.finite(xy[, 2])
  cat("Nonfinite vertices after clipping", sum(!finite), "\n")
  if (any(!finite)) print(head(cbind(id, xy)[!finite, , drop = FALSE]))
  if (!any(finite)) return(invisible(NULL))

  # The dot product is positive on the visible side of the globe and zero
  # on the horizon. Allow for roundoff at the boundary.
  phi <- xy[, 2] * pi / 180
  dot <- sin(phi) * sin(view[2]) +
    cos(phi) * cos(view[2]) * cos(xy[, 1] * pi / 180 - view[1])
  hidden <- finite & dot < -1e-10
  cat("Minimum visibility", format(min(dot[finite]), digits = 10),
    "vertices behind horizon", sum(hidden), "\n")
  if (any(hidden)) print(head(cbind(id, xy, dot)[hidden, , drop = FALSE]))

  mapped <- tryCatch(sf::st_transform(clipped, crs), error = function(e) {
    cat("st_transform() failed", conditionMessage(e), "\n")
    NULL
  })
  if (!is.null(mapped)) {
    failed <- sf::st_is_empty(mapped) | !vapply(sf::st_geometry(mapped),
      function(g) all(is.finite(unlist(g))), logical(1))
    cat("Empty or nonfinite features after st_transform()", sum(failed), "\n")
    if (any(failed)) {
      print(head(sf::st_drop_geometry(clipped[failed, c("east", "north")])))
    }
  }

  # Compare direct projection with GDAL's whole-feature transform. OGC:CRS84
  # specifies longitude first. The same EPSG:4326 points use latitude first
  # when coordinate order follows the authority definition.
  target <- sf::st_crs(crs)
  raw <- sf::sf_project("OGC:CRS84", target, xy[finite, , drop = FALSE],
    authority_compliant = FALSE)
  bad <- !is.finite(raw[, 1]) | !is.finite(raw[, 2])
  cat("Nonfinite vertices from sf_project()", sum(bad), "\n")
  if (any(bad)) print(head(cbind(id, xy, dot)[which(finite)[bad], , drop = FALSE]))
  alt <- sf::sf_project("EPSG:4326", target, xy[finite, 2:1, drop = FALSE],
    authority_compliant = TRUE)
  cat("Direct projections agree after axis reversal",
    isTRUE(all.equal(raw, alt, check.attributes = FALSE)), "\n")
  if (!is.null(mapped) && !any(failed) && all(finite) && !any(bad)) {
    actual <- do.call(rbind, lapply(sf::st_geometry(mapped), vertices))
    cat("Direct and whole-feature projections agree",
      isTRUE(all.equal(raw, actual, check.attributes = FALSE)), "\n")
  }
}

check_view <- function(...) tryCatch(probe(...), error = function(e) {
  cat("Diagnostic stopped in", deparse(conditionCall(e)), conditionMessage(e), "\n")
})

# Keep the cells away from the poles while changing the viewing latitude.
partial <- spherical_test_grid(c(-10, 10), c(70, 100, 130))
check_view(partial, 0, 0, sphere = TRUE)
check_view(partial, 20, 0, sphere = TRUE)

global <- spherical_test_grid()
check_view(global, 0, 0, sphere = TRUE, full_disc = TRUE)
check_view(global, 0, 170, sphere = TRUE, full_disc = TRUE)
check_view(global, 20, 170, sphere = TRUE, full_disc = TRUE)
check_view(global, -90, 0, sphere = TRUE, full_disc = TRUE)

# Repeat the views used by the plotting tests with the default ellipsoid.
check_view(global, 20, 170)
check_view(spherical_test_grid(c(-80, 0, 80), c(-175, 0, 175)), 20, 0)
check_view(global, 20, 0)
