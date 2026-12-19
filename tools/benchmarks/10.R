# Include both the joint response draws and the shifts to the fitted means.
rows <- 1:1000
distribution <- list(mean = sin(rows / 100), rd = function() {
  as.numeric(stats::filter(rnorm(length(rows)), .5, method = "recursive"))
})
draws <- tibble::tibble(.draw = rep(1:500, each = length(rows)),
  .row = rep(rows, 500L), .fitted = rep(distribution$mean, 500L) + .1)
measure("Autocorrelated responses, 1000 rows and 500 draws",
  function() posterior_location_response_draws(draws, distribution, rows), 5L)
