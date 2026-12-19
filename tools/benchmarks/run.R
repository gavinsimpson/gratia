# From the package root, run Rscript --vanilla tools/benchmarks/run.R 01 [results.csv].
# The optional third argument selects another checkout, such as the parent
# commit. Fitting and fixture construction take place outside the timed code.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% 1:3)
options(device = function(...) grDevices::pdf(NULL))
library("mgcv")
pkgload::load_all(if (length(args) == 3L) args[3L] else ".", quiet = TRUE)
set.seed(918)
results <- list()
measure <- function(label, fun, iterations = 7L) {
  invisible(fun())
  b <- bench::mark(fun(), iterations = iterations, check = FALSE, filter_gc = FALSE)
  result <- data.frame(task = label, iterations = iterations,
    median_ms = 1000 * as.numeric(b$median),
    allocated_MiB = as.numeric(b$mem_alloc) / 1024^2)
  results[[label]] <<- result
  invisible(NULL)
}
source(file.path("tools", "benchmarks", paste0(args[1L], ".R")))
table <- do.call(rbind, unname(results))
print(table, row.names = FALSE)
if (length(args) >= 2L) write.csv(table, args[2L], row.names = FALSE)
