build <- Sys.getenv("MM_BUILD")
expected <- c(cran = "1.2.2.2", github = "1.2.3")[[build]]
lib <- normalizePath(file.path("..", build), mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
stopifnot(requireNamespace("ModelMetrics", quietly = TRUE),
          normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"),
          normalizePath(getLoadedDLLs()[["ModelMetrics"]][["path"]]) ==
            file.path(lib, "ModelMetrics", "libs", paste0("ModelMetrics", .Platform$dynlib.ext)),
          as.character(packageVersion("ModelMetrics")) == expected,
          capabilities("profmem"), data.table::getNumericRounding() == 0L)
options(rcpp.cache.dir = normalizePath(".."), digits = 17L, scipen = 999)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
select_threads <- function(mode, original) {
  target <- switch(mode, default = original, one = 1L, stop("Unknown thread setting"))
  data.table::setDTthreads(target)
  stopifnot(data.table::getDTthreads() == target)
  target
}
input_file <- function(n, name) file.path("../inputs", paste0(n, "-", name, ".rds"))
number <- function(x) sprintf("%.17g", x)
