# Time every case in one installed build and compare its answers.
# Usage: Rscript tools/mm-25/time.R LIBRARY BUILD INPUTS BATCHES ROUND THREADS [SIZES] [CASES]
a <- commandArgs(TRUE)
source("tools/mm-25/cases.R")
lib <- normalizePath(a[1], mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == normalizePath(file.path(lib, "ModelMetrics")))
candidate <- a[2] == "candidate"
# data.table ranks the scores for 1.x. The candidate takes its threads per call.
if (a[6] == "one" && requireNamespace("data.table", quietly = TRUE)) invisible(data.table::setDTthreads(1))
sizes <- if (is.na(a[7])) headline else as.numeric(strsplit(a[7], ",")[[1]])
only <- if (is.na(a[8])) "" else a[8]

seconds <- function(f, times) {
  start <- Sys.time()
  for (i in seq_len(times)) f()
  as.numeric(difftime(Sys.time(), start, units = "secs"))
}
for (n in sizes) {
  e <- list2env(readRDS(file.path(a[3], paste0(format(n, scientific = FALSE), ".rds"))), parent = globalenv())
  for (name in grep(only, names(e$want), value = TRUE)) {
    f <- eval(call("function", NULL, cases[[name]][[if (candidate) "new" else "old"]]), e)
    start <- Sys.time()
    got <- tryCatch(as.numeric(unlist(suppressWarnings(f()))), error = conditionMessage)
    first <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    want <- e$want[[name]]
    gap <- if (is.character(got) || length(got) != length(want)) NA else
      if (!identical(is.na(got), is.na(want))) Inf else max(0, abs(got - want) / pmax(1, abs(want)), na.rm = TRUE)
    status <- if (is.character(got)) paste("error:", gsub("[\t\n]", " ", got)) else if (is.na(gap)) "wrong shape" else
      if (gap > 1e-12) "differs" else "agrees"
    write <- function(batch, ms, bytes) cat(a[2], a[6], name, format(n, scientific = FALSE), a[5], batch,
      format(ms, digits = 6), bytes, format(gap, digits = 3), status, sep = "\t", fill = FALSE)
    if (is.character(got)) { write(0, NA, NA); cat("\n"); next }
    bytes <- NA
    if (a[5] == "1") {
      log <- tempfile()
      Rprofmem(log)
      suppressWarnings(f())
      Rprofmem(NULL)
      bytes <- sum(as.numeric(sub(" .*", "", grep("^[0-9]", readLines(log), value = TRUE))))
      unlink(log)
    }
    invisible(gc(FALSE))
    # A batch lasts a few milliseconds or one call, whichever is longer.
    times <- if (first > .004) 1 else max(1, min(200, ceiling(.004 / max(1e-6, suppressWarnings(seconds(f, 3)) / 3))))
    for (batch in seq_len(as.integer(a[4]))) {
      ms <- suppressWarnings(seconds(f, times)) * 1000 / times
      write(batch, ms, bytes); cat("\n")
    }
  }
}
