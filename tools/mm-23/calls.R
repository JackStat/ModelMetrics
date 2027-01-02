# Time each call in one library and count the bytes R allocates for it.
# Usage: Rscript calls.R LIBRARY LABEL ROWS[,ROWS] BATCHES
args <- commandArgs(TRUE)
source("tools/mm-23/workloads.R")
lib <- normalizePath(args[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
for (n in as.integer(strsplit(args[3], ",")[[1]])) {
  e <- workload(n)
  for (name in names(calls)) {
    f <- eval(call("function", NULL, calls[[name]]), e)
    f()
    log <- tempfile()
    Rprofmem(log)
    f()
    Rprofmem(NULL)
    bytes <- sum(as.numeric(sub(" .*", "", grep("^[0-9]", readLines(log), value = TRUE))))
    unlink(log)
    reps <- max(1L, as.integer(100000 / n))
    invisible(gc(FALSE))
    for (batch in seq_len(as.integer(args[4]))) {
      start <- Sys.time()
      for (i in seq_len(reps)) f()
      ms <- as.numeric(difftime(Sys.time(), start, units = "secs")) * 1000 / reps
      cat(args[2], name, n, batch, format(ms, digits = 6), bytes, sep = "\t")
      cat("\n")
    }
  }
}
