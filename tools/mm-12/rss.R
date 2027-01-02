# A fresh process measures the whole workload, including input construction.
args <- commandArgs(TRUE)
source("tools/mm-12/inputs.R")
lib <- normalizePath(args[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
d <- inputs(as.integer(args[2]), args[3])
invisible(gc())
stopifnot(is.finite(auc(d$y, d$x)))
