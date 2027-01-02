# One call in a fresh process, for its peak resident memory. "none" only builds
# the inputs. Usage: Rscript peak.R LIBRARY ROWS CALL
args <- commandArgs(TRUE)
source("tools/mm-23/workloads.R")
library(ModelMetrics, lib.loc = args[1], warn.conflicts = FALSE)
e <- workload(as.integer(args[2]))
invisible(gc())
if (args[3] != "none") invisible(eval(calls[[args[3]]], e))
