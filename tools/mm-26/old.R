# Record what an installed 1.x build returns for each call in changes.R.
# Usage: Rscript tools/mm-26/old.R LIBRARY OUT.tsv
# Setup: sh tools/mm-25/setup.sh artifacts/baselines
a <- commandArgs(TRUE)
library(ModelMetrics, lib.loc = a[1], warn.conflicts = FALSE)
source("tools/mm-26/changes.R")
calls <- unlist(lapply(changes, function(x) vapply(x, `[[`, "", 1L)), use.names = FALSE)
table <- data.frame(version = as.character(packageVersion("ModelMetrics")), call = calls, result = vapply(calls, result, ""))
write.table(table, a[2], sep = "\t", quote = FALSE, row.names = FALSE)
print(table[-1], right = FALSE, row.names = FALSE)
