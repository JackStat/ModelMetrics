# Optional historical comparison. Run once per installed library in a new
# process with data.table available to vary the old global rounding setting.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L)
lib <- normalizePath(args[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
cat("ModelMetrics", as.character(packageVersion("ModelMetrics")), "\n")
set.seed(52)
y <- as.numeric(runif(100000) > .5)
x <- runif(100000)
cat(sprintf("issue-29 %.17g\n", auc(y, x)))
for (n in 9999:10001) {
  i <- seq_len(n)
  cat(sprintf("rounded %d %.17g\n", n, auc(y[i], round(x[i], 2))))
}
for (rounding in c(0L, 2L)) {
  data.table::setNumericRounding(rounding)
  cat(sprintf("adjacent rounding=%d %.17g\n", rounding, auc(0:1, c(.5, .5000000000000001))))
}
data.table::setNumericRounding(0L)
cat(sprintf("tie %.17g\n", auc(c(0, 1, 0, 0, 1), c(.05, .15, .15, .3, .5))))
