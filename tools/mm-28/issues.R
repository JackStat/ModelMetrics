# Run the code of issues 23 and 29 with one ModelMetrics build. Usage: issues.R LIB
lib <- normalizePath(commandArgs(TRUE)[1L], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
cat("ModelMetrics", as.character(packageVersion("ModelMetrics")), "on", R.version$platform, "\n")

# https://github.com/JackStat/ModelMetrics/issues/29: three calls gave three results.
set.seed(52)
n <- 100000
actual <- as.numeric(runif(n) > .5)
predicted <- as.numeric(runif(n))
got <- vapply(1:200, function(i) ModelMetrics::auc(actual, predicted), 0)
r <- rank(predicted)
events <- sum(actual)
want <- (sum(r[actual == 1]) - events * (events + 1) / 2) / (events * (n - events))
cat("issue 29: 200 calls,", length(unique(got)), "different results,", sum(abs(got - want) < 1e-12), "right\n")

# https://github.com/JackStat/ModelMetrics/issues/23: auc() crashed R inside caret::train().
if (requireNamespace("caret", quietly = TRUE) && requireNamespace("ranger", quietly = TRUE)) {
  mode <- "direct"
  log <- utils::capture.output(suppressPackageStartupMessages(source("tools/mm-01/issue23.R", local = TRUE)))
  cat("issue 23:", calls, "calls from caret::train(), R still runs\n")
} else cat("issue 23: needs caret and ranger\n")
if (!startsWith(as.character(packageVersion("ModelMetrics")), "1.2.")) stopifnot(all(abs(got - want) < 1e-12))
