lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tests/testthat/helper-ranking.R")
source("tools/mm-12/inputs.R")

# Compact ALTREP sequence. Never materialize the values at this size.
if (.Machine$sizeof.pointer == 8L && getRversion() >= "3.5.0") {
  huge <- seq_len(.Machine$integer.max + 1)
  native <- getFromNamespace("auc_", "ModelMetrics")
  fails <- function(expr, msg) tryCatch({ force(expr); FALSE },
    error = function(e) grepl(msg, conditionMessage(e), fixed = TRUE))
  stopifnot(fails(auc(huge, huge), "Unsupported input length"),
            fails(native(huge, huge), "INT_MAX"))
  cat("Public and native length guards passed beyond INT_MAX\n")
}

cases <- 0L
max_error <- 0
for (n in c(2047L, 2048L, 16383L, 16384L, 100003L)) {
  for (shape in c("ordered", "reversed", "tied", "integer", "grid", "collision",
                  "sparse", "cap", "uniform", "skew", "extreme")) {
    d <- inputs(n, shape)
    x <- d$x
    y <- d$y
    i <- sample.int(n)
    w <- rep_len(c(0, .25, 1, 2, 5), n)
    reference <- auc_ranks(y, x)
    weighted <- auc_blocks(y, x, w)
    sorted <- shape %in% c("ordered", "reversed", "tied")
    err <- abs(c(auc(y, x, sorted = sorted) - reference,
                 auc(y[i], x[i]) - reference,
                 auc(y, x, weights = rep(3, n)) - reference,
                 auc(y, x, direction = "lower") - (1 - reference),
                 auc(y, x, sorted = sorted, weights = w) - weighted,
                 auc(y[i], x[i], weights = 8 * w[i]) - weighted))
    if (any(!is.finite(err)) || max(err) > 1e-12) stop(shape, " at n = ", n)
    max_error <- max(max_error, err)
    cases <- cases + 1L
  }
}
cat(cases, "AUC cases across dispatch thresholds, maximum absolute error", max_error, "\n")
