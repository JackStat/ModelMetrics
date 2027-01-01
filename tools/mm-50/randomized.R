# Optional wider parity check against the installed build, outside the timed runs.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
sweep_counts <- getFromNamespace(".threshold_sweep", "ModelMetrics")
source("tests/testthat/helper-thresholds.R")
set.seed(5051)
checked <- 0L
for (trial in seq_len(200)) {
  n <- sample(1:300, 1)
  y <- sample(0:1, n, TRUE)
  x <- sample(seq(-2, 2, by = .125), n, TRUE)
  w <- sample(c(0, 0, .1, .3, .625, 1, 2), n, TRUE)
  groups <- data.frame(fold = sample(1:5, n, TRUE), tune = sample(1:2, n, TRUE))
  cuts <- sample(x, sample(1:9, 1), TRUE)
  inc <- trial %% 2 == 0
  lower <- trial %% 4 < 2
  result <- sweep_counts(y, x, cuts, w, groups, inc,
                         direction = if (lower) "lower" else "higher")
  for (i in seq_len(nrow(result$keys))) {
    mask <- groups$fold == result$keys$fold[i] & groups$tune == result$keys$tune[i]
    ref <- direct_table(y[mask], x[mask], cuts, w[mask], inc, lower)
    got <- as.matrix(result$thresholds[result$thresholds$group_id == i, -(1:2)])
    stopifnot(isTRUE(all.equal(unname(got), unname(ref), tolerance = 1e-12)))
    checked <- checked + nrow(got)
  }
}
cat("Randomized weighted comparisons passed", checked, "rows x 21 columns\n")
