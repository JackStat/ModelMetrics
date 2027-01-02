# Optional exhaustive and fractional comparisons on the installed archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tools/mm-11/cases.R")
for (mask in 1:30) for (code in 0:242) {
  d <- ranking_five(mask, code)
  z <- gains_table(d$y, d$x)$deciles
  threshold <- sort(d$x, decreasing = TRUE)[rep(1:5, each = 2)]
  picked <- outer(d$x, threshold, ">=")
  stopifnot(all(z$threshold == threshold), all(z$n == colSums(picked)),
            all(z$events == colSums(picked * d$y)), all(z$capture == z$events / sum(d$y)),
            all(z$band_n == diff(c(0, z$n))), z$lift[10] == 1)
}
cat("All 7290 five-row binary and three-score combinations passed.\n")

set.seed(1517)
for (i in seq_len(500)) {
  n <- sample(3:100, 1)
  y <- c(0, 1, sample(0:1, n - 2, replace = TRUE))
  x <- sample(1:10, n, replace = TRUE)
  w <- runif(n)^3
  z <- gains_table(y, x, weights = w)
  ix <- sample.int(n)
  p <- gains_table(y[ix], x[ix], weights = w[ix])
  stopifnot(isTRUE(all.equal(z, p, tolerance = 1e-12)))
  for (scale in c(1e-285, 1e285)) {
    u <- gains_table(y, x, weights = w * scale)
    cols <- grep("weight", names(z$deciles), invert = TRUE)
    stopifnot(isTRUE(all.equal(z$deciles[cols], u$deciles[cols], tolerance = 1e-12)))
  }
}
cat("500 fractional permutations and 1000 extreme rescalings passed.\n")
