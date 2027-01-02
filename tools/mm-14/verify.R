# Run from the repository root after tools/ci/build.R.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tests/testthat/helper-ranking.R")
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")
fields <- c(auc = "auc", pauc = "pauc", ks = "ks",
            averagePrecision = "average_precision", prAucTrapezoid = "pr_auc_trapezoid")
for (id in c("partial", "precision_recall", "inverse", "all_tied", "tie", "weighted",
             "adjacent", "one_class", "zero_weight")) {
  f <- fixtures[[id]]
  interval <- if (is.null(f$input$interval)) c(0, 1) else unlist(f$input$interval)
  z <- suppressWarnings(ranking_curves(unlist(f$input$y), unlist(f$input$x),
                                       weights = unlist(f$input$w), fpr_range = interval))
  for (name in intersect(names(f$expected), names(fields))) {
    value <- z[[fields[[name]]]]
    expected <- f$expected[[name]]
    if (is.null(expected)) stopifnot(identical(value, NA_real_)) else
      stopifnot(abs(value - expected) < 1e-12)
  }
  cat(id, "ROC, raw partial, KS, AP, trapezoidal PR", z$auc, z$pauc, z$ks,
      z$average_precision, z$pr_auc_trapezoid, "\n")
}

# Independent small-case reference. Reclassify all rows at every distinct
# threshold. Integrate each clipped linear segment by its midpoint height.
reference <- function(y, x, w, interval) {
  cuts <- c(Inf, sort(unique(x[w > 0]), decreasing = TRUE))
  mass <- function(label) vapply(cuts, function(t) sum(w[y == label & x >= t]), 0)
  tp <- mass(1)
  fp <- mass(0)
  tpr <- tp / sum(w[y == 1])
  fpr <- fp / sum(w[y == 0])
  precision <- c(1, (tp / (tp + fp))[-1])
  points <- data.frame(threshold = cuts, tp, fp, fpr, tpr, recall = tpr, precision)
  boundaries <- sort(unique(c(interval, fpr[fpr > interval[1] & fpr < interval[2]])))
  heights <- vapply(seq_len(length(boundaries) - 1L), function(i) {
    mid <- mean(boundaries[i + 0:1])
    j <- max(which(fpr < mid))
    tpr[j] + (mid - fpr[j]) * (tpr[j + 1L] - tpr[j]) / (fpr[j + 1L] - fpr[j])
  }, 0)
  area <- sum(diff(boundaries) * heights)
  ap <- sum(diff(tpr) * precision[-1])
  trapezoid <- sum(diff(tpr) * (precision[-1] + head(precision, -1)) / 2)
  list(points = points, values = c(auc_pairs(y, x, w), area,
       max(abs(tpr - fpr)), ap, trapezoid))
}

summaries <- function(z) c(z$auc, z$pauc, z$ks, z$average_precision, z$pr_auc_trapezoid)
set.seed(1401)
worst <- 0
for (trial in 1:300) {
  n <- 4L + trial %% 39L
  y <- c(0:1, sample(0:1, n - 2L, replace = TRUE))
  score <- sample(c(-1e308, -.2, -0, 0, .5, .5 + .Machine$double.eps / 2, 1e308),
                  n, replace = TRUE)
  lower <- trial %% 2L == 0
  direction <- if (lower) "lower" else "higher"
  x <- if (lower) -score else score
  w <- if (trial %% 3L == 0) runif(n)^2 else sample(0:4, n, replace = TRUE)
  w[1:3] <- c(2, 3, 0)
  interval <- sort(runif(2))
  ref <- reference(y, score, w, interval)
  if (lower) ref$points$threshold <- -ref$points$threshold
  z <- ranking_curves(y, x, weights = w, direction = direction, fpr_range = interval)
  stopifnot(identical(z$points$threshold, ref$points$threshold),
            isTRUE(all.equal(z$points, ref$points, tolerance = 1e-12)))
  at <- match(z$ks_threshold, ref$points$threshold)
  gaps <- ref$points$tpr - ref$points$fpr
  stopifnot(abs(gaps[at] - z$ks_signed) < 1e-12, abs(z$ks_signed) == z$ks)
  i <- sample.int(n)
  permuted <- ranking_curves(y[i], x[i], weights = w[i], direction = direction, fpr_range = interval)
  scaled <- ranking_curves(y, x, weights = 3.7 * w, direction = direction, fpr_range = interval)
  full <- ranking_curves(y, x, weights = w, direction = direction)
  err <- c(summaries(z) - ref$values, summaries(permuted) - ref$values,
           summaries(scaled) - ref$values,
           full$pauc - auc(y, x, weights = w, direction = direction))
  if (trial %% 3L != 0) {
    copies <- rep(seq_len(n), w)
    repeated <- ranking_curves(y[copies], x[copies], direction = direction, fpr_range = interval)
    err <- c(err, summaries(repeated) - ref$values)
    stopifnot(identical(z$points, repeated$points))
  }
  if (any(!is.finite(err)) || max(abs(err)) > 1e-12)
    stop("Curve discrepancy at trial ", trial)
  worst <- max(worst, abs(err))
}
cat("300 direct threshold comparisons, 200 literal replications, maximum absolute error",
    worst, "\n")

set.seed(1)
for (trial in 1:200) {
  z <- ranking_curves(0:1, rep(.3, 2), weights = runif(2))
  stopifnot(z$ks == 0, z$ks_threshold == Inf, z$auc == .5)
}
cat("200 fractional all-tied cases retained the origin at KS zero\n")

# The public validator rejects an overflowing combined weight. A reusable
# block table can still have finite class totals whose sum exceeds DBL_MAX.
points <- getFromNamespace("curve_points_", "ModelMetrics")
wide <- points(matrix(c(1, 1e308, 1e308), nrow = 1L), 0, 1)
stopifnot(identical(wide$precision, c(1, .5)), wide$auc == .5, wide$ks_signed == 0)
cat("Checked precision with two finite class totals that overflow when added\n")
