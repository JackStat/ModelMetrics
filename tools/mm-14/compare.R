# Optional local comparison. Package checks and CI do not require pROC.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tools/mm-11/cases.R")
worst <- 0
for (mode in ranking_modes) {
  d <- ranking_case(101003L, mode)
  for (w in list(NULL, rep_len(c(0, .25, 3, .1, 1, 9), length(d$y)))) {
    z <- ranking_curves(d$y, d$x, weights = w)
    a <- auc(d$y, d$x, weights = w)
    p <- z$points
    stopifnot(z$pauc == z$auc, all(diff(p$fpr) >= 0), all(diff(p$tpr) >= 0),
              all(diff(p$threshold) < 0), p$precision[1] == 1,
              tail(p$fpr, 1) == 1, tail(p$tpr, 1) == 1,
              abs(a - z$auc) < 1e-12)
    worst <- max(worst, abs(a - z$auc))
  }
}
cat(length(ranking_modes) * 2, "large full-area comparisons at 101003 rows, maximum error", worst, "\n")

# For pROC direction "<", controls score below cases. Specificity runs
# from 1 - left to 1 - right. Keep the uncorrected area on that interval.
set.seed(1411)
worst <- 0
for (i in 1:60) {
  y <- sample(rep(0:1, c(53L, 61L)))
  x <- if (i %% 2L) runif(length(y)) else sample(1:9, length(y), replace = TRUE)
  interval <- c(.17, .79)
  fit <- pROC::roc(y, x, levels = 0:1, direction = "<", quiet = TRUE, auc = FALSE)
  partial <- pROC::auc(fit, partial.auc = 1 - interval,
                       partial.auc.focus = "specificity", partial.auc.correct = FALSE)
  z <- ranking_curves(y, x, fpr_range = interval)
  err <- abs(c(z$auc - as.numeric(pROC::auc(fit)), z$pauc - as.numeric(partial)))
  stopifnot(all(err < 1e-12))
  worst <- max(worst, err)
}
cat("pROC", as.character(packageVersion("pROC")),
    "60 fixed-direction comparisons, maximum error", worst, "\n")
