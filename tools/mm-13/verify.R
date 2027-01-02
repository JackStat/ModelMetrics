# Compare the installed archive with literal event/non-event pairs.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tests/testthat/helper-ranking.R")
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")

for (id in c("tie", "weighted", "all_tied", "one_class", "zero_weight")) {
  f <- fixtures[[id]]
  y <- unlist(f$input$y)
  x <- unlist(f$input$x)
  w <- unlist(f$input$w)
  observed <- suppressWarnings(c(auc(y, x, weights = w), gini(y, x, weights = w),
                                 somers_d(y, x, weights = w)))
  if (is.null(f$expected$auc)) {
    stopifnot(identical(observed, rep(NA_real_, 3L)))
  } else {
    expected <- c(f$expected$auc, rep(f$expected$gini, 2))
    stopifnot(length(expected) == 3L, max(abs(observed - expected)) < 1e-12)
  }
  cat(id, "AUC, Gini and Somers' D", observed, "\n")
}

if (.Machine$sizeof.pointer == 8L && getRversion() >= "3.5.0") {
  huge <- seq_len(.Machine$integer.max + 1)
  native <- getFromNamespace("weighted_auc_", "ModelMetrics")
  stopifnot(tryCatch({ native(huge, huge, huge); FALSE },
                     error = function(e) grepl("INT_MAX", conditionMessage(e))))
}

# Compute signed comparisons directly, without subtracting one from twice
# the package AUC. Only pairs with different outcomes enter the denominator.
signed_pairs <- function(y, x, w) {
  a <- y == 1
  event <- w[a] / sum(w[a])
  other <- w[!a] / sum(w[!a])
  wins <- outer(x[a], x[!a], ">")
  losses <- outer(x[a], x[!a], "<")
  sum(outer(event, other) * (wins - losses))
}
set.seed(1301)
worst <- 0
for (trial in 1:200) {
  n <- 4L + trial %% 51L
  y <- c(0:1, sample(0:1, n - 2L, replace = TRUE))
  x <- sample(c(-1e308, -1, 0, .5, .5 + .Machine$double.eps / 2, 1, 1e308),
              n, replace = TRUE)
  i <- sample.int(n)
  for (integer_weights in c(TRUE, FALSE)) {
    w <- if (integer_weights) sample(0:5, n, replace = TRUE) else runif(n)^4
    w[1:3] <- c(2, 3, 0)
    ref <- signed_pairs(y, x, w)
    a <- auc_pairs(y, x, w)
    check <- function(y, x, w = NULL) {
      c(auc(y, x, weights = w) - a, gini(y, x, weights = w) - ref,
        somers_d(y, x, weights = w) - ref)
    }
    err <- c(check(y, x, w), check(y[i], x[i], w[i]), check(y, x, 3.7 * w),
             check(y, x, w * ifelse(y == 1, 1e-275, 1e275)),
             check(y[w > 0], x[w > 0], w[w > 0]),
             gini(y, x, weights = w, direction = "lower") + ref,
             somers_d(y, x, weights = w, event = 0) + ref)
    if (integer_weights) {
      index <- rep(seq_len(n), w)
      err <- c(err, check(y[index], x[index]), auc_ranks(y[index], x[index]) - a)
    }
    if (any(!is.finite(err)) || max(abs(err)) > 1e-12)
      stop("Weighted ranking discrepancy at trial ", trial, ", integer weights ", integer_weights)
    worst <- max(worst, abs(err))
  }
}
cat("200 integer and 200 fractional cases passed, maximum absolute error", worst, "\n")
