# Run from the repository root after tools/ci/build.R.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
sweep <- getFromNamespace(".threshold_sweep", "ModelMetrics")
source("tests/testthat/helper-thresholds.R")

same <- function(x, expected) {
  if (!isTRUE(all.equal(unname(x), unname(expected), tolerance = 1e-12)))
    stop("Observed ", toString(x), " instead of ", toString(expected))
}
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(z) z$id, character(1))
aliases <- c(recall = "sensitivity", f1Score = "f1", balancedAccuracy = "balanced_accuracy",
             youdenJ = "youden_j", lrPlus = "lr_plus", lrMinus = "lr_minus",
             diagnosticOdds = "diagnostic_odds")
for (id in c("boundary", "boundary_inclusive", "no_predicted_positive", "mixed_counts")) {
  fixture <- fixtures[[id]]
  input <- fixture$input
  cut <- if (is.null(input$cutoff)) .5 else input$cutoff
  result <- sweep(unlist(input$y), unlist(input$x), cut, inclusive = isTRUE(input$inclusive))
  stopifnot(length(fixture$expected) > 0)
  for (field in names(fixture$expected)) {
    name <- if (field %in% names(aliases)) aliases[[field]] else field
    value <- fixture$expected[[field]]
    same(result$thresholds[[name]], if (is.null(value)) NA_real_ else value)
  }
  cat(id, length(fixture$expected), "fixture values passed\n")
}

# Enumerate every table with 0 through 3 units in each cell. Rows with a
# score on the boundary switch sides. Flip score direction independently.
grid <- expand.grid(tp = 0:3, fp = 0:3, fn = 0:3, tn = 0:3)
calls <- list(precision = precision, precision = ppv, npv = npv, sensitivity = recall,
              sensitivity = tpr, sensitivity = sensitivity, specificity = tnr,
              specificity = specificity, f1 = fScore, f1 = f1Score, mcc = mcc,
              kappa = kappa, ce = ce)
y <- c(1, 0, 1, 0)
checked <- 0L
for (lower in c(FALSE, TRUE)) for (inclusive in c(FALSE, TRUE)) {
  direction <- if (lower) "lower" else "higher"
  x <- if (inclusive) c(.5, .5, .25, .25) else c(.75, .75, .5, .5)
  if (lower) x <- 1 - x
  for (i in seq_len(nrow(grid))) {
    cells <- unlist(grid[i, ])
    args <- list(actual = y, predicted = x, cutoff = .5, weights = cells,
                 direction = direction, inclusive = inclusive, type = "score")
    same(do.call(confusionMatrix, args), matrix(cells[c(4, 2, 3, 1)], 2))
    want <- direct_stats(cells)
    for (j in seq_along(calls)) {
      expected <- want[[names(calls)[j]]]
      warnings <- character()
      got <- withCallingHandlers(do.call(calls[[j]], args), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
      stopifnot(length(warnings) == as.integer(is.na(expected)))
      if (is.na(expected)) stopifnot(identical(got, NA_real_))
      same(got, expected)
      checked <- checked + 1L
    }
  }
}
cat(4L * nrow(grid), "matrices and", checked, "scalar results and warning counts passed\n")
