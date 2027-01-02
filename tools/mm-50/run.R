# Run from the repo root via benchmark.py. Every route uses the same held-out scores.
out <- "artifacts/mm-50"
.libPaths(c("artifacts/library", file.path(out, "library"), .libPaths()))
suppressPackageStartupMessages(library(ModelMetrics))
stopifnot(normalizePath(find.package("ModelMetrics")) == normalizePath("artifacts/library/ModelMetrics"))
sweep_counts <- getFromNamespace(".threshold_sweep", "ModelMetrics")
derive <- getFromNamespace(".threshold_measures", "ModelMetrics")
source("tests/testthat/helper-thresholds.R")
args <- commandArgs(TRUE)
scenario <- args[1]
route <- args[2]
stem <- file.path(out, paste(scenario, route, sep = "-"))
fit <- readRDS(file.path(out, "fit.rds"))
p <- fit$pred
cuts <- seq(.01, .99, by = .01)
if (scenario != "caret") {
  # Increase cohort size and cardinality without refitting or changing group membership.
  set.seed(5050)
  p <- p[rep(seq_len(nrow(p)), 200), ]
  p$Class1 <- runif(nrow(p))
  if (scenario == "single") cuts <- .5
}
y <- as.integer(p$obs == "Class1")
x <- p$Class1
key <- p[c("Resample", "parameter")]
folds <- split(seq_along(x), factor(p$Resample, levels = unique(p$Resample)))
metrics <- c("sensitivity", "specificity", "precision", "accuracy", "f1",
             "kappa", "balanced_accuracy", "youden_j")
caret_names <- c("Sensitivity", "Specificity", "Precision", "Accuracy", "F1",
                 "Kappa", "Balanced Accuracy", "J")
macro <- function(m) {
  m <- as.matrix(m[, metrics, drop = FALSE])
  vapply(seq_along(cuts), function(j) {
    colMeans(m[seq(j, nrow(m), by = length(cuts)), , drop = FALSE], na.rm = TRUE)
  }, numeric(length(metrics)))
}

# Do the independent check outside the timed region and verify every cell.
if (route == "verify") {
  for (inc in c(FALSE, TRUE)) {
    got <- sweep_counts(y, x, cuts, group = key, inclusive = inc)
    stopifnot(all(got$groups$score_sorts == as.integer(length(cuts) > 1)))
    ref <- do.call(rbind, lapply(folds, function(i) direct_table(y[i], x[i], cuts, inclusive = inc)))
    values <- as.matrix(got$thresholds[, -(1:2)])
    stopifnot(identical(colnames(values), colnames(ref)),
              isTRUE(all.equal(unname(values), unname(ref), tolerance = 1e-12)))
    cat("inclusive", inc, "verified", nrow(values), "rows,", ncol(values), "columns\n")
    if (!inc) {
      strict <- values[, 1:4]
      saveRDS(macro(ref), file.path(out, paste0(scenario, "-reference.rds")))
    } else {
      cat(scenario, "rows changing under >= instead of >",
          sum(rowSums(strict != values[, 1:4]) > 0), "\n")
    }
  }
}
if (route == "verify") quit(status = 0L)
reference <- readRDS(file.path(out, paste0(scenario, "-reference.rds")))
repeated <- function(legacy) {
  ids <- split(seq_along(x), factor(p$Resample, levels = unique(p$Resample)))
  cells <- do.call(rbind, lapply(ids, function(i) {
    a <- y[i]
    b <- x[i]
    w <- rep(1, length(i))
    t(vapply(cuts, function(cut) {
      if (!legacy) return(direct_counts(a, b, cut, w))
      m <- ModelMetrics::confusionMatrix(a, b, cut)
      c(tp = m[2, 2], fp = m[2, 1], fn = m[1, 2], tn = m[1, 1])
    }, numeric(4)))
  }))
  macro(derive(as.data.frame(cells)))
}
yard <- function() {
  ids <- split(seq_along(x), factor(p$Resample, levels = unique(p$Resample)))
  m <- do.call(rbind, lapply(ids, function(i) {
    obs <- p$obs[i]
    t(vapply(cuts, function(cut) {
      pred <- factor(ifelse(x[i] > cut, "Class1", "Class2"), levels = levels(obs))
      c(sensitivity = yardstick::sens_vec(obs, pred, event_level = "first"),
        specificity = yardstick::spec_vec(obs, pred, event_level = "first"),
        precision = yardstick::precision_vec(obs, pred, event_level = "first"),
        accuracy = yardstick::accuracy_vec(obs, pred),
        f1 = yardstick::f_meas_vec(obs, pred, event_level = "first"),
        kappa = yardstick::kap_vec(obs, pred),
        balanced_accuracy = yardstick::bal_accuracy_vec(obs, pred, event_level = "first"),
        youden_j = yardstick::j_index_vec(obs, pred, event_level = "first"))
    }, numeric(length(metrics))))
  }))
  macro(m)
}
report <- switch(route,
  sweep = function() macro(sweep_counts(y, x, cuts, group = key)$thresholds),
  direct = function() repeated(FALSE),
  legacy = function() repeated(TRUE),
  yardstick = yard,
  caret = function() {
    z <- caret::thresholder(fit, threshold = cuts, statistics = caret_names)
    stopifnot(isTRUE(all.equal(z$prob_threshold, cuts)))
    t(as.matrix(z[, caret_names]))
  })
result <- report()
same <- isTRUE(all.equal(unname(reference), unname(result), tolerance = 1e-12))
if (!same) {
  bad <- xor(is.na(result), is.na(reference)) | abs(result - reference) > 1e-12
  print(which(bad, arr.ind = TRUE))
  stop("Different macro estimates")
}
cat(route, "agrees on all", length(reference), "macro estimates\n")
# Warm code before timing. Profile allocations separately from repeated timings.
batch <- if (scenario == "caret" && route %in% c("sweep", "direct", "legacy")) 20L else 1L
elapsed <- replicate(5, {
  gc()
  system.time(for (i in seq_len(batch)) invisible(report()), gcFirst = FALSE)[["elapsed"]] / batch
})
Rprofmem(paste0(stem, ".mem"))
invisible(report())
Rprofmem(NULL)
writeLines(sprintf("%.8f", elapsed), paste0(stem, ".times"))
