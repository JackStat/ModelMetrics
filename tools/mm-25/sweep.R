# The threshold table of a tuning run, as in caret::thresholder(): 99 cutoffs
# on ten held-out folds of 500 rows, then means over the folds. Uses the
# predictions saved by MM-50. Usage: Rscript tools/mm-25/sweep.R LIBRARY OUT.tsv [BATCHES]
a <- commandArgs(TRUE)
library(ModelMetrics, lib.loc = a[1], warn.conflicts = FALSE)
batches <- if (is.na(a[3])) 9L else as.integer(a[3])
d <- read.delim("tools/mm-50/evidence/predictions.tsv", stringsAsFactors = FALSE)
cuts <- as.numeric(readLines("tools/mm-50/evidence/cutoffs.txt"))
y <- as.integer(d$obs == "Class1"); p <- d$Class1
fold <- factor(d$Resample, levels = unique(d$Resample))
obs <- factor(d$obs, levels = c("Class1", "Class2"))
stats <- c("Sensitivity", "Specificity", "Precision", "Accuracy", "F1", "Kappa", "Balanced Accuracy", "J")
own <- c("sensitivity", "specificity", "precision", "accuracy", "f1Score", "kappa", "balancedAccuracy", "youdenJ")
from_cells <- function(tp, fp, fn, tn) {
  sens <- tp / (tp + fn); spec <- tn / (tn + fp); n <- tp + fp + fn + tn
  cbind(sens, spec, ifelse(tp + fp > 0, tp / (tp + fp), NA), (tp + tn) / n, 2 * tp / (2 * tp + fp + fn),
        2 * (tp * tn - fp * fn) / ((tp + fp) * (fp + tn) + (tp + fn) * (fn + tn)), (sens + spec) / 2, sens + spec - 1)
}
# One row per cutoff and one column per statistic. `m` runs through the cutoffs within each fold.
over_folds <- function(m) t(vapply(seq_along(cuts), function(j) colMeans(m[seq(j, nrow(m), by = length(cuts)), , drop = FALSE], na.rm = TRUE), numeric(8)))
each <- function(f) do.call(rbind, lapply(split(seq_along(y), fold), function(i) t(vapply(cuts, function(cut) f(i, cut), numeric(4)))))
routes <- list(
  ModelMetrics = function() over_folds(as.matrix(
    modelMetrics(y, p, own, group_by = data.frame(fold), thresholds = cuts)$details$thresholds[own])),
  `repeated confusionMatrix()` = function() {
    m <- each(function(i, cut) { z <- ModelMetrics::confusionMatrix(y[i], p[i], cut); c(z[2, 2], z[2, 1], z[1, 2], z[1, 1]) })
    over_folds(from_cells(m[, 1], m[, 2], m[, 3], m[, 4]))
  },
  `base R` = function() {
    m <- each(function(i, cut) c(sum(y[i] == 1 & p[i] > cut), sum(y[i] == 0 & p[i] > cut), sum(y[i] == 1 & p[i] <= cut), sum(y[i] == 0 & p[i] <= cut)))
    over_folds(from_cells(m[, 1], m[, 2], m[, 3], m[, 4]))
  })
if (requireNamespace("yardstick", quietly = TRUE)) routes$yardstick <- function() over_folds(do.call(rbind, lapply(split(seq_along(y), fold), function(i)
  t(vapply(cuts, function(cut) {
    call <- factor(ifelse(p[i] > cut, "Class1", "Class2"), levels = levels(obs)); o <- obs[i]
    c(yardstick::sens_vec(o, call), yardstick::spec_vec(o, call), yardstick::precision_vec(o, call), yardstick::accuracy_vec(o, call),
      yardstick::f_meas_vec(o, call), yardstick::kap_vec(o, call), yardstick::bal_accuracy_vec(o, call), yardstick::j_index_vec(o, call))
  }, numeric(8))))))
if (requireNamespace("caret", quietly = TRUE)) {
  set.seed(1538)
  simulated <- caret::twoClassSim(500)
  # train() attaches caret, which hides functions of the same name.
  fit <- caret::train(Class ~ ., simulated, method = "glm", family = binomial(),
               trControl = caret::trainControl(method = "cv", number = 10, classProbs = TRUE, savePredictions = "final", allowParallel = FALSE))
  # Another version may simulate or split the data differently. Then there is nothing to compare.
  same <- nrow(fit$pred) == length(p) && identical(as.character(fit$pred$Resample), d$Resample) && max(abs(fit$pred$Class1 - p)) < 1e-9
  if (same) routes$caret <- function() as.matrix(caret::thresholder(fit, threshold = cuts, statistics = stats)[stats]) else
    cat("caret", as.character(packageVersion("caret")), "gives other predictions, so it is left out\n")
}
want <- routes[["base R"]]()
times <- list()
for (r in names(routes)) {
  got <- suppressWarnings(routes[[r]]())
  cat(r, "largest difference", max(abs(got - want)), "\n")
  stopifnot(identical(unname(is.na(got)), unname(is.na(want))), max(abs(got - want)) < 1e-12)
}
for (b in seq_len(batches)) for (r in names(routes)[(seq_along(routes) + b) %% length(routes) + 1]) {
  reps <- if (r == "ModelMetrics") 20 else 1
  start <- Sys.time()
  for (i in seq_len(reps)) suppressWarnings(routes[[r]]())
  times[[r]] <- c(times[[r]], 1000 * as.numeric(difftime(Sys.time(), start, units = "secs")) / reps)
}
times <- times[names(routes)]
version <- vapply(names(routes), function(r) if (r %in% c("caret", "yardstick")) as.character(packageVersion(r)) else "-", "")
table <- data.frame(route = names(routes), version, ms = signif(vapply(times, median, 0), 4), iqr = signif(vapply(times, IQR, 0), 3),
                    times_first = signif(vapply(times, median, 0) / median(times[[1]]), 4), batches)
write.table(table, a[2], sep = "\t", quote = FALSE, row.names = FALSE)
print(table, row.names = FALSE)
