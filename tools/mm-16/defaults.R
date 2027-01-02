# Run once per installation so the compiled libraries stay isolated.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L, args[2] %in% c("baseline", "current"))
lib <- normalizePath(args[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
set.seed(1608)
results <- lapply(1:150, function(i) {
  k <- sample(2:9, 1)
  n <- sample(20:350, 1)
  labs <- sample(letters, k)
  y <- factor(sample(labs, n, replace = TRUE), levels = labs)
  p <- matrix(runif(n * k), n, dimnames = list(NULL, sample(labs)))
  if (i %% 2 == 0) p <- round(p, 1)
  if (i %% 3 == 0) p[seq(1, n, by = 5), 1] <- NA
  if (i %% 4 == 0) p <- as.data.frame(p)
  if (i %% 5 == 0) y[y == labs[1]] <- labs[2]
  if (i %% 6 == 0) p[, 2] <- 1
  warnings <- character()
  z <- withCallingHandlers(mauc(y, p, na_rm = TRUE), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  if (args[2] == "current") stopifnot(identical(names(z$auc), labs))
  z$auc <- unname(z$auc)
  list(z, warnings)
})
if (args[2] == "baseline") {
  saveRDS(results, "artifacts/defaults15.rds")
} else {
  stopifnot(identical(results, readRDS("artifacts/defaults15.rds")))
  cat("150 unweighted results and warnings matched MM-15 exactly after removing class names.\n")
}
