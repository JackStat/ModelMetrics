# Make each call in one installed build. Usage: Rscript run.R LIB CALLS.rds OUT.rds
a <- commandArgs(TRUE)
suppressPackageStartupMessages(for (p in c("rpart", "randomForest", "lme4", "gbm")) library(p, character.only = TRUE))
ns <- loadNamespace("ModelMetrics", lib.loc = a[1L])
stopifnot(normalizePath(getNamespaceInfo(ns, "path")) == normalizePath(file.path(a[1L], "ModelMetrics")))
out <- lapply(readRDS(a[2L]), function(s) {
  warnings <- NULL
  value <- tryCatch(withCallingHandlers(do.call(getExportedValue(ns, s$fn), s$args), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) structure(conditionMessage(e), class = "failed"))
  list(value = value, warnings = warnings)
})
saveRDS(out, a[3L])
