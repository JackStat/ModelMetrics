# Run once in a fresh process for each installed archive.
lib <- normalizePath(commandArgs(TRUE)[1L], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
cat("ModelMetrics ", as.character(packageVersion("ModelMetrics")), " on ", R.version.string, "\n", sep = "")
show_loss <- function(expr) {
  value <- tryCatch(sprintf("%.17g", expr), error = function(e) conditionMessage(e))
  cat(deparse1(substitute(expr)), " -> ", value, "\n", sep = "")
}
show_loss(logLoss(5, 5, "poisson"))
show_loss(logLoss(0, 0, "poisson"))
show_loss(logLoss(2, 0, "poisson"))
show_loss(logLoss(1000, 1000, "poisson"))
show_loss(logLoss(0, 0))
show_loss(logLoss(0, 1e-12))
show_loss(logLoss(1, 0))
show_loss(logLoss(0, 1))
show_loss(logLoss(0, -.1))
show_loss(logLoss(c(2, 5), c(0, 5), "poisson", weights = c(0, 1)))
