# Run in separate processes against the MM-05 and MM-06 installed archives.
lib <- normalizePath(commandArgs(TRUE)[1L], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
show_metric <- function(x) {
  cat(deparse1(substitute(x)), "\n", sep = "")
  tryCatch(print(x), error = function(e) cat("Error ", conditionMessage(e), "\n", sep = ""))
}
options(warn = 1)
y <- 0:1
x <- c(.5, .9)
show_metric(confusionMatrix(y, x))
show_metric(specificity(y, x))
show_metric(mcc(y, x, .5))
show_metric(kappa(y, x))
show_metric(confusionMatrix(y, x, inclusive = TRUE))
show_metric(precision(y, c(.1, .3)))
show_metric(npv(y, c(.8, .9)))
show_metric(f1Score(c(0, 0), c(.1, .3)))
show_metric(ce(y, x))
show_metric(ce(y, x, type = "probability"))
