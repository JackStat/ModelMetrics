# Run in a fresh process for each package installation.
lib <- normalizePath(commandArgs(TRUE)[1L], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
cat("ModelMetrics ", as.character(packageVersion("ModelMetrics")), " on ", R.version.string, "\n", sep = "")
show <- function(label, y, p, ...) {
  display <- function(expr) {
    tryCatch(paste(sprintf("%.17g", expr), collapse = " "),
             error = function(e) paste("error", conditionMessage(e)))
  }
  cat(label, "\n", sep = "")
  cat("  mauc, then each AUC: ", display(unlist(mauc(y, p, ...))), "\n", sep = "")
  cat("  mlogLoss: ", display(mlogLoss(y, p, ...)), "\n", sep = "")
}
p <- cbind(b = c(.1, .7, .1), a = c(.8, .2, .2), c = c(.1, .1, .7))
y <- c("a", "b", "c")
show("named_classes matrix", y, p)
show("named_classes data frame", y, as.data.frame(p))
show("columns a, b, c", y, p[, c("a", "b", "c")])
show("factor levels c, b, a", factor(y, levels = rev(y)), p)
show("absent c", factor(y[1:2], levels = y), p[1:2, ])
# Never send invalid indices into legacy native code.
if ("classes" %in% names(formals(mauc))) {
  show("unknown numeric label next to 1", c(1 + .Machine$double.eps, 2, 3),
       unname(p), classes = c(2, 1, 3))
  show("unknown nonmissing label alongside a missing prediction",
       c("a", "x", "c"), replace(p, 2, NA), classes = y, na_rm = TRUE)
}
