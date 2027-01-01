# Usage from tools/mm-01: Rscript --vanilla observe.R library version output mode
args <- commandArgs(TRUE)
stopifnot(length(args) == 4L)
lib <- normalizePath(args[1], mustWork = TRUE)
out <- args[3]
mode <- args[4]
.libPaths(c(lib, ".local/extras", .libPaths()))
ns <- loadNamespace("ModelMetrics", lib.loc = lib)
path <- normalizePath(file.path(lib, "ModelMetrics"), mustWork = TRUE)
dll <- normalizePath(getLoadedDLLs()[["ModelMetrics"]][["path"]], mustWork = TRUE)
desc <- packageDescription("ModelMetrics", lib.loc = lib)
stopifnot(desc$Version == args[2], normalizePath(getNamespaceInfo(ns, "path")) == path,
          normalizePath(find.package("ModelMetrics")) == path,
          startsWith(dll, paste0(path, "/libs/")))
cat("ModelMetrics", desc$Version, "\nNamespace:", path, "\nDLL:", dll, "\n")
options(warn = 1, width = 100)
set.seed(1234)
if (mode == "api") {
  writeLines(capture.output(print(desc)), file.path(out, "packageDescription.txt"))
  source("api.R")
} else if (mode %in% c("caret", "direct")) {
  source("issue23.R")
} else stop("Unknown mode")
writeLines(capture.output(sessionInfo()), file.path(out, paste0(mode, "-sessionInfo.txt")))
