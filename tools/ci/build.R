# Build the checkout, then inspect and install only the resulting source archive.
dir.create("artifacts", showWarnings = FALSE)
root <- normalizePath(".", winslash = "/")
setwd("artifacts")
r <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
cmd <- function(...) {
  status <- system2(r, c("CMD", ...))
  if (status != 0L) stop("R CMD failed with exit status ", status)
}
cmd("build", "--no-manual", shQuote(root))
version <- read.dcf("../DESCRIPTION", fields = "Version")[1, 1]
archive <- paste0("ModelMetrics_", version, ".tar.gz")
files <- untar(archive, list = TRUE)
writeLines(files, "manifest.txt")
# Keep the allowlist narrow so that new top-level development folders require review.
bad <- files[!grepl("^ModelMetrics/($|DESCRIPTION$|NAMESPACE$|NEWS[.]md$|README[.]md$|(R|src|man|data|tests|inst|vignettes|build)/)", files) |
             grepl("[.](o|so|dll|dylib|gcda|gcno|zip|exe)$", files, ignore.case = TRUE)]
if (length(bad)) stop("Unexpected archive entries: ", paste(bad, collapse = ", "))
writeLines(archive, "archive.txt")
dir.create("library", showWarnings = FALSE)
cmd("INSTALL", "--library=library", archive)
lib <- normalizePath("library")
.libPaths(c(lib, .libPaths()))
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == normalizePath("library/ModelMetrics"),
          as.character(packageVersion("ModelMetrics")) == version)
writeLines(capture.output(sessionInfo()), "sessionInfo.txt")
example("ce", package = "ModelMetrics", lib.loc = lib, character.only = TRUE)
