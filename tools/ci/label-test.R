# Run the same test as R CMD check, changing only a disposable copy for the negative control.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
archive <- file.path("artifacts", readLines("artifacts/archive.txt"))
test <- "ModelMetrics/tests/testthat/test-label-error.R"
untar(archive, files = test, exdir = tempdir())
path <- file.path(tempdir(), test)
if (identical(commandArgs(TRUE), "--wrong")) {
  lines <- readLines(path)
  stopifnot(sum(grepl("0.25", lines, fixed = TRUE)) == 1L)
  writeLines(sub("0.25", "0.75", lines, fixed = TRUE), path)
}
testthat::test_dir(dirname(path), reporter = "summary", stop_on_failure = TRUE)
