# Use the exact upstream source versions recorded in the index, in separate R processes.
args <- commandArgs(TRUE)
.libPaths(c(normalizePath(args[1]), normalizePath(args[2]), .libPaths()))
library(ModelMetrics, lib.loc = args[1], warn.conflicts = FALSE)
pkg <- args[3]
tests <- c(Dyn4cast = "test-MLMetrics.R", bigstatsr = "test-AUC.R", interflex = "test-cran-smoke.R")
suppressPackageStartupMessages(library(pkg, character.only = TRUE))
path <- file.path(pkg, "tests", "testthat", tests[[pkg]])
src <- file.path(args[4], paste0(pkg, "_", packageDescription(pkg)$Version, ".tar.gz"))
stage <- tempfile("test-")
dir.create(stage)
untar(src, files = path, exdir = stage)
SEED <- 1234L
set.seed(SEED)
cat(pkg, tests[[pkg]], "with ModelMetrics", packageDescription("ModelMetrics")$Version, "\n")
testthat::test_file(file.path(stage, path), reporter = "summary", stop_on_failure = TRUE)
