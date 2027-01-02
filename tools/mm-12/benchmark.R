# Run from the repository root. See README.md for the two isolated libraries.
args <- commandArgs(TRUE)
source("tools/mm-12/inputs.R")
source("tests/testthat/helper-ranking.R")
library(parallel)
previous <- normalizePath(args[1], mustWork = TRUE)
current <- normalizePath("artifacts/library", mustWork = TRUE)
stopifnot(previous != current)
out <- args[2]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
load_auc <- function(lib) {
  ns <- loadNamespace("ModelMetrics", lib.loc = lib)
  stopifnot(normalizePath(getNamespaceInfo(ns, "path")) == file.path(lib, "ModelMetrics"))
  assign("installed", getExportedValue(ns, "auc"), .GlobalEnv)
  TRUE
}
load_auc(current)
for (f in c("candidate.cpp", "auc_core.hpp")) {
  hashes <- read.delim("tools/mm-03/evidence/sources.tsv")
  stopifnot(digest::digest(file = file.path("artifacts/prototype", f), algo = "sha256") ==
              hashes$sha256[hashes$file == f])
}
Rcpp::sourceCpp("artifacts/prototype/candidate.cpp", cacheDir = "artifacts/cache")
Sys.setenv(PKG_CPPFLAGS = paste0('-I"', normalizePath("src"), '"'))
Rcpp::sourceCpp("tools/mm-12/route.cpp", cacheDir = "artifacts/cache", rebuild = TRUE)

prepare <- function(n, shape) {
  d <<- inputs(n, shape)
  installed(d$y, d$x)
}
measure <- function(reps, prototype = FALSE) {
  f <- if (prototype) auc_fast else installed
  y <- d$y
  x <- d$x
  invisible(gc())
  if (!reps) {
    log <- tempfile()
    Rprofmem(log)
    f(y, x)
    Rprofmem(NULL)
    bytes <- sum(as.numeric(sub(" .*", "", grep("^[0-9]", readLines(log), value = TRUE))))
    unlink(log)
    return(bytes)
  }
  start <- Sys.time()
  for (i in seq_len(reps)) f(y, x)
  as.numeric(difftime(Sys.time(), start, units = "secs")) * 1000 / reps
}

run <- function() {
  worker <- makePSOCKcluster(1L)
  on.exit(stopCluster(worker))
  clusterExport(worker, "inputs")
  clusterCall(worker, load_auc, previous)
  for (n in as.integer(strsplit(args[3], ",")[[1]])) {
    for (shape in strsplit(args[4], ",")[[1]]) {
      candidate <- prepare(n, shape)
      baseline <- clusterCall(worker, prepare, n, shape)[[1]]
      prototype <- auc_fast(d$y, d$x)
      reference <- auc_ranks(d$y, d$x)
      delta <- max(abs(c(candidate, baseline, prototype) - reference))
      stopifnot(delta <= 1e-12)
      route <- selected_route(d$y, d$x)
      reps <- ceiling(300000 / n)
      methods <- list(mm11 = function(r) clusterCall(worker, measure, r)[[1]],
                      mm12 = function(r) measure(r), prototype = function(r) measure(r, TRUE))
      bytes <- vapply(methods, function(f) f(0L), 0)
      times <- matrix(0, 9L, 3L, dimnames = list(NULL, names(methods)))
      for (i in seq_len(nrow(times))) {
        for (j in if (i %% 2) 1:3 else 3:1) times[i, j] <- methods[[j]](reps)
      }
      rows <- data.frame(n, shape, route, method = names(methods), reps,
                         median_ms = apply(times, 2, median), iqr_ms = apply(times, 2, IQR),
                         bytes, delta, t(times))
      print(rows[, 1:9], digits = 4)
      names(rows)[10:18] <- paste0("batch", 1:9)
      write.table(rows, file.path(out, paste0(n, "-", shape, ".tsv")),
                  sep = "\t", quote = FALSE, row.names = FALSE)
    }
  }
}
run()
