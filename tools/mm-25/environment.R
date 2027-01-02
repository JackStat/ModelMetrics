# Describe the computer and the software. Usage: Rscript tools/mm-25/environment.R CANDIDATE
a <- commandArgs(TRUE)
ask <- function(...) tryCatch(suppressWarnings(system2(..., stdout = TRUE, stderr = FALSE))[1], error = function(e) NA)
cpu <- switch(Sys.info()[["sysname"]], Darwin = ask("sysctl", c("-n", "machdep.cpu.brand_string")),
              Linux = sub(".*: ", "", grep("^model name", readLines("/proc/cpuinfo"), value = TRUE)[1]), Sys.getenv("PROCESSOR_IDENTIFIER"))
compiler <- strsplit(ask(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX17")), " ")[[1]]
version <- function(p) if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else "not installed"
packages <- c("Rcpp", "data.table", "pROC", "ROCR", "Metrics", "caret", "yardstick")
threads <- if (requireNamespace("data.table", quietly = TRUE)) data.table::getDTthreads() else NA
cat(paste0(c("date", "commit", "system", "processor", "processors", "R", "compiler", "flags", "data.table threads by default", packages), ": ",
           c(format(Sys.Date()), ask("git", c("rev-parse", "HEAD")), paste(Sys.info()[c("sysname", "release", "machine")], collapse = " "), cpu,
             parallel::detectCores(), R.version.string, ask(compiler[1], "--version"),
             ask(file.path(R.home("bin"), "R"), c("CMD", "config", "CXX17FLAGS")), threads, vapply(packages, version, ""))), sep = "\n")
