# Use a disposable unpacked archive so coverage instrumentation never touches the checkout.
.libPaths(c("tools/ci/.local/library", .libPaths()))
archive <- file.path("artifacts", readLines("artifacts/archive.txt"))
stage <- tempfile("coverage-")
dir.create(stage)
untar(archive, exdir = stage)
cov <- covr::package_coverage(file.path(stage, "ModelMetrics"), type = "tests",
                              allow_failures = FALSE)
lines <- covr::tally_coverage(cov, by = "line")
dir.create("artifacts/coverage", showWarnings = FALSE)
saveRDS(cov, "artifacts/coverage/raw.rds")
lines$filename <- gsub("\\\\", "/", lines$filename)
lines <- subset(lines, !basename(filename) %in% c("RcppExports.cpp", "RcppExports.R"))
base <- Sys.getenv("COVERAGE_BASE", "HEAD")
if (!grepl("^([a-fA-F0-9]{40}|HEAD)$", base)) stop("Invalid coverage base")
# A new source file is entirely changed, including before its first local commit.
changed <- function(file) {
  spec <- paste0(base, ":", file)
  if (system2("git", c("cat-file", "-e", shQuote(spec)), stderr = FALSE) != 0L)
    return(seq_along(readLines(file, warn = FALSE)))
  diff <- system2("git", c("diff", "--no-color", "--unified=0", base, "--", shQuote(file)),
                  stdout = TRUE)
  if (!is.null(attr(diff, "status"))) stop("Unable to diff ", file)
  hunks <- grep("^@@ ", diff, value = TRUE)
  ranges <- sub("^@@ [^ ]+ [+]([0-9,]+) @@.*$", "\\1", hunks)
  unlist(lapply(strsplit(ranges, ",", fixed = TRUE), function(x) {
    seq.int(from = as.integer(x[1]), length.out = if (length(x) == 1) 1L else as.integer(x[2]))
  }))
}
if (system2("git", c("cat-file", "-e", base)) != 0L) stop("Missing coverage base")
summary <- capture.output({
  cat("covr", as.character(packageVersion("covr")), "against", base, "\n")
  for (lang in c("R", "src")) {
    x <- lines[startsWith(lines$filename, paste0(lang, "/")), c("filename", "line", "value")]
    if (!nrow(x)) stop("Missing line coverage for ", lang)
    x$changed <- FALSE
    for (file in unique(x$filename)) {
      idx <- x$filename == file
      x$changed[idx] <- x$line[idx] %in% changed(file)
    }
    label <- if (lang == "src") "native" else "R"
    write.table(x, paste0("artifacts/coverage/", label, ".tsv"), sep = "\t",
                quote = FALSE, row.names = FALSE)
    rate <- function(v) {
      if (!length(v)) return("N/A (no instrumented lines)")
      sprintf("%d/%d (%.1f%%)", sum(v > 0), length(v), 100 * mean(v > 0))
    }
    cat(label, "overall", rate(x$value), "changed", rate(x$value[x$changed]), "\n")
    for (file in unique(x$filename)) {
      miss <- x$line[x$filename == file & x$value == 0]
      if (length(miss)) cat("  Uncovered", file, paste(miss, collapse = ", "), "\n")
    }
    if (any(x$changed) && mean(x$value[x$changed] > 0) < .95)
      cat("  Review required: below proposed 95% changed-line target.\n")
  }
})
summary <- trimws(summary, which = "right")
writeLines(summary, "artifacts/coverage/summary.txt")
writeLines(summary)
