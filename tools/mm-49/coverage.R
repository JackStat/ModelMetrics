args <- commandArgs(TRUE)
stage <- tempfile("mm49-")
dir.create(stage)
untar(args[1], exdir = stage)
cov <- covr::package_coverage(file.path(stage, "ModelMetrics"), type = "tests", allow_failures = FALSE)
lines <- covr::tally_coverage(cov, by = "line")
lines <- subset(lines, !basename(filename) %in% c("RcppExports.cpp", "RcppExports.R"))
for (lang in c("R", "src")) {
  x <- subset(lines, startsWith(filename, paste0(lang, "/")))
  stopifnot(nrow(x) > 0L)
  write.table(x, file.path(args[2], paste0(lang, "-coverage.tsv")), quote = FALSE, sep = "\t", row.names = FALSE)
  cat(lang, sum(x$value > 0), "/", nrow(x), "\n")
}
for (path in c("R/ce.R", "R/auc.R")) {
  x <- subset(lines, filename == path)
  cat(path, sum(x$value > 0), "/", nrow(x), "uncovered", x$line[x$value == 0], "\n")
}
stopifnot(any(lines$filename == "R/auc.R" & lines$line == 41 & lines$value > 0))
