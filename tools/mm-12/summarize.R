# Combine complete paired batches and check the proposed review thresholds.
args <- commandArgs(TRUE)
files <- list.files(args[1], pattern = "^[0-9]+-.*[.]tsv$", full.names = TRUE)
times <- do.call(rbind, lapply(files, read.delim))
rss <- read.delim(file.path(args[2], "peak.tsv"))
stopifnot(nrow(times) == 165L, nrow(rss) == 22L,
          all(table(times$n, times$shape, times$method) == 1L),
          all(table(rss$shape, rss$method) == 1L), all(rss$peak_bytes > 0),
          all(times$delta <= 1e-12), all(times$median_ms > 0))
batches <- as.matrix(times[paste0("batch", 1:9)])
stopifnot(max(abs(apply(batches, 1, median) - times$median_ms)) < 1e-8,
          max(abs(apply(batches, 1, IQR) - times$iqr_ms)) < 1e-8)
compare <- function(d) merge(subset(d, method == "mm11"), subset(d, method == "mm12"),
                             by = c("n", "shape"), suffixes = c("_old", "_new"))
t <- compare(times)
r <- compare(rss)
slow <- with(t, median_ms_new > median_ms_old * 1.10 & median_ms_new - median_ms_old > .1)
large <- with(r, peak_bytes_new > peak_bytes_old * 1.15)
print(t[slow, c("n", "shape", "route_new", "median_ms_old", "median_ms_new")])
print(r[large, c("n", "shape", "peak_bytes_old", "peak_bytes_new")])
dir.create(args[3], recursive = TRUE, showWarnings = FALSE)
save_table <- function(x, file) {
  write.table(x, file.path(args[3], file), row.names = FALSE, quote = FALSE, sep = "\t")
}
times[grep("ms$|^batch", names(times))] <- lapply(times[grep("ms$|^batch", names(times))],
                                                  round, digits = 6)
save_table(times[order(times$n, times$shape, times$method), ], "timings.tsv")
save_table(rss, "peak.tsv")
if (any(slow) || any(large)) stop("Review flagged comparisons before enabling a route")
