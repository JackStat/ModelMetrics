# Medians over every batch, and a flag for each change that needs a review:
# more than 10% and 0.1 ms slower, or 15% more peak memory, on all three runs.
out <- commandArgs(TRUE)[1]
t <- read.delim(file.path(out, "times.tsv"), header = FALSE,
                col.names = c("build", "call", "rows", "batch", "ms", "bytes"))
t$run <- ave(t$ms, t$build, t$call, t$rows, t$batch, FUN = seq_along)
both <- unique(t[c("call", "rows")])
rows <- lapply(seq_len(nrow(both)), function(i) {
  d <- t[t$call == both$call[i] & t$rows == both$rows[i], ]
  part <- split(d, d$build)
  runs <- sapply(part, function(x) tapply(x$ms, x$run, median))
  slower <- all(runs[, "after"] > 1.1 * runs[, "before"] & runs[, "after"] > runs[, "before"] + .1)
  m <- vapply(part, function(x) median(x$ms), 0)
  spread <- vapply(part, function(x) IQR(x$ms), 0)
  data.frame(call = both$call[i], rows = both$rows[i], before_ms = m[["before"]], after_ms = m[["after"]],
             ratio = m[["before"]] / m[["after"]], before_iqr = spread[["before"]], after_iqr = spread[["after"]],
             before_bytes = part$before$bytes[1], after_bytes = part$after$bytes[1],
             review = if (slower) "slower" else "")
})
times <- do.call(rbind, rows)
p <- read.delim(file.path(out, "peak.tsv"), header = FALSE, col.names = c("build", "call", "rows", "bytes"))
m <- aggregate(bytes ~ build + call + rows, p, median)
memory <- merge(m[m$build == "before", -1], m[m$build == "after", -1], by = c("call", "rows"), suffixes = c("_before", "_after"))
more <- vapply(seq_len(nrow(memory)), function(i) {
  x <- split(p$bytes[p$call == memory$call[i]], p$build[p$call == memory$call[i]])
  min(x$after) > 1.15 * max(x$before)
}, NA)
memory$review <- ifelse(more, "larger", "")
round_to <- function(x) { num <- vapply(x, is.double, NA); x[num] <- lapply(x[num], signif, 4); x }
write.table(round_to(times), file.path(out, "calls.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
write.table(memory, file.path(out, "memory.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
options(width = 160)
print(round_to(times), row.names = FALSE)
memory[3:4] <- round(memory[3:4] / 2^20, 1)
print(memory, row.names = FALSE)
cat("needs review:", sum(times$review != "") + sum(memory$review != ""), "\n")
