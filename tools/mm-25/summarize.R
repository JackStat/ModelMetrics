# One line per case, size and thread setting. Usage: Rscript tools/mm-25/summarize.R OUT
# `review` marks a case that is more than 10% and 0.1 ms slower than either
# 1.x build in all three rounds, or any answer of the candidate that differs.
out <- commandArgs(TRUE)[1]
t <- read.delim(file.path(out, "times.tsv"), quote = "", stringsAsFactors = FALSE)
builds <- c("cran", "github", "candidate")
key <- unique(t[c("case", "rows", "threads")])
number <- function(x) signif(x, 4)
rows <- lapply(seq_len(nrow(key)), function(i) {
  d <- merge(t, key[i, ])
  part <- lapply(builds, function(b) d[d$build == b, ])
  ms <- vapply(part, function(x) median(x$ms), 0)
  spread <- vapply(part, function(x) IQR(x$ms, na.rm = TRUE), 0)
  by_round <- vapply(part, function(x) vapply(1:3, function(r) median(x$ms[x$round == r]), 0), numeric(3))
  slower <- vapply(1:2, function(b) all(by_round[, 3] > 1.1 * by_round[, b] & by_round[, 3] > by_round[, b] + .1), NA)
  status <- vapply(part, function(x) paste(unique(x$status), collapse = ";"), "")
  bytes <- vapply(part, function(x) max(-1, x$bytes, na.rm = TRUE), 0)
  data.frame(key[i, ], cran_ms = number(ms[1]), github_ms = number(ms[2]), candidate_ms = number(ms[3]),
             times_cran = number(ms[1] / ms[3]), times_github = number(ms[2] / ms[3]),
             cran_iqr = number(spread[1]), github_iqr = number(spread[2]), candidate_iqr = number(spread[3]),
             cran_bytes = bytes[1], github_bytes = bytes[2], candidate_bytes = bytes[3],
             cran_gap = signif(max(part[[1]]$gap), 3), github_gap = signif(max(part[[2]]$gap), 3),
             candidate_gap = signif(max(part[[3]]$gap), 3), cran = status[1], github = status[2], candidate = status[3],
             trials = min(vapply(part, nrow, 0L)),
             review = paste(c(if (any(slower %in% TRUE)) "slower", if (status[3] != "agrees") "answer"), collapse = ";"),
             row.names = NULL)
})
table <- do.call(rbind, rows)
table[c("cran_bytes", "github_bytes", "candidate_bytes")] <-
  lapply(table[c("cran_bytes", "github_bytes", "candidate_bytes")], function(x) ifelse(x < 0, NA, x))
write.table(table, file.path(out, "summary.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
options(width = 200, scipen = 20)
one <- table[table$threads == "one", ]
print(one[c("case", "rows", "cran_ms", "github_ms", "candidate_ms", "times_cran", "times_github", "cran", "candidate", "review")], row.names = FALSE)
cat("\nDefault data.table threads\n")
print(table[table$threads == "default", c("case", "rows", "cran_ms", "github_ms", "candidate_ms", "times_cran")], row.names = FALSE)
cat("needs review:", sum(nzchar(table$review)), "\n")
