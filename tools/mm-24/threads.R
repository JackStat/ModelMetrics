# Time public calls on 1, 2, 4 and 8 threads. Usage: Rscript tools/mm-24/threads.R LIBRARY OUT
a <- commandArgs(TRUE)
library(ModelMetrics, lib.loc = a[1], warn.conflicts = FALSE)
Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
set.seed(2404)
inputs <- function(n) {
  e <- new.env()
  e$p <- runif(n)
  e$y <- as.numeric(runif(n) < .02 + .5 * e$p^2)
  e$even <- data.frame(g = sample(100L, n, TRUE))
  e$uneven <- data.frame(g = sample(100L, n, TRUE, prob = c(99, rep(1, 99))))
  e$many <- data.frame(g = sample(as.integer(n / 20), n, TRUE))
  q <- matrix(rexp(n), ncol = 10, dimnames = list(NULL, letters[1:10]))
  e$q <- q / rowSums(q)
  e$class <- factor(sample(letters[1:10], n / 10, TRUE), levels = letters[1:10])
  e
}
calls <- list(
  losses = quote(modelMetrics(y, p, c("auc", "brier", "logLoss"), type = "probability", group_by = even, threads = t)),
  ranking = quote(modelMetrics(y, p, c("auc", "ks"), group_by = even, threads = t)),
  calibration = quote(modelMetrics(y, p, c("ece", "oe"), type = "probability", group_by = even, threads = t)),
  one_large_group = quote(modelMetrics(y, p, c("auc", "ks"), group_by = uneven, threads = t)),
  groups_of_20 = quote(modelMetrics(y, p, c("auc", "brier"), type = "probability", group_by = many, threads = t)),
  ten_classes = quote(modelMetrics(class, q, c("mauc", "mlogLoss"), type = "probability", threads = t)))
rows <- list()
for (n in c(10000, 30000, 100000, 1000000)) {
  e <- inputs(n)
  for (name in names(calls)) {
    ms <- matrix(NA_real_, 11, 4, dimnames = list(NULL, c(1, 2, 4, 8)))
    reps <- max(1, round(2e5 / n))
    for (r in 0:nrow(ms)) for (t in if (r %% 2) c(1, 2, 4, 8) else c(8, 4, 2, 1)) {
      e$t <- t
      start <- Sys.time()
      for (i in seq_len(reps)) value <- eval(calls[[name]], e)
      if (r) ms[r, as.character(t)] <- 1000 * as.numeric(Sys.time() - start, units = "secs") / reps
      if (t == 1) one <- value else if (r %% 2) stopifnot(identical(value, one))
    }
    rows[[length(rows) + 1]] <- data.frame(call = name, rows = n, t(round(apply(ms, 2, median), 3)),
                                           iqr_1 = round(IQR(ms[, 1]), 3), iqr_4 = round(IQR(ms[, 3]), 3), check.names = FALSE)
  }
}
table <- do.call(rbind, rows)
names(table)[3:6] <- paste0("threads_", c(1, 2, 4, 8))
write.table(table, a[2], sep = "\t", quote = FALSE, row.names = FALSE)
print(table, row.names = FALSE)
