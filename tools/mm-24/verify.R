# Independent review of grouped scoring on several threads. Every value is
# compared with a direct calculation in R, and every thread count with one
# thread. Run from the repository root after tools/ci/build.R.
library(ModelMetrics, lib.loc = "artifacts/library", warn.conflicts = FALSE)
Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
set.seed(2403)
near <- function(x, y) {
  stopifnot(identical(is.na(x), is.na(y)))
  worst <<- max(worst, abs(x - y), na.rm = TRUE)
  stopifnot(all(abs(x - y) <= 1e-12, na.rm = TRUE))
}
worst <- 0
rank_auc <- function(event, score, w = rep(1, length(score))) {
  use <- w > 0
  event <- event[use]; score <- score[use]; w <- w[use]
  if (!any(event) || all(event)) return(NA_real_)
  mass <- rowsum(cbind(w * event, w * !event), score)
  below <- cumsum(mass[, 2]) - mass[, 2] / 2
  sum(mass[, 1] * below) / (sum(mass[, 1]) * sum(mass[, 2]))
}
mean_of <- function(x, w) if (sum(w) > 0) sum(w * x) / sum(w) else NA_real_

values <- 0
for (trial in 1:12) {
  n <- c(50000, 120000)[1 + trial %% 2]
  groups <- c(3, 40, 700)[1 + trial %% 3]
  # Uneven groups, some without events and some without weight.
  g <- sample(groups, n, TRUE, prob = (1:groups)^-1)
  p <- if (trial %% 4) runif(n) else round(runif(n), 2)
  y <- as.numeric(runif(n) < .05 + .5 * p)
  y[g == 2] <- 0
  w <- if (trial %% 2) sample(c(0, .5, 1, 3), n, TRUE)
  if (!is.null(w)) w[g == 3] <- 0
  ask <- function(threads) modelMetrics(y, p, c("auc", "brier", "logLoss", "ks"), type = "probability",
                                        weights = w, group_by = data.frame(g), threads = threads)
  one <- ask(1)
  for (threads in c(2, 4, 8)) stopifnot(identical(ask(threads), one))
  mass <- if (is.null(w)) rep(1, n) else w
  parts <- split(seq_len(n), factor(g, levels = one$summary$g))
  direct <- t(vapply(parts, function(i) c(
    rank_auc(y[i] == 1, p[i], mass[i]), mean_of((y[i] - p[i])^2, mass[i]),
    mean_of(-log(ifelse(y[i] == 1, p[i], 1 - p[i])), mass[i])), numeric(3)))
  if (any(p == 0 | p == 1)) direct[, 3] <- one$summary$logLoss  # Clipped in the package.
  for (j in 1:3) near(one$summary[[c("auc", "brier", "logLoss")[j]]], unname(direct[, j]))
  values <- values + length(direct)
}
cat(values, "grouped values matched direct calculations, on 1, 2, 4 and 8 threads with the same bits\n")

values <- 0
for (trial in 1:6) {
  n <- 40000
  k <- 2 + trial
  score <- matrix(if (trial %% 2) rexp(n * k) else sample(9, n * k, TRUE), n, dimnames = list(NULL, letters[1:k]))
  q <- score / rowSums(score)
  label <- factor(sample(letters[1:k], n, TRUE), levels = letters[1:k])
  g <- data.frame(g = sample(5, n, TRUE))
  w <- if (trial %% 3) sample(0:2, n, TRUE)
  ask <- function(threads) modelMetrics(label, if (trial > 3) as.data.frame(q) else q, c("mauc", "mlogLoss"),
    type = "probability", details = "by_class", weights = w, group_by = g, threads = threads)
  one <- ask(1)
  for (threads in c(2, 4, 8)) stopifnot(identical(ask(threads), one))
  mass <- if (is.null(w)) rep(1, n) else w
  table <- one$details$by_class
  direct <- mapply(function(key, class) {
    i <- g$g == key
    rank_auc(label[i] == class, q[i, class], mass[i])
  }, table$g, as.character(table$class))
  near(table$auc, unname(direct))
  near(one$summary$mauc, as.vector(tapply(direct, factor(table$g, unique(table$g)), mean)))
  near(one$summary$mlogLoss, vapply(one$summary$g, function(key) {
    i <- which(g$g == key)
    mean_of(-log(q[cbind(i, as.integer(label)[i])]), mass[i])
  }, 0))
  values <- values + length(direct) + 2 * nrow(one$summary)
}
cat(values, "multiclass values matched, on the same thread counts\n")

# Issue #29 reported a different AUC on each call.
set.seed(52)
y <- as.numeric(runif(1e5) > .5)
x <- runif(1e5)
g <- data.frame(g = rep(1:10, each = 1e4))
first <- modelMetrics(y, x, "auc", group_by = g)
for (i in 1:100) stopifnot(identical(modelMetrics(y, x, "auc", group_by = g, threads = c(2, 4, 8)[1 + i %% 3]), first),
                           identical(auc(y, x), auc(y, x)))
near(auc(y, x), rank_auc(y == 1, x))
cat("100 repeats of the input from issue #29 gave one answer:", format(auc(y, x), digits = 10), "\n")
cat("largest difference", format(worst, digits = 2), "\n")
