# Run from the root after building and installing the source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tests/testthat/helper-ranking.R")
worst <- 0
close <- function(a, b, tol = 1e-12) {
  a <- as.numeric(unlist(a))
  b <- as.numeric(unlist(b))
  stopifnot(length(a) == length(b), identical(is.na(a), is.na(b)))
  gap <- abs(a - b)[!is.na(a)] / pmax(1, abs(b[!is.na(b)]))
  worst <<- max(worst, gap)
  stopifnot(all(gap <= tol))
}
set.seed(2302)
rows <- function(n) {
  z <- runif(n)
  data.frame(y = as.numeric(runif(n) < z), p = z, count = rpois(n, 2), x = rnorm(n), w = rexp(n))
}

# The losses against plain sums, at lengths around the edges of a block.
losses <- function(d, w, ...) c(
  brier(d$y, d$p, weights = w, ...), mae(d$x, d$p, weights = w, ...), rmse(d$x, d$p, weights = w, ...),
  msle(d$count, d$p, weights = w, ...), logLoss(d$y, d$p, weights = w, ...),
  logLoss(d$count, d$p + 1, "poisson", weights = w, ...))
checked <- 0
for (n in c(1:40, 511:513, 1023:1025, 5000)) for (weighted in c(FALSE, TRUE)) {
  d <- rows(n)
  w <- if (weighted) d$w else rep(1, n)
  mean_of <- function(v) sum(w * v) / sum(w)
  found <- losses(d, if (weighted) w)
  close(found, c(mean_of((d$y - d$p)^2), mean_of(abs(d$x - d$p)), sqrt(mean_of((d$x - d$p)^2)),
                 mean_of((log1p(d$count) - log1p(d$p))^2), mean_of(-log(ifelse(d$y == 1, d$p, 1 - d$p))),
                 mean_of(d$p + 1 - d$count * log(d$p + 1) + lfactorial(d$count))))
  # A missing row in every block forces the row loop, and must not move a bit.
  at <- sort(sample(3 * n, n))
  wide <- d[rep(NA_integer_, 3 * n), ]
  wide[at, ] <- d
  stopifnot(identical(found, losses(wide, if (weighted) wide$w, na_rm = TRUE)))
  checked <- checked + 2 * length(found)
}
cat(checked, "losses matched direct sums, half of them through the row loop with the same bits\n")

# The totals of the scan, by both paths and for every kind of decision.
checked <- 0
for (trial in 1:200) {
  n <- sample(c(5, 512, 1300), 1)
  d <- rows(n)
  p <- round(d$p, 1)
  w <- if (trial %% 2) round(d$w, 2)
  cut <- sample(0:10 / 10, 1)
  lower <- trial %% 3 == 0
  inclusive <- trial %% 5 < 2
  use <- if (is.null(w)) rep(1, n) else w
  pass <- if (lower) (if (inclusive) p <= cut else p < cut) else if (inclusive) p >= cut else p > cut
  cells <- c(sum(use[!pass & d$y == 0]), sum(use[pass & d$y == 0]), sum(use[!pass & d$y == 1]), sum(use[pass & d$y == 1]))
  ask <- function(y, p, w, ...) confusionMatrix(y, p, cut, weights = w, inclusive = inclusive,
                                                direction = if (lower) "lower" else "higher", ...)
  close(ask(d$y, p, w), cells)
  gap <- sample(n + 1, 1)
  close(ask(append(d$y, NA, gap - 1), append(p, .5, gap - 1), if (!is.null(w)) append(w, 1, gap - 1), na_rm = TRUE), cells)
  # Many cutoffs at once, which no longer sort the scores.
  sweep <- modelMetrics(d$y, p, "recall", thresholds = c(cut, 0:10 / 10), weights = w, inclusive = inclusive,
                        direction = if (lower) "lower" else "higher")$details$thresholds
  close(unlist(sweep[1, c("tn", "fp", "fn", "tp")]), cells)
  checked <- checked + 3
}
cat(checked, "sets of decision counts matched direct counts\n")

# Every AUC route, with and without weights, and the curves that share an ordering.
checked <- 0
for (n in c(10, 127, 128, 2047, 2048, 20000)) {
  d <- rows(n)
  for (x in list(d$p, d$p^40, exp(1400 * d$p - 700), round(d$p, 4), round(d$p, 1), floor(900 * d$p),
                 sort(d$p), rev(sort(d$p)), rep(1, n), d$x)) {
    if (length(unique(d$y)) < 2) next
    w <- sample(1:3, n, TRUE)
    close(auc(d$y, x), auc_ranks(d$y, x))
    again <- rep(seq_len(n), w)
    close(auc(d$y, x, weights = w), auc_ranks(d$y[again], x[again]))
    curve <- ranking_curves(d$y, x, weights = w)
    gains <- gains_table(d$y, x, weights = w)
    close(curve$auc, auc(d$y, x, weights = w))
    close(gains$points$capture, curve$points$recall[-1])
    only <- modelMetrics(d$y, x, c("ks", "average_precision", "pr_auc_trapezoid"), weights = w)$summary
    stopifnot(identical(only$ks, curve$ks), identical(only$average_precision, curve$average_precision),
              identical(only$pr_auc_trapezoid, curve$pr_auc_trapezoid))
    checked <- checked + 1
  }
}
cat(checked, "score vectors matched the average-rank AUC, weighted and not, and their curves\n")

# Magnitudes that need the scaled sums, alone and beside ordinary blocks.
for (n in c(1, 513, 2000)) for (size in c(1e-310, 1e-200, 1e200, 1e307)) {
  x <- rep(0, n)
  x[sample(n, 1)] <- size
  close(mae(rep(0, n), x) / size, 1 / n)
  close(rmse(rep(0, n), x) / size, 1 / sqrt(n))
  close(brier(rep(0:1, length.out = n), rep(.25, n), weights = rep(size / n, n)),
        mean((rep(0:1, length.out = n) - .25)^2))
}
cat("extreme errors and weights kept their means\n")
cat("largest difference", signif(worst, 2), "\n")
