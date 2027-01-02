# Recompute each selection directly from the input rows of the installed build.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")
from_fixture <- function(f) gains_table(unlist(f$input$y), unlist(f$input$x))
tied <- from_fixture(fixtures$all_tied)
stopifnot(nrow(tied$points) == 1L, all(tied$deciles$depth == 1),
          all(tied$deciles$capture == 1), all(tied$deciles$lift == 1),
          all(tied$deciles$band_n == c(4, rep(0, 9))),
          all(is.na(tied$deciles$band_lift[-1])))
cat("all_tied: all four cases selected at the first target, nine empty bands\n")
mixed <- from_fixture(fixtures$mixed_counts)
e <- fixtures$mixed_counts$expected
p <- mixed$points[3L, ]
stopifnot(p$threshold == .7, p$events == e$tp, p$n == e$tp + e$fp,
          p$event_rate == e$precision, p$capture == e$recall, p$lift == 21/16,
          all(mixed$deciles$depth[1:2] == 2/7), mixed$deciles$band_n[2] == 0)
cat("mixed_counts: top tie spans two targets, lift at 0.7 =", p$lift, "\n")

compare <- function(a, b) stopifnot(isTRUE(all.equal(a, b, tolerance = 1e-12)))
reference <- function(y, x, w, direction) {
  keep <- w > 0
  cuts <- sort(unique(x[keep]), decreasing = direction == "higher")
  masks <- lapply(cuts, function(t) keep & if (direction == "higher") x >= t else x <= t)
  stats <- function(mask) {
    a <- sum(w[mask])
    b <- sum(w[mask & y == 1])
    rate <- if (a > 0) b/a else NA_real_
    c(n = sum(mask), events = sum(y[mask]), weight = a, event_weight = b,
      depth = a/sum(w), capture = b/sum(w[y == 1]), event_rate = rate,
      lift = rate / weighted.mean(y, w))
  }
  summarize <- function(m) as.data.frame(do.call(rbind, lapply(m, stats)))
  points <- data.frame(threshold = cuts, summarize(masks))
  target <- 1:10 / 10
  index <- vapply(target, function(t) which(points$depth >= t)[1L], 1L)
  bands <- lapply(1:10, function(j) {
    selected <- masks[[index[j]]]
    if (j == 1L) selected else selected & !masks[[index[j - 1L]]]
  })
  added <- summarize(bands)
  names(added) <- paste0("band_", names(added))
  deciles <- data.frame(decile = 1:10, target_depth = target, points[index, ], added,
                        row.names = NULL)
  list(points = points, deciles = deciles)
}

set.seed(15019)
for (i in 1:250) {
  n <- sample(3:48, 1)
  y <- c(0:1, sample(0:1, n - 2L, replace = TRUE))
  x <- sample(-6:6, n, replace = TRUE)
  # Binary fractions keep the direct reference exact at decile boundaries.
  w <- c(2, 1, sample(0:8, n - 2L, replace = TRUE)) / if (i %% 2) 1 else 8
  direction <- if (i %% 4 < 2) "higher" else "lower"
  z <- gains_table(y, x, weights = w, direction = direction)
  compare(z[c("points", "deciles")], reference(y, x, w, direction))
  stopifnot(z$deciles$capture[10] == 1, z$deciles$lift[10] == 1)
  perm <- sample.int(n)
  compare(gains_table(y[perm], x[perm], weights = w[perm], direction = direction), z)
  scaled <- gains_table(y, x, weights = .17 * w, direction = direction)
  expanded <- gains_table(rep(y, w * 8), rep(x, w * 8), direction = direction)
  for (key in c("points", "deciles")) {
    ratios <- grep("weight|(^|_)(n|events)$", names(z[[key]]), invert = TRUE, value = TRUE)
    compare(z[[key]][ratios], scaled[[key]][ratios])
    compare(z[[key]][ratios], expanded[[key]][ratios])
  }
}
cat("250 direct selections passed, including permutation, rescaling and replication\n")

source("tools/mm-11/cases.R")
for (mode in ranking_modes) {
  d <- ranking_case(101003L, mode)
  w <- rep(c(1, 0, .25, 7), length.out = length(d$y))
  g <- gains_table(d$y, d$x, weights = w)
  curve <- ranking_curves(d$y, d$x, weights = w)$points[-1, ]
  compare(g$points$threshold, curve$threshold)
  compare(g$points$event_weight, curve$tp)
  compare(g$points$capture, curve$recall)
  compare(g$points$event_rate, curve$precision)
  compare(sum(g$deciles$band_depth), 1)
  compare(sum(g$deciles$band_capture), 1)
}
cat(length(ranking_modes), "weighted ranking cases of 101003 rows agree with ranking_curves()\n")
