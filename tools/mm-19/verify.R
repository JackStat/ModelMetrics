# From the worktree root, run Rscript tools/ci/build.R first.
library(ModelMetrics, lib.loc = "artifacts/library", warn.conflicts = FALSE)
set.seed(19)
n <- 3000L
y <- sample(0:1, n, replace = TRUE)
x <- sample(0:20, n, replace = TRUE) / 20
w <- runif(n)
cuts <- c(.5, .7, .2, .5)
fun <- list(accuracy = accuracy, balanced_accuracy = balancedAccuracy,
            fpr = fpr, fnr = fnr, youden_j = youdenJ, jaccard = jaccard,
            lr_plus = lrPlus, lr_minus = lrMinus, diagnostic_odds = diagnosticOdds)
checked <- 0L
for (inc in c(TRUE, FALSE)) {
  sweep <- ModelMetrics:::.threshold_sweep(y, x, cuts, weights = w, inclusive = inc)
  for (i in seq_along(cuts)) {
    pos <- if (inc) x >= cuts[i] else x > cuts[i]
    a <- sum(w[pos & y == 1])
    b <- sum(w[pos & y == 0])
    c <- sum(w[!pos & y == 1])
    d <- sum(w[!pos & y == 0])
    r <- a / (a + c)
    s <- d / (b + d)
    reference <- c((a + d) / sum(w), (r + s) / 2, 1 - s, 1 - r, r + s - 1,
                   a / (a + b + c), r / (1 - s), (1 - r) / s, (a * d) / (b * c))
    scalar <- vapply(fun, function(f) f(y, x, cuts[i], weights = w, inclusive = inc), numeric(1))
    combined <- unlist(sweep$thresholds[i, names(fun)])
    for (v in list(scalar, combined)) {
      stopifnot(isTRUE(all.equal(unname(v), reference, tolerance = 1e-12)))
      checked <- checked + length(v)
    }
  }
}
cat(checked, "scalar and sweep results matched independent counts on", n, "rows\n")
