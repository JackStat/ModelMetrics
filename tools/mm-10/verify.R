# Exercise one installed build per process. Run from the repository root.
args <- commandArgs(TRUE)
stopifnot(length(args) %in% c(0L, 3L))
lib <- normalizePath(if (length(args)) args[1] else "artifacts/library", mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
if (length(args)) {
  probe <- dyn.load(paste0(args[2], .Platform$dynlib.ext))
  workers <- .Call(getNativeSymbolInfo("team_size", probe))
  stopifnot(identical(workers, as.integer(args[3])))
  cat(sprintf("OpenMP probe workers %d\n", workers))
} else cat("Default build\n")

# Independent average ranks, cumulative gain and literal decision mismatch.
reference <- function(y, x) {
  n <- length(y)
  p <- sum(y)
  area <- function(z) sum(cumsum(z) / p - seq_len(n) / n)
  rank_auc <- (sum(rank(x)[y == 1]) - p * (p + 1) / 2) / (p * (n - p))
  mismatch <- mean(y != (x > .5))
  c(auc = rank_auc, mauc = rank_auc,
    gini = area(y[order(-x)]) / area(sort(y, decreasing = TRUE)),
    labels = mismatch, scores = mismatch)
}
check <- function(name, y, x) {
  expected <- reference(y, x)
  # Opposite one-vs-rest scores have the same pair credit in each class.
  scores <- cbind("0" = -x, "1" = x)
  labels <- as.integer(x > .5)
  values <- replicate(100L, c(auc = auc(y, x), mauc = mauc(y, scores)$mauc,
                              gini = gini(y, x), labels = ce(y, labels),
                              scores = ce(y, x, type = "score")))
  distinct <- apply(values, 1, function(z) length(unique(z)))
  cat(name, length(y), "rows x 100\n")
  for (metric in names(expected)) {
    z <- values[metric, ]
    cat(sprintf("  %s ref %.17g min %.17g max %.17g distinct %d\n",
                metric, expected[metric], min(z), max(z), distinct[metric]))
  }
  stopifnot(all(is.finite(values)), all(distinct == 1L),
            max(abs(values - expected)) < 1e-12,
            all(values["auc", ] >= 0 & values["auc", ] <= 1),
            all(abs(values["gini", ]) <= 1))
}

set.seed(52)
y <- as.numeric(runif(100000) > .5)
x <- runif(100000)
check("issue-29", y, x)
for (n in 9999:10001) {
  i <- seq_len(n)
  check("rounded", y[i], round(x[i], 2))
}
check("reversed", rev(y), rev(x))
check("tie", c(0, 1, 0, 0, 1), c(.05, .15, .15, .3, .5))
check("adjacent", 0:1, c(.5, .5000000000000001))
cat("All 3,500 results matched the serial references without variation.\n")
