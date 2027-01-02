# Run from the repository root against the installed source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
source("tests/testthat/helper-ranking.R")
source("tools/mm-11/cases.R")
dir.create("artifacts/review", showWarnings = FALSE)

# Record the inputs at full binary precision, including subnormal values.
check <- function(id, y, x, expected, results, w = NULL) {
  err <- abs(results - expected)
  if (!is.finite(expected) || !length(results) || any(!is.finite(results)) ||
      any(err > 1e-12) || any(results < -1e-12 | results > 1 + 1e-12)) {
    path <- "artifacts/review/ranking-failure.rds"
    saveRDS(list(id = id, y = y, x = x, w = w, expected = expected, results = results), path)
    stop("Ranking disagreement in ", id, ". See ", path)
  }
  max(err)
}

compare <- function(id, y, x, expected, perm, pairs = TRUE) {
  ans <- c(blocks = auc_blocks(y, x),
           package = auc(y, x), permuted = auc(y[perm], x[perm]),
           reversed = 1 - auc(y, -x), lower = 1 - auc(y, x, direction = "lower"))
  if (is.null(expected)) {
    expected <- auc_ranks(y, x)
  } else {
    ans <- c(ans, ranks = auc_ranks(y, x))
  }
  if (pairs) ans <- c(ans, pairs = auc_pairs(y, x))
  check(id, y, x, expected, ans)
}

# Read the actual supplied cases. In particular the adjacent doubles must
# survive JSON parsing as two distinct values.
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
ids <- vapply(fixtures, function(z) z$id, "")
for (id in c("tie", "all_tied", "inverse", "adjacent", "weighted")) {
  f <- fixtures[[match(id, ids)]]
  y <- unlist(f$input$y)
  x <- unlist(f$input$x)
  w <- unlist(f$input$w)
  expected <- f$expected$auc
  ans <- c(pairs = auc_pairs(y, x, w), blocks = auc_blocks(y, x, w),
           package = auc(y, x, weights = w))
  index <- if (is.null(w)) seq_along(y) else rep(seq_along(y), w)
  check(id, y, x, expected, c(ans, ranks = auc_ranks(y[index], x[index])), w)
  if (!is.null(f$expected$gini))
    stopifnot(abs(2 * expected - 1 - f$expected$gini) <= 1e-12)
  cat(sprintf("MM-02 %s AUC %.17g\n", id, expected))
}

# 30 nonconstant label masks by 243 ternary score vectors. Comparing with
# the same pair result in both encodings also tests monotone relabeling.
grid_error <- 0
count <- 0L
perm <- c(4, 2, 5, 1, 3)
for (mask in 1:30) for (code in 0:242) {
  d <- ranking_five(mask, code)
  expected <- auc_pairs(d$y, d$x)
  for (x in list(d$x, (d$x - 1) * .01)) {
    id <- paste("five", mask, code, typeof(x))
    grid_error <- max(grid_error, compare(id, d$y, x, expected, perm))
    count <- count + 1L
  }
}
stopifnot(count == 14580L)
cat(sprintf("7290 configurations x 2 encodings, %d checks, max error %.3g\n",
            count, grid_error))

# Every row permutation of the mixed tie and the adjacent-score collision.
permutations <- function(i) {
  if (length(i) == 1L) return(matrix(i, 1L))
  do.call(rbind, lapply(i, function(j) cbind(j, permutations(i[i != j]))))
}
orders <- permutations(1:5)
stopifnot(nrow(unique(orders)) == 120L)
y <- c(0, 1, 0, 0, 1)
for (x in list(c(.05, .15, .15, .30, .50),
               c(.5, .5 + .Machine$double.eps / 2, 0, -0, .5))) {
  expected <- auc_pairs(y, x)
  for (j in seq_len(nrow(orders))) {
    i <- orders[j, ]
    compare(paste("permutation", j), y[i], x[i], expected, perm)
  }
}
cat("All 120 permutations of each of two five-row cases matched.\n")

# Use base average ranks at scale. Avoid allocating a quadratic pair matrix.
for (n in ranking_sizes) {
  worst <- 0
  for (mode in ranking_modes) {
    d <- ranking_case(n, mode)
    worst <- max(worst, compare(paste(n, mode), d$y, d$x, NULL,
                                rev(seq_len(n)), pairs = n <= 512L))
  }
  cat(sprintf("%d rows x %d distributions, max error %.3g\n", n, length(ranking_modes), worst))
}

set.seed(52)
y <- as.numeric(runif(100000) > .5)
x <- runif(100000)
expected <- 0.50307777185083868
invisible(compare("issue-29", y, x, expected, rev(seq_along(y)), pairs = FALSE))
cat(sprintf("Issue 29 seed 52, 100000 rows, AUC %.17g\n", auc(y, x)))

# Integer case weights admit literal replication. Arbitrary weights admit
# separate positive and negative rescaling and deletion of zero-weight rows.
set.seed(1103)
worst <- 0
for (trial in 1:200) {
  n <- 5L + trial %% 29L
  y <- c(0:1, as.integer(runif(n - 2) < .5))
  x <- floor(runif(n) * 7) / 6
  i <- order(runif(n))
  for (kind in c("integer", "fractional")) {
    w <- if (kind == "integer") floor(runif(n) * 5) else runif(n)^3
    w[1:3] <- c(1, 2, 0)
    keep <- w > 0
    expected <- auc_pairs(y, x, w)
    ans <- c(blocks = auc_blocks(y, x, w), package = auc(y, x, weights = w),
             rescaled = auc(y, x, weights = 3.7 * w),
             by_class = auc(y, x, weights = w * ifelse(y == 1, .03, 27)),
             permuted = auc(y[i], x[i], weights = w[i]),
             reversed = 1 - auc(y, -x, weights = w),
             dropped = auc(y[keep], x[keep], weights = w[keep]))
    if (kind == "integer") {
      copies <- rep(seq_len(n), w)
      ans <- c(ans, replicated = auc_ranks(y[copies], x[copies]),
               expanded = auc(y[copies], x[copies]))
    }
    worst <- max(worst, check(paste(kind, trial), y, x, expected, ans, w))
  }
}
cat(sprintf("200 integer and 200 fractional weight cases matched, max error %.3g\n", worst))
