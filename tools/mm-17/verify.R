# From the worktree root, run Rscript tools/ci/build.R first.
library(ModelMetrics, lib.loc = "artifacts/library", warn.conflicts = FALSE)
stopifnot(capabilities("profmem"))
measure <- function(label, f) {
  invisible(f())
  file <- tempfile()
  on.exit(unlink(file))
  Rprofmem(file)
  tryCatch(invisible(f()), finally = Rprofmem(NULL))
  bytes <- suppressWarnings(as.numeric(sub(" .*", "", readLines(file))))
  elapsed <- replicate(5, system.time(for (j in 1:5) invisible(f()))[["elapsed"]] / 5)
  cat(label, "median ms", median(elapsed) * 1000, "allocated bytes", sum(bytes, na.rm = TRUE),
      "largest allocation", max(0, bytes, na.rm = TRUE), "\n")
}
cat(R.version.string, R.version$platform, "\n")
set.seed(17)
n <- 50000L
for (k in c(10L, 100L)) {
  classes <- as.character(seq_len(k))
  y <- sample(classes, n, replace = TRUE)
  w <- runif(n)
  p <- matrix(1 / k, n, k, dimnames = list(NULL, rev(classes)))
  validate <- function() ModelMetrics:::.class_inputs(y, p, classes, FALSE, TRUE, w)
  d <- validate()
  score <- function() ModelMetrics:::.observed_loss(d)
  stopifnot(isTRUE(all.equal(score(), log(k))),
            identical(score(), mlogLoss(y, p, classes = classes, weights = w)))
  cat(n, "rows", k, "classes, one dense double matrix", 8 * n * k, "bytes\n")
  measure("validation and selection", validate)
  measure("scoring", score)
}
