# One call in a fresh session. The shell reads its peak memory.
# Usage: Rscript tools/mm-25/peak.R LIBRARY CALL. `none` and `none_classes` only build the inputs.
a <- commandArgs(TRUE)
library(ModelMetrics, lib.loc = a[1], warn.conflicts = FALSE)
set.seed(2502)
if (a[2] %in% c("none_classes", "mauc", "mlogLoss")) {
  n <- 1e6
  q <- matrix(runif(n * 10) / 10, ncol = 10, dimnames = list(NULL, letters[1:10]))
  q[, 1] <- 1 - rowSums(q[, -1])
  y <- factor(letters[sample(10L, n, TRUE)])
} else {
  p <- runif(5e6)
  y <- as.numeric(runif(5e6) < .4 * p)
}
invisible(switch(a[2], none = , none_classes = NULL, auc = auc(y, p), gini = gini(y, p), brier = brier(y, p),
                 logLoss = logLoss(y, p), recall = recall(y, p), mauc = mauc(y, q), mlogLoss = mlogLoss(y, q)))
