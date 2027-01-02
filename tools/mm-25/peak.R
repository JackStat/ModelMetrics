# One call in a fresh session. The shell reads its peak memory.
# Usage: Rscript tools/mm-25/peak.R LIBRARY CALL. Those that start with `none` only build the inputs.
a <- commandArgs(TRUE)
library(ModelMetrics, lib.loc = a[1], warn.conflicts = FALSE)
set.seed(2502)
if (a[2] %in% c("none_2_classes", "mlogLoss_2_classes")) {
  p <- runif(5e6)
  q <- cbind(a = p, b = 1 - p)
  y <- factor(ifelse(runif(5e6) < p, "a", "b"))
  rm(p)
} else if (a[2] %in% c("none_10_classes", "mauc_10_classes", "mlogLoss_10_classes")) {
  n <- 1e6
  q <- matrix(runif(n * 10) / 10, ncol = 10, dimnames = list(NULL, letters[1:10]))
  q[, 1] <- 1 - rowSums(q[, -1])
  y <- factor(letters[sample(10L, n, TRUE)])
} else {
  p <- runif(5e6)
  y <- as.numeric(runif(5e6) < .4 * p)
}
invisible(switch(a[2], none = , none_2_classes = , none_10_classes = NULL, auc = auc(y, p), gini = gini(y, p), brier = brier(y, p),
                 logLoss = logLoss(y, p), recall = recall(y, p), mauc_10_classes = mauc(y, q), mlogLoss_2_classes = , mlogLoss_10_classes = mlogLoss(y, q)))
