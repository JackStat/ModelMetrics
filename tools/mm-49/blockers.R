# Compare known wrong results against independent references. Exit nonzero on a hold.
lib <- normalizePath(commandArgs(TRUE)[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
cat("ModelMetrics", as.character(packageVersion("ModelMetrics")), "on", R.version.string, "\n")
y <- c(0, 1)
s <- c(.5, .9)
a <- factor(c("a", "b"), levels = c("a", "b"))
p <- cbind(b = c(.2, .9), a = c(.8, .1))
correct <- p[cbind(seq_along(a), match(as.character(a), colnames(p)))]
observed <- c(specificity = specificity(y, s),
              tied_gini = gini(c(0, 0, 1, 1), rep(.5, 4)),
              reversed_gini = gini(c(1, 1, 0, 0), rep(.5, 4)),
              poisson_loss = logLoss(5, 5, "poisson"),
              named_mauc = mauc(a, p)$mauc,
              named_mlogLoss = mlogLoss(a, p))
# Every negative score is <= .5. Complete ties give AUC .5 and Gini 0.
# Each true class outranks its only negative in the reordered matrix.
expected <- c(mean(s[y == 0] <= .5), 0, 0, -dpois(5, 5, log = TRUE),
              1, -mean(log(correct)))
stopifnot(length(observed) == length(expected))
pass <- is.finite(observed) & abs(observed - expected) <= 1e-12
print(data.frame(observed, expected, pass), digits = 12)
if (!all(pass)) quit(status = 1L)
