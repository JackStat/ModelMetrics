# Run once per installation. Keep the old code away from malformed inputs.
lib <- normalizePath(commandArgs(TRUE)[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
cat("ModelMetrics", as.character(packageVersion("ModelMetrics")), "on", paste0(R.version.string, "\n"))
show <- function(label, observed, reference) {
  value <- tryCatch(sprintf("%.15g", observed), error = function(e) paste("error", conditionMessage(e)))
  cat(label, " | ", value, " | ", reference, "\n", sep = "")
}
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
fit <- glm(y ~ x, data = d, family = binomial())
show("ce.glm", ce(fit), 2 / 8)
show("ce.lm", ce(lm(y ~ x, data = d)), "reject")
count <- glm(y ~ x, data = d, family = poisson())
show("brier.glm on Poisson 0/1", brier(count), "reject")
show("auc.glm on Poisson 0/1", auc(count), "reject")
fit$fitted.values <- rev(fit$fitted.values)
show("mae.glm on reversed rows", mae(fit), "reject")
train <- d[rep(seq_len(8), 12), ]
set.seed(71)
boost <- gbm::gbm(y ~ x, data = train, distribution = "bernoulli",
                  n.trees = 20, n.cores = 1, verbose = FALSE)
p <- predict(boost, newdata = train, n.trees = 20, type = "response")
show("brier.gbm", brier(boost), sprintf("%.15g", mean((train$y - p)^2)))
show("mae.gbm", mae(boost), sprintf("%.15g", mean(abs(train$y - p))))
tree <- rpart::rpart(factor(y) ~ x, data = train, method = "class", y = TRUE)
p <- predict(tree, type = "prob")[, "1"]
show("ce.rpart", ce(tree), mean(train$y != (p > .5)))
if ("classes" %in% names(formals(mauc))) {
  show("brier.rpart", brier(tree), mean((train$y - p)^2))
  show("logLoss.rpart", logLoss(tree), sprintf("%.15g", -mean(log(ifelse(train$y, p, 1 - p)))))
  show("auc.rpart", auc(tree), .75)
}
