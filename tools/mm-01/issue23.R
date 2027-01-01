# Adapted from https://github.com/JackStat/ModelMetrics/issues/23
library(ranger)
library(caret)
dat <- mtcars
dat$vs <- factor(ifelse(dat$vs == 1, "yes", "no"))
print(ranger(vs ~ ., data = dat, probability = TRUE, num.trees = 50, mtry = 3))

# Recent caret uses pROC. Exercise the reported call in a separate process.
calls <- 0L
direct <- function(data, lev, model) {
  calls <<- calls + 1L
  cat("Calling ModelMetrics::auc", calls, "rows", nrow(data), "\n")
  score <- ModelMetrics::auc(ifelse(data$obs == lev[2], 0, 1), data[, lev[1]])
  c(ROC = score, Sens = caret::sensitivity(data$pred, data$obs, lev[1]),
    Spec = caret::specificity(data$pred, data$obs, lev[2]))
}
summary_fun <- if (mode == "direct") direct else twoClassSummary
print(body(summary_fun))
set.seed(1234)
grid <- expand.grid(mtry = 3:4, splitrule = "gini", min.node.size = 1)
ctrl <- trainControl(method = "cv", number = 5, classProbs = TRUE,
                     summaryFunction = summary_fun, verboseIter = TRUE, allowParallel = FALSE)
result <- train(vs ~ ., data = dat, method = "ranger", trControl = ctrl,
                tuneGrid = grid, metric = "ROC", verbose = FALSE)
print(result$results)
stopifnot(all(is.finite(result$results$ROC)), mode != "direct" || calls >= 10L)
