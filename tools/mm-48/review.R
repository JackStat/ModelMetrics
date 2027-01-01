# Pass the private installation directory as the sole argument.
lib <- normalizePath(commandArgs(TRUE)[1], mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == normalizePath(file.path(lib, "ModelMetrics")),
          as.character(packageVersion("ModelMetrics", lib.loc = lib)) == "1.2.2.3")
cat("ModelMetrics 1.2.2.3 on", R.version.string, R.version$platform, "\n")
for (pkg in c("randomForest", "lme4", "gbm", "rpart", "testthat", "Rcpp", "data.table")) {
  cat(pkg, as.character(packageVersion(pkg)), "\n")
}

# Refit the MM-46 cases in the original order for comparable OOB votes.
set.seed(1234)
d <- data.frame(x = rep(0:1, each = 4), y = c(0,0,0,1,0,1,1,1))
train <- d[rep(1:8, 12), ]
train$group <- factor(rep(1:12, each = 8))
train$y[train$group %in% 1:3 & train$x == 0] <- 1
train$y[train$group %in% 10:12 & train$x == 1] <- 0
bin <- glm(y ~ x, data = d, family = binomial())
linear <- lm(y ~ x, data = d)
forest <- randomForest::randomForest(factor(y) ~ x, train, ntree = 100)
mixed <- lme4::glmer(y ~ x + (1 | group), data = train, family = binomial())
boost <- gbm::gbm(y ~ x, data = train, distribution = "bernoulli", n.trees = 20,n.cores = 1, verbose = FALSE)
regtree <- rpart::rpart(y ~ x, data = train, method = "anova", y = TRUE)
tree <- rpart::rpart(factor(y) ~ x, data = train, method = "class", y = TRUE)

probe <- function(name, fit, truth, p) {
  stopifnot(length(truth) == length(p), all(is.finite(p)), all(p >= 0 & p <= 1))
  labels <- as.integer(p > 0.5)
  errors <- sum(truth != labels)
  expected <- errors / length(labels)
  direct <- ce(truth, labels)
  fitted <- ce(fit)
  cat(sprintf("%-14s %2d/%2d   reference %.6f   labels %.6f   fitted %.6f\n",
              name, errors, length(labels), expected, direct, fitted))
  stopifnot(isTRUE(all.equal(direct, expected)), isTRUE(all.equal(fitted, expected)))
}
probe("glm", bin, d$y, predict(bin, type = "response"))
probe("randomForest", forest, train$y, predict(forest, type = "prob")[, "1"])
probe("glmerMod", mixed, train$y, predict(mixed, type = "response", re.form = NULL))
probe("gbm", boost, train$y, predict(boost, newdata = train, n.trees = 20, type = "response"))
probe("rpart", tree, train$y, predict(tree, type = "prob")[, "1"])
for (fit in list(linear, regtree)) {
  msg <- tryCatch(ce(fit), error = conditionMessage)
  stopifnot(is.character(msg), grepl("explicit class labels|binary classification tree", msg))
  cat(class(fit)[1], "rejected:", msg, "\n")
}
