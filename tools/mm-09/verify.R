# Run against the installed source archive. The data, predictions and
# expected values below do not use any package extraction helpers.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
same <- function(x, ref) {
  if (!isTRUE(all.equal(as.numeric(x), as.numeric(ref), tolerance = 1e-11)))
    stop("Observed ", x, " instead of ", ref)
}

cases <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(cases) <- vapply(cases, function(x) x$id, character(1))
for (id in c("boundary", "article_a", "article_b")) {
  z <- cases[[id]]
  d <- data.frame(y = unlist(z$input$y), p = unlist(z$input$x))
  # A fixed offset gives these exact target probabilities without fitting
  # any coefficients. This exercises the actual GLM dispatch at the tie.
  fit <- glm(y ~ 0 + offset(qlogis(p)), data = d, family = binomial())
  p <- predict(fit, type = "response")
  same(p, d$p)
  same(ce(fit), mean(d$y != (d$p > .5)))
  same(recall(d$y, p), z$expected$recall)
  if (id == "boundary") {
    stopifnot(p[1] == .5)
    same(ce(fit), z$expected$ce)
    same(specificity(d$y, p), z$expected$specificity)
  } else {
    same(auc(fit), z$expected$auc)
    same(brier(fit), z$expected$brier)
  }
  cat(id, "passed fitted probability and decision checks\n")
}

# Account for the full historical fitted-method inventory. Also check
# the 13 combinations without registered methods for informative errors.
registered <- getNamespaceInfo(asNamespace("ModelMetrics"), "S3methods")
methods <- registered[registered[, 2] != "default", 3]
metrics <- registered[registered[, 2] == "default", 1]
seen <- character()
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
train <- d[rep(seq_len(8), 12), ]
train$group <- factor(rep(seq_len(12), each = 8))
train$y[train$group %in% 1:3 & train$x == 0] <- 1
train$y[train$group %in% 10:12 & train$x == 1] <- 0
train$label <- factor(train$y, labels = c("no", "yes"))
set.seed(1234)
fits <- list(glm = glm(y ~ x, data = d, family = binomial()),
             lm = lm(y ~ x, data = d),
             randomForest = randomForest::randomForest(label ~ x, train, ntree = 100),
             glmerMod = lme4::glmer(y ~ x + (1 | group), data = train, family = binomial()),
             gbm = gbm::gbm(y ~ x, data = train, distribution = "bernoulli",
                            n.trees = 20, n.cores = 1, verbose = FALSE),
             rpart = rpart::rpart(label ~ x, data = train, method = "class", y = TRUE))
for (kind in names(fits)) {
  fit <- fits[[kind]]
  y <- if (kind %in% c("glm", "lm")) d$y else train$y
  p <- switch(kind, glm = predict(fit, type = "response"), lm = predict(fit),
              randomForest = predict(fit, type = "prob")[, "yes"],
              glmerMod = predict(fit, type = "response", re.form = NULL),
              gbm = predict(fit, newdata = train, n.trees = 20, type = "response"),
              rpart = predict(fit, type = "prob")[, "yes"])
  stopifnot(length(p) == length(y), all(is.finite(p)))
  for (metric in metrics) {
    name <- paste(metric, kind, sep = ".")
    fun <- getExportedValue("ModelMetrics", metric)
    if (name %in% methods) seen <- c(seen, name)
    if (!name %in% methods || name == "ce.lm") {
      msg <- tryCatch({ fun(fit); "" }, error = conditionMessage)
      if (!grepl("not supported|cannot classify", msg)) stop(name, " ", msg)
      cat(name, "rejected\n")
      next
    }
    result <- fun(fit)
    same(result, fun(y, if (metric == "ce") as.integer(p > .5) else p))
    # Gini's handling of score ties is tracked separately under MM-13.
    delta <- outer(p[y == 1], p[y == 0], "-")
    ref <- switch(metric, auc = mean((delta > 0) + (delta == 0) / 2),
                  ce = mean(y != (p > .5)), brier = , mse = mean((p - y)^2),
                  logLoss = -mean(dbinom(y, 1, pmin(1 - 1e-15, pmax(1e-15, p)), log = TRUE)),
                  mae = mean(abs(p - y)), rmse = sqrt(mean((p - y)^2)),
                  msle = mean((log1p(p) - log1p(y))^2),
                  rmsle = sqrt(mean((log1p(p) - log1p(y))^2)))
    if (!is.null(ref)) same(result, ref)
    cat(sprintf("%s %.12g %s\n", name, result, if (is.null(ref)) "vector only" else "matched"))
  }
}
stopifnot(length(methods) == 47L, length(metrics) == 10L, setequal(seen, methods))
cat("46 fitted methods matched explicit vectors, ce.lm and 13 unregistered combinations rejected\n")

# A real mixed model outside the supported families should fail explicitly.
d <- data.frame(group = factor(rep(1:12, each = 12)), x = rep(0:1, 72))
d$y <- (as.integer(d$group) + 1) * (1 + rep(c(.2, .5, .8, .3, .6, .9), 24))
gamma_fit <- lme4::glmer(y ~ x + (1 | group), data = d, family = Gamma(link = "log"))
message <- tryCatch({ logLoss(gamma_fit); "" }, error = conditionMessage)
stopifnot(grepl("Unsupported mixed model family", message))
cat("Gamma mixed model rejected\n")
