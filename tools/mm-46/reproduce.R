# Observe one MM-01 build or the installed CI archive per vanilla R process.
args <- commandArgs(TRUE)
build <- args[2]
out <- args[3]
checkout <- build == "checkout"
lib <- if (checkout) args[1] else file.path(args[1], sub("-.*", "", build))
.libPaths(c(lib, "../mm-01/.local/extras", .libPaths()))
pkg <- normalizePath(file.path(lib, "ModelMetrics"), mustWork = TRUE)
ns <- loadNamespace("ModelMetrics", lib.loc = lib)
dll <- getLoadedDLLs()[["ModelMetrics"]][["path"]]
version <- as.character(packageVersion("ModelMetrics", lib.loc = lib))
stopifnot(checkout || version == sub("^[^-]+-", "", build),
          normalizePath(getNamespaceInfo(ns, "path")) == pkg,
          normalizePath(find.package("ModelMetrics")) == pkg,
          startsWith(normalizePath(dll), paste0(pkg, "/libs/")))
options(warn = 1, width = 100)
if (checkout) {
  pins <- list(archive = readLines("../../artifacts/archive.txt"))
  old <- NULL
} else {
  pins <- jsonlite::read_json("../mm-01/evidence/sources.json")[[build]]
  old <- jsonlite::read_json(file.path("../mm-01/evidence", build, "api.json"))$observations
}
cat(paste(build, lib, R.version.string), "\n", sep = "")
capture <- function(expr) {
  warnings <- character()
  value <- tryCatch(withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) list(error = conditionMessage(e)))
  list(value = value, warnings = warnings)
}
agrees <- function(x, y) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && abs(x - y) <= 1e-12
}

# Same training data, seed and fitting order as MM-01.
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
boost <- gbm::gbm(y ~ x, data = train, distribution = "bernoulli", n.trees = 20,
                  n.cores = 1, verbose = FALSE)
regtree <- rpart::rpart(y ~ x, data = train, method = "anova", y = TRUE)
tree <- rpart::rpart(factor(y) ~ x, data = train, method = "class", y = TRUE)

# Use the original truth and prediction APIs independently of ce() internals.
probe <- function(fit, data, score, scale, baseline = NULL, event = "1",
                  diagnostic = FALSE, rows = seq_len(nrow(data))) {
  y <- as.integer(as.character(data$y[rows]) == event)
  p <- as.numeric(score)
  stopifnot(length(p) == length(y), all(is.finite(p)), !anyNA(y),
            diagnostic || all(p >= 0 & p <= 1))
  if (!is.null(names(score))) stopifnot(identical(names(score), rownames(data)[rows]))
  labels <- as.integer(p > .5)
  wrong <- which(y != labels)
  reference <- length(wrong) / length(y)
  control <- capture(ModelMetrics::ce(y, labels))
  fitted <- capture(ModelMetrics::ce(fit))
  previous <- if (!is.null(old) && !is.null(baseline)) old[[baseline]]$value
  list(model = class(fit)[1], scale = scale, event = event, rule = "> 0.5",
       diagnostic = diagnostic, row = rownames(data)[rows], truth = y, score = p,
       decisions = labels, errors = length(wrong), n = length(y), reference = reference,
       labels = control, fitted = fitted, labels_match = agrees(control$value, reference),
       fitted_match = agrees(fitted$value, reference), mm01 = previous,
       mm01_match = if (!is.null(previous)) agrees(fitted$value, previous))
}

prob <- predict(bin, type = "response")
oob <- predict(forest, type = "prob")[, "1"]
conditional <- predict(mixed, type = "response", re.form = NULL)
response <- predict(boost, newdata = train, n.trees = boost$n.trees, type = "response")
tree_prob <- predict(tree, type = "prob")[, "1"]
stopifnot(all(forest$oob.times > 0), all(rownames(forest$votes) == rownames(train)),
          all(as.numeric(predict(tree, type = "class") == "1") == (tree_prob > .5)),
          all(abs(response - plogis(boost$fit)) < 1e-12))
cases <- list(
  glm = probe(bin, d, prob, "binomial response", "ce.glm"),
  randomForest = probe(forest, train, oob, "out-of-bag vote fraction", "ce.randomForest"),
  glmerMod = probe(mixed, train, conditional, "conditional binomial response", "ce.glmerMod"),
  gbm = probe(boost, train, response, "Bernoulli response, all trees", "ce.gbm"),
  rpart = probe(tree, train, tree_prob, "classification tree probability", "ce_class_tree"),
  lm = probe(linear, d, predict(linear), "linear prediction", "ce.lm", diagnostic = TRUE),
  rpart_anova = probe(regtree, train, predict(regtree), "regression tree prediction",
                      "ce.rpart", diagnostic = TRUE)
)

# Additional controls isolate factor ordering, omissions and cutoff semantics.
revdata <- transform(d, y = factor(y, levels = c(1, 0)))
reverse <- glm(y ~ x, data = revdata, family = binomial())
cases$glm_reversed <- probe(reverse, revdata, predict(reverse, type = "response"),
                            "second factor level", event = "0")
missing <- rbind(d[1:4, ], data.frame(x = NA, y = 1), d[5:8, ])
rownames(missing) <- NULL
omitted <- glm(y ~ x, data = missing, family = binomial(), na.action = na.omit)
cases$glm_omitted <- probe(omitted, missing, predict(omitted, type = "response"),
                           "binomial response, missing predictor omitted",
                           rows = which(complete.cases(missing)))
# A fixed zero logit gives an exact tie. Unequal class sizes distinguish > and >=.
tie_data <- d[1:6, ]
fixed <- glm(y ~ 0, data = tie_data, family = binomial())
ties <- predict(fixed, type = "response")
stopifnot(all(ties == .5))
cases$glm_tied <- probe(fixed, tie_data, ties, "binomial response at fixed zero logit")
cutoff <- function(y, scores, threshold) {
  labels <- as.integer(scores > threshold)
  list(truth = y, scores = scores, threshold = threshold, labels = labels,
       reference = mean(y != labels), observed = capture(ModelMetrics::ce(y, labels)))
}
controls <- list(tie = cutoff(c(0, 1, 1), c(.5, .5, .75), .5),
                 higher = cutoff(d$y, prob, .8))
# Counts and Gaussian means have no agreed binary decision rule.
counts <- transform(d, y = c(0, 1, 2, 0, 2, 3, 1, 4))
poisson_fit <- glm(y ~ x, data = counts, family = poisson())
family_checks <- list(
  poisson = list(truth = counts$y, means = unname(predict(poisson_fit, type = "response")),
                 observed = capture(ModelMetrics::ce(poisson_fit))),
  gaussian = capture(ModelMetrics::ce(glm(y ~ x, data = d, family = gaussian())))
)
# Directly account for the legacy outputs using the inputs to each adapter.
legacy <- list(
  glm = mean(d$y != prob),
  randomForest = mean(train$y != oob),
  glmerMod = mean(train$y != conditional),
  gbm = mean(train$y != boost$fit),
  rpart = mean((log1p(tree$y) - log1p(predict(tree)[, 1]))^2),
  lm = mean(d$y != predict(linear)),
  rpart_anova = mean((log1p(train$y) - log1p(predict(regtree)))^2)
)
for (name in names(legacy)) {
  cases[[name]]$legacy_calculation <- legacy[[name]]
  cases[[name]]$legacy_match <- agrees(cases[[name]]$fitted$value, legacy[[name]])
}
report <- list(build = build, version = version, source = pins, library = lib,
               platform = R.version$platform, seed = 1234, cases = cases, controls = controls,
               family_checks = family_checks)
jsonlite::write_json(report, file.path(out, "results.json"), auto_unbox = TRUE,
                     digits = NA, pretty = TRUE, null = "null", na = "string")
writeLines(trimws(capture.output(sessionInfo()), which = "right"), file.path(out, "sessionInfo.txt"))
for (name in names(cases)) {
  x <- cases[[name]]
  cat(sprintf("%s %d/%d reference %.12g labels %s fitted %s\n", name, x$errors, x$n,
              x$reference, toString(x$labels$value), toString(x$fitted$value)))
}
