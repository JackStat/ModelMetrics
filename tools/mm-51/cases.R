# Independent definitions and reproducible inputs for the development rehearsal.
# Keep predictions and outcomes independent of the package's fitted adapters.
set.seed(1234)
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
train <- d[rep(1:8, 12), ]
train$group <- factor(rep(1:12, each = 8))
train$y[train$group %in% 1:3 & train$x == 0] <- 1
train$y[train$group %in% 10:12 & train$x == 1] <- 0
fits <- list(
  glm = glm(y ~ x, d, family = binomial()),
  lm = lm(y ~ x, d),
  randomForest = randomForest::randomForest(factor(y) ~ x, train, ntree = 100),
  glmerMod = lme4::glmer(y ~ x + (1 | group), data = train, family = binomial()),
  gbm = gbm::gbm(y ~ x, data = train, distribution = "bernoulli", n.trees = 20,
                 n.cores = 1, verbose = FALSE),
  rpart = rpart::rpart(factor(y) ~ x, data = train, method = "class", y = TRUE),
  regression_tree = rpart::rpart(y ~ x, data = train, method = "anova", y = TRUE))
scores <- list(
  glm = predict(fits$glm, type = "response"),
  lm = predict(fits$lm),
  randomForest = predict(fits$randomForest, type = "prob")[, "1"],
  glmerMod = predict(fits$glmerMod, type = "response", re.form = NULL),
  gbm = predict(fits$gbm, newdata = train, n.trees = 20, type = "response"),
  rpart = predict(fits$rpart, type = "prob")[, "1"],
  regression_tree = predict(fits$regression_tree))
stopifnot(identical(which(d$y != as.integer(unname(scores$glm) > .5)), c(4L, 5L)))

# Pairwise concordance deliberately avoids the package rank code.
pair_auc <- function(y, p) {
  delta <- outer(p[y == 1], p[y == 0], "-")
  mean((delta > 0) + .5 * (delta == 0))
}
reference <- function(metric, y, p) {
  stopifnot(length(y) == length(p), all(is.finite(p)))
  q <- pmax(1e-15, pmin(p, 1 - 1e-15))
  switch(metric,
    auc = pair_auc(y, p), gini = 2 * pair_auc(y, p) - 1,
    brier = mean((y - p)^2), ce = mean(y != as.integer(p > .5)),
    logLoss = -mean(ifelse(y == 1, log(q), log1p(-q))),
    mae = mean(abs(y - p)), mse = mean((y - p)^2), rmse = sqrt(mean((y - p)^2)),
    msle = mean((log1p(y) - log1p(p))^2), rmsle = sqrt(mean((log1p(y) - log1p(p))^2)),
    stop("Missing reference for ", metric))
}

case <- function(input, args, expected, rejection = NULL) {
  list(input = input, args = args, expected = expected, rejection = rejection)
}
# Asymmetric table with one false negative, two false positives and no ties.
y <- c(0, 0, 0, 0, 1, 1, 1)
p <- c(.1, .2, .6, .7, .4, .8, .9)
cells <- list(confusionMatrix = matrix(c(2, 2, 1, 2), nrow = 2),
              ppv = 2/4, precision = 2/4, npv = 2/3, tnr = 2/4, specificity = 2/4,
              recall = 2/3, sensitivity = 2/3, tpr = 2/3, f1Score = 4/7,
              accuracy = 4/7, balancedAccuracy = 7/12, fpr = 1/2, fnr = 1/3,
              youdenJ = 1/6, jaccard = 2/5, lrPlus = 4/3, lrMinus = 2/3,
              diagnosticOdds = 2, fScore = 10/16, mcc = 2/12, kappa = (4 * 7 - 24)/(49 - 24))
classes <- factor(c("a", "b", "c", "a", "b", "c"))
probs <- rbind(c(.7, .2, .1), c(.2, .6, .2), c(.1, .2, .7),
               c(.2, .5, .3), c(.3, .6, .1), c(.4, .2, .4))
colnames(probs) <- levels(classes)
one_vs_all <- vapply(levels(classes), function(z) pair_auc(classes == z, probs[, z]), 0)
vector_case <- function(metric) {
  if (metric == "somers_d") {
    # The event of weight 3 beats mass 2 and loses to mass 1.
    return(case("six winning and three losing pairs",
                list(c(0, 1, 0), c(.1, .5, .9), weights = c(2, 3, 1)), (6 - 3) / 9))
  }
  if (metric == "ranking_curves") {
    # Descending order is event, non-event, event. The only horizontal
    # ROC segment is at height 1/2. Recall increases twice by 1/2.
    points <- data.frame(threshold = c(Inf, .9, .5, .1), tp = c(0, 1, 1, 2),
                         fp = c(0, 0, 1, 1), fpr = c(0, 0, 1, 1),
                         tpr = c(0, .5, .5, 1), recall = c(0, .5, .5, 1),
                         precision = c(1, 1, 1/2, 2/3))
    want <- list(points = points, auc = 1/2, pauc = 1/4, ks = 1/2, ks_signed = 1/2,
                 ks_threshold = .9, average_precision = 5/6, pr_auc_trapezoid = 19/24,
                 fpr_range = c(.25, .75), direction = "higher", n_input = 3L,
                 n_retained = 3L, weight_sum = 3, reason = NA_character_)
    return(case("event, non-event, event with central partial area",
                list(c(1, 0, 1), c(.9, .5, .1), fpr_range = c(.25, .75)), want))
  }
  if (metric == "gains_table") {
    # Three indivisible blocks have masses 2, 3, 5 and event masses 2, 2, 0.
    points <- data.frame(threshold = c(.9, .5, .1), n = c(1, 3, 4), events = c(1, 2, 2),
                         weight = c(2, 5, 10), event_weight = c(2, 4, 4),
                         depth = c(.2, .5, 1), capture = c(.5, 1, 1),
                         event_rate = c(1, .8, .4), lift = c(2.5, 2, 1))
    selected <- rep(1:3, c(2, 3, 5))
    # Only targets 1, 3 and 6 admit new rows. Empty bands have no rate or lift.
    band <- function(x, empty = 0) {
      values <- rep(empty, 10)
      values[c(1, 3, 6)] <- x
      values
    }
    deciles <- data.frame(decile = 1:10, target_depth = (1:10) / 10,
                          points[selected, ], band_n = band(c(1, 2, 1)),
                          band_events = band(c(1, 1, 0)), band_weight = band(c(2, 3, 5)),
                          band_event_weight = band(c(2, 2, 0)), band_depth = band(c(.2, .3, .5)),
                          band_capture = band(c(.5, .5, 0)),
                          band_event_rate = band(c(1, 2/3, 0), NA_real_),
                          band_lift = band(c(5/2, 5/3, 0), NA_real_), row.names = NULL)
    want <- list(points = points, deciles = deciles, direction = "higher", n_input = 4L,
                 n_retained = 4L, weight_sum = 10, reason = NA_character_)
    return(case("weighted tied scores crossing decile boundaries",
                list(c(1, 0, 1, 0), c(.9, .5, .5, .1), weights = c(2, 1, 2, 5)), want))
  }
  if (metric == "calibration_table") {
    # Masses 2, 3, 1 and 4 at 0.2, 0.4, 0.5 and 1. The edge 0.5 opens the last
    # bin. Forecast mass is 0.4 + 1.2, then 0.5 + 4. The middle bin is empty.
    bins <- data.frame(bin = 1:3, lower = c(0, .42, .5), upper = c(.42, .5, 1), n = c(2L, 0L, 2L),
                       events = c(1L, 0L, 1L), weight = c(5, 0, 5), share = c(.5, 0, .5),
                       mean_predicted = c(1.6/5, NA, 4.5/5), event_rate = c(3/5, NA, 4/5),
                       gap = c(1.4/5, NA, -.5/5))
    want <- list(bins = bins, ece = (1.4 + .5) / 10, oe = 7/6.1, n_input = 5L, n_retained = 4L,
                 weight_sum = 10, reason = NA_character_)
    return(case("weighted bins with an exact edge and one omitted row",
                list(c(0, 1, 0, 1, 1), c(.2, .4, .5, 1, NA), bins = c(0, .42, .5, 1),
                     weights = c(2, 3, 1, 4, 1), na_rm = TRUE), want))
  }
  if (metric == "modelMetrics") {
    # Three pairs win and one ties. At 0.95 nothing is predicted positive.
    rows <- data.frame(n_input = 4L, n_retained = 4L, weight_sum = 4)
    sweep <- data.frame(cutoff = c(.95, .2), tp = c(0, 2), fp = c(0, 1), fn = c(2, 0),
                        tn = c(2, 1), recall = c(0, 1), precision = c(NA, 2/3))
    want <- list(summary = cbind(rows, auc = 3.5/4, recall = 1/2, precision = 1, brier = .52/4),
                 details = list(confusion = matrix(c(2, 0, 1, 1), 2, dimnames = list(
                   c("predicted_0", "predicted_1"), c("actual_0", "actual_1"))), thresholds = sweep),
                 diagnostics = list(
                   rows = data.frame(n_input = 4L, n_retained = 4L, n_dropped = 0L, weight_sum = 4),
                   undefined = data.frame(table = "thresholds", row = 1L, metric = "precision",
                                          reason = "zero_denominator", stringsAsFactors = FALSE)))
    return(case("mixed probabilities, decisions and two cutoffs",
                list(c(0, 1, 0, 1), c(.1, .5, .5, .9), c("auc", "recall", "precision", "brier"),
                     type = "probability", thresholds = c(.95, .2), details = "confusion"), want))
  }
  if (metric == "binaryMetrics") {
    # Event masses 2 and 2 fall at 0.9 and 0.5. Non-event masses 1 and 5
    # fall at 0.5 and 0.1. Pair mass won is 2 * 6 + 2 * (1/2 + 5) of 24.
    curve <- data.frame(threshold = c(Inf, .9, .5, .1), tp = c(0, 2, 4, 4), fp = c(0, 0, 1, 6),
                        fpr = c(0, 0, 1/6, 1), tpr = c(0, 1/2, 1, 1), recall = c(0, 1/2, 1, 1),
                        precision = c(1, 1, 4/5, 2/5))
    want <- list(summary = data.frame(n_input = 5L, n_retained = 4L, weight_sum = 10,
                                      ks = 5/6, auc = 23/24, f1Score = 2/3),
                 details = list(curves = curve),
                 diagnostics = list(
                   rows = data.frame(n_input = 5L, n_retained = 4L, n_dropped = 1L, weight_sum = 10),
                   undefined = data.frame(table = character(), row = integer(), metric = character(),
                                          reason = character(), stringsAsFactors = FALSE)))
    return(case("weighted ranking and decisions with one omitted row",
                list(c(1, 0, 1, 0, NA), c(.9, .5, .5, .1, .3), c("ks", "auc", "f1Score"),
                     weights = c(2, 1, 2, 5, 1), na_rm = TRUE, details = "curves"), want))
  }
  if (metric %in% names(cells)) {
    args <- list(y, p, cutoff = .5)
    if (metric == "fScore") args$beta <- 2
    return(case("strict .5, TN 2 FP 2 FN 1 TP 2", args, cells[[metric]]))
  }
  if (metric %in% c("mauc", "mlogLoss")) {
    want <- if (metric == "mauc") list(mauc = mean(one_vs_all), auc = one_vs_all) else
      -mean(log(probs[cbind(seq_along(classes), as.integer(classes))]))
    return(case("three ordered classes", list(classes, probs), want))
  }
  if (metric == "ce") return(case("explicit labels", list(y, as.integer(p > .5)), 3/7))
  if (metric %in% c("mae", "mse", "rmse", "msle", "rmsle")) {
    actual <- c(0, 1, 3)
    pred <- c(1, 1, 2)
    return(case("nonnegative regression", list(actual, pred), reference(metric, actual, pred)))
  }
  if (metric %in% c("auc", "brier", "gini", "logLoss"))
    return(case("binary numeric probabilities", list(y, p), reference(metric, y, p)))
  NULL
}

model_case <- function(metric, cls) {
  if (!cls %in% names(fits) || !metric %in% c("auc", "brier", "ce", "gini", "logLoss",
                                             "mae", "mse", "msle", "rmse", "rmsle")) return(NULL)
  if (metric == "ce" && cls == "lm")
    return(case("linear fit", list(fits$lm), NULL, "linear model|\\blm\\b|explicit class"))
  # Binary metrics need the classification tree's named event probability.
  # Only regression errors use predictions from the anova tree.
  source <- cls
  if (cls == "rpart" && metric %in% c("mae", "mse", "msle", "rmse", "rmsle"))
    source <- "regression_tree"
  truth <- if (cls %in% c("glm", "lm")) d$y else train$y
  case(paste("response", source), list(fits[[source]]), reference(metric, truth, scores[[source]]))
}

# Additional contract checks. These are targets, not legacy pass allowances.
f <- factor(c("no", "yes"))
a <- factor(c("a", "b"))
m <- cbind(b = c(.2, .9), a = c(.8, .1))
# Case masses 2, 1, 1, 4. Class a wins 14 of 15 units of pair mass. Class b
# ties mass 2, beats mass 1 and loses to mass 4. Class c wins every pair.
queue <- list(c("a", "a", "b", "c"),
              cbind(c = c(.3, .3, .3, .8), a = c(.9, .4, .6, .1), b = c(.5, .2, .5, .7)))
queue_auc <- c(a = 14/15, b = 2/7, c = 1)
edges <- list(
  ce.hand = case("eight-row GLM decisions, two errors", list(d$y, as.integer(scores$glm > .5)), 2/8),
  ce.higher = case("eight-row GLM decisions, cutoff .8", list(d$y, as.integer(scores$glm > .8)), 4/8),
  ce.logical = case("literal logical labels", list(c(TRUE, FALSE), c(TRUE, TRUE)), .5),
  ce.character = case("literal text labels", list(c("a", "b", "c"), c("a", "a", "c")), 1/3),
  ce.probabilities = case("explicit probability mode", list(0:1, c(.2, .9), type = "probability"), 0),
  ce.missing = case("failed prediction", list(0:1, c(0, NA_real_)), NULL, "missing|NA|finite"),
  auc.event = case("first level as event", list(f, c(.9, .2), event = "no"), 1),
  auc.adjacent = case("adjacent doubles", list(0:1, c(.5, .5 + .Machine$double.eps / 2)), 1),
  confusionMatrix.inclusive = case("inclusive equality", list(0:1, c(.5, .9), inclusive = TRUE),
                                   matrix(c(0, 1, 0, 1), 2)),
  specificity.boundary = case("negative tied at .5", list(0:1, c(.5, .9)), 1),
  mcc.boundary = case("negative tied at .5", list(0:1, c(.5, .9), .5), 1),
  kappa.boundary = case("negative tied at .5", list(0:1, c(.5, .9)), 1),
  specificity.factor = case("two-level truth", list(f, c(.2, .9)), 1),
  ce.reordered = case("same labels, reversed levels", list(f, factor(f, levels = rev(levels(f)))), 0),
  ce.short = case("unequal label lengths", list(0:1, 0), NULL, "length"),
  # Even with 0/1 training outcomes, an anova tree is not a classifier.
  ce.tree = case("regression tree", list(fits$regression_tree), NULL, "binary|classification tree"),
  auc.tree = case("regression tree", list(fits$regression_tree), NULL, "binary classification fit"),
  brier.tree = case("regression tree", list(fits$regression_tree), NULL, "binary classification fit"),
  gini.tree = case("regression tree", list(fits$regression_tree), NULL, "binary classification fit"),
  logLoss.tree = case("regression tree", list(fits$regression_tree), NULL, "Bernoulli or Poisson"),
  ce.poisson = case("Poisson GLM", list(glm(y ~ x, data = d, family = poisson())), NULL, "binomial|poisson"),
  ce.gaussian = case("Gaussian GLM", list(glm(y ~ x, data = d)), NULL, "binomial|gaussian"),
  auc.lower = case("lower scores", list(0:1, c(800, 500), direction = "lower"), 1),
  auc.weights = case("positive beats mass 2 of 3", list(c(0, 1, 0), c(.1, .5, .9), weights = c(2, 3, 1)), 2/3),
  auc.character = case("character labels", list(c("a", "b"), c(.2, .9)), 1),
  gini.tied = case("all scores tied", list(c(0, 0, 1, 1), rep(.5, 4)), 0),
  gini.reversed = case("all scores tied, reversed", list(c(1, 1, 0, 0), rep(.5, 4)), 0),
  mse.omit = case("joint omission", list(c(1, NA, 4), c(2, 3, 4), na_rm = TRUE), .5),
  logLoss.poisson = case("count and mean 5", list(5, 5, "poisson"), -dpois(5, 5, log = TRUE)),
  logLoss.impossible = case("positive count at mean zero", list(1, 0, "poisson"), Inf),
  mauc.named = case("reordered matrix", list(a, m), list(mauc = 1, auc = c(a = 1, b = 1))),
  mauc.weights = case("case weights, equal class average", c(queue, list(weights = c(2, 1, 1, 4))),
                      list(mauc = (14/15 + 2/7 + 1) / 3, auc = queue_auc)),
  mauc.prevalence = case("case weights, class masses 3, 1 and 4",
                         c(queue, list(weights = c(2, 1, 1, 4), average = "prevalence")),
                         list(mauc = (3 * 14/15 + 2/7 + 4) / 8, auc = queue_auc)),
  mauc.average = case("unsupported average", c(queue, list(average = "micro")), NULL, "macro.*prevalence"),
  modelMetrics.undefined = case("one class with defined and undefined metrics",
    list(c(0, 0), c(.1, .2), c("auc", "specificity")),
    list(summary = data.frame(n_input = 2L, n_retained = 2L, weight_sum = 2, auc = NA_real_, specificity = 1),
         details = setNames(list(), character()),
         diagnostics = list(rows = data.frame(n_input = 2L, n_retained = 2L, n_dropped = 0L, weight_sum = 2),
                            undefined = data.frame(table = "summary", row = 1L, metric = "auc",
                                                   reason = "one_class", stringsAsFactors = FALSE)))),
  modelMetrics.classes = case("class columns, case masses 3, 1 and 4",
    c(queue, list("mauc", weights = c(2, 1, 1, 4), average = "prevalence", details = "by_class")),
    list(summary = data.frame(n_input = 4L, n_retained = 4L, weight_sum = 8,
                              mauc = (3 * 14/15 + 2/7 + 4) / 8),
         details = list(by_class = data.frame(class = c("a", "b", "c"), n_retained = c(2L, 1L, 1L),
                                              weight_sum = c(3, 1, 4), auc = unname(queue_auc),
                                              stringsAsFactors = FALSE)),
         diagnostics = list(rows = data.frame(n_input = 4L, n_retained = 4L, n_dropped = 0L, weight_sum = 8),
                            undefined = data.frame(table = character(), row = integer(), metric = character(),
                                                   reason = character(), stringsAsFactors = FALSE)))),
  modelMetrics.groups = case("two vintages, pooled and averaged",
    list(c(0, 1, 0, 1), c(.1, .2, .8, .9), "auc", details = "overall",
         group_by = data.frame(vintage = c("A", "A", "B", "B"), stringsAsFactors = FALSE)),
    local({
      rows <- data.frame(vintage = c("A", "B"), n_input = 2L, n_retained = 2L, weight_sum = 2,
                         stringsAsFactors = FALSE)
      none <- data.frame(vintage = character(), table = character(), row = integer(),
                         metric = character(), reason = character(), stringsAsFactors = FALSE)
      list(summary = cbind(rows, auc = 1),
           details = list(overall = data.frame(aggregate = c("pooled", "macro", "weighted"),
                                               auc = c(.75, 1, 1), stringsAsFactors = FALSE)),
           diagnostics = list(rows = cbind(rows[1:3], n_dropped = 0L, rows[4]), undefined = none,
                              missing_keys = 0L))
    })),
  calibration_table.edges = case("bins that stop short of one", list(0:1, c(.1, .9), bins = c(0, .5)), NULL,
                                 "increasing edges from 0 to 1"),
  modelMetrics.calibration = case("two groups and two bins, one without forecast mass",
    list(c(0, 1, 0, 1), c(0, 0, .5, .75), c("ece", "oe"), type = "probability", bins = c(0, .5, 1),
         details = "calibration", group_by = data.frame(g = c("A", "A", "B", "B"), stringsAsFactors = FALSE)),
    local({
      rows <- data.frame(g = c("A", "B"), n_input = 2L, n_retained = 2L, weight_sum = 2, stringsAsFactors = FALSE)
      bins <- data.frame(g = c("A", "A", "B", "B"), bin = c(1L, 2L, 1L, 2L), lower = c(0, .5, 0, .5),
                         upper = c(.5, 1, .5, 1), n = c(2L, 0L, 0L, 2L), events = c(1L, 0L, 0L, 1L),
                         weight = c(2, 0, 0, 2), share = c(1, 0, 0, 1), mean_predicted = c(0, NA, NA, .625),
                         event_rate = c(.5, NA, NA, .5), gap = c(.5, NA, NA, -.125), stringsAsFactors = FALSE)
      list(summary = cbind(rows, ece = c(.5, .125), oe = c(NA, .8)), details = list(calibration = bins),
           diagnostics = list(rows = cbind(rows[1:3], n_dropped = 0L, rows[4]),
                              undefined = data.frame(g = "A", table = "summary", row = 1L, metric = "oe",
                                                     reason = "zero_denominator", stringsAsFactors = FALSE),
                              missing_keys = 0L))
    })),
  modelMetrics.key = case("missing group key", list(0:1, c(.1, .9), "auc", group_by = data.frame(g = c(1, NA))),
                          NULL, "Missing g at row 2"),
  modelMetrics.family = case("binary cutoff with class columns", c(queue, list("mauc", cutoff = .5)), NULL,
                             "cutoff does not apply"),
  modelMetrics.scale = case("probability loss on scores", list(0:1, c(300, 700), "brier"), NULL,
                            "type = .probability"),
  mlogLoss.named = case("reordered data frame", list(a, as.data.frame(m)), -mean(log(c(.8, .9)))),
  brier.invalid = case("out-of-range probabilities", list(0:1, c(-.1, 1.1)), NULL, "probabil|range|between"),
  msle.invalid = case("negative input", list(-.5, 0), NULL, "negative|nonnegative|positive"))
