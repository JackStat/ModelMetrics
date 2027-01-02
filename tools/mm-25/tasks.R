# The same answer from several routes: one report against separate calls, and
# the candidate against other packages. Each route runs in this session, in
# rotating order. Packages that are not installed are listed as missing.
# Usage: Rscript tools/mm-25/tasks.R LIBRARY OUT.tsv [SIZES] [BATCHES] [TASKS]
a <- commandArgs(TRUE)
source("tools/mm-25/cases.R")
library(ModelMetrics, lib.loc = a[1], warn.conflicts = FALSE)
sizes <- as.numeric(strsplit(if (is.na(a[3])) "1000,100000,1000000" else a[3], ",")[[1]])
batches <- if (is.na(a[4])) 9L else as.integer(a[4])
only <- if (is.na(a[5])) "" else a[5]
if (requireNamespace("data.table", quietly = TRUE)) invisible(data.table::setDTthreads(1))

names7 <- c("recall", "specificity", "precision", "npv", "f1Score", "kappa", "accuracy")
trapezoid <- function(x, y) { i <- order(x, y); x <- c(0, x[i], 1); y <- c(0, y[i], 1); sum(diff(x) * (y[-1] + y[-length(y)]) / 2) }
summary_of <- function(z) as.numeric(unlist(z$summary[-(1:3)]))

prepare <- function(n) {
  e <- make_inputs(n)
  e$truth <- factor(e$y, levels = 0:1)
  e$first <- factor(e$y, levels = 1:0)   # yardstick's Brier score takes the first level as the event
  e$weight <- rexp(n)
  e$call <- factor(e$label, levels = 0:1)
  e$frame <- data.frame(truth = e$truth, call = e$call, p = e$uniform, g = e$vintage)
  q <- as.data.frame(e$q10)
  e$multi <- data.frame(obs = e$class10, pred = e$class10, q)
  e
}

# `read` turns a route's result into the numbers that have to agree.
task <- function(want, ..., read = list()) list(want = want, routes = eval(substitute(alist(...))), read = read)
number <- function(z) as.numeric(unlist(z))
tasks <- list(
  # One report against separate calls.
  report_discrimination = task(quote({ a <- area(y, uniform); c(a, 2 * a - 1) }),
    combined = modelMetrics(y, uniform, c("auc", "gini", "ks", "average_precision")),
    separate = list(auc(y, uniform), gini(y, uniform), ranking_curves(y, uniform)),
    read = list(combined = function(z) summary_of(z)[1:2], separate = function(z) c(z[[1]], z[[2]]))),
  report_auc_alone = task(quote(area(y, uniform)),
    combined = modelMetrics(y, uniform, "auc"), separate = auc(y, uniform), read = list(combined = summary_of)),
  report_nine_metrics = task(quote(c(area(y, uniform), mean((y - uniform)^2), -mean(log(ifelse(y == 1, uniform, 1 - uniform))))),
    combined = modelMetrics(y, uniform, c("auc", "brier", "logLoss", "recall", "specificity", "precision", "f1Score", "mcc", "ece"), type = "probability"),
    separate = list(auc(y, uniform), brier(y, uniform), logLoss(y, uniform), recall(y, uniform), specificity(y, uniform),
                    precision(y, uniform), f1Score(y, uniform), mcc(y, uniform, .5), calibration_table(y, uniform)$ece),
    read = list(combined = function(z) summary_of(z)[1:3], separate = function(z) number(z[1:3]))),
  report_curves_and_gains = task(quote(area(y, uniform)),
    combined = modelMetrics(y, uniform, "auc", details = c("curves", "gains", "deciles")),
    separate = list(auc(y, uniform), ranking_curves(y, uniform), gains_table(y, uniform)),
    read = list(combined = summary_of, separate = function(z) z[[1]])),
  report_ten_classes = task(quote(c(by_class(class10, q10)[1], -mean(log(q10[cbind(seq_along(class10), as.integer(class10))])))),
    combined = modelMetrics(class10, q10, c("mauc", "mlogLoss"), type = "probability"),
    separate = list(mauc(class10, q10), mlogLoss(class10, q10)),
    read = list(combined = summary_of, separate = function(z) c(z[[1]]$mauc, z[[2]]))),
  # The candidate against other packages.
  auc = task(quote(area(y, uniform)),
    ModelMetrics = auc(y, uniform),
    pROC = pROC::auc(y, uniform, levels = c(0, 1), direction = "<", quiet = TRUE),
    ROCR = ROCR::performance(ROCR::prediction(uniform, y), "auc")@y.values,
    Metrics = Metrics::auc(y, uniform),
    yardstick = yardstick::roc_auc_vec(truth, uniform, event_level = "second")),
  auc_weighted = task(quote({ w <- weight; mass <- rowsum(cbind(w * y, w * (1 - y)), uniform); below <- cumsum(mass[, 2]) - mass[, 2] / 2
      sum(mass[, 1] * below) / sum(mass[, 1]) / sum(mass[, 2]) }),
    ModelMetrics = auc(y, uniform, weights = weight),
    yardstick = yardstick::roc_auc_vec(truth, uniform, event_level = "second", case_weights = hardhat::importance_weights(weight))),
  partial_auc = task(quote(NULL),
    ModelMetrics = modelMetrics(y, uniform, "pauc", fpr_range = c(0, .1)),
    pROC = pROC::auc(y, uniform, levels = c(0, 1), direction = "<", quiet = TRUE, partial.auc = c(1, .9)),
    read = list(ModelMetrics = summary_of)),
  average_precision = task(quote(NULL),
    ModelMetrics = modelMetrics(y, uniform, "average_precision"),
    yardstick = yardstick::average_precision_vec(truth, uniform, event_level = "second"),
    read = list(ModelMetrics = summary_of)),
  roc_points = task(quote(area(y, uniform)),
    ModelMetrics = ranking_curves(y, uniform),
    pROC = pROC::roc(y, uniform, levels = c(0, 1), direction = "<", quiet = TRUE),
    ROCR = ROCR::performance(ROCR::prediction(uniform, y), "tpr", "fpr"),
    yardstick = yardstick::roc_curve(frame, truth, p, event_level = "second"),
    read = list(ModelMetrics = function(z) trapezoid(z$points$fpr, z$points$tpr),
                pROC = function(z) trapezoid(1 - z$specificities, z$sensitivities),
                ROCR = function(z) trapezoid(z@x.values[[1]], z@y.values[[1]]),
                yardstick = function(z) trapezoid(1 - z$specificity, z$sensitivity))),
  logLoss = task(quote(-mean(log(ifelse(y == 1, uniform, 1 - uniform)))),
    ModelMetrics = logLoss(y, uniform), Metrics = Metrics::logLoss(y, uniform),
    yardstick = yardstick::mn_log_loss_vec(truth, uniform, event_level = "second")),
  brier = task(quote(mean((y - uniform)^2)),
    ModelMetrics = brier(y, uniform), Metrics = Metrics::mse(y, uniform),
    yardstick = yardstick::brier_class_vec(first, uniform)),
  rmse = task(quote(sqrt(mean((amount - estimate)^2))),
    ModelMetrics = rmse(amount, estimate), Metrics = Metrics::rmse(amount, estimate),
    caret = caret::RMSE(estimate, amount), yardstick = yardstick::rmse_vec(amount, estimate)),
  mae = task(quote(mean(abs(amount - estimate))),
    ModelMetrics = mae(amount, estimate), Metrics = Metrics::mae(amount, estimate),
    caret = caret::MAE(estimate, amount), yardstick = yardstick::mae_vec(amount, estimate)),
  seven_decisions = task(quote(with(as.list(cells(y, uniform)), c(tp / (tp + fn), tn / (tn + fp), tp / (tp + fp), tn / (tn + fn),
      2 * tp / (2 * tp + fp + fn), 2 * (tp * tn - fp * fn) / ((tp + fp) * (fp + tn) + (tp + fn) * (fn + tn)), (tp + tn) / (tp + tn + fp + fn)))),
    ModelMetrics = modelMetrics(y, uniform, names7),
    caret = caret::confusionMatrix(call, truth, positive = "1"),
    yardstick = yardstick::metric_set(yardstick::sens, yardstick::spec, yardstick::ppv, yardstick::npv, yardstick::f_meas,
                                      yardstick::kap, yardstick::accuracy)(frame, truth = truth, estimate = call, event_level = "second"),
    read = list(ModelMetrics = summary_of, yardstick = function(z) z$.estimate,
                caret = function(z) unname(c(z$byClass[c("Sensitivity", "Specificity", "Pos Pred Value", "Neg Pred Value", "F1")],
                                             z$overall[c("Kappa", "Accuracy")])))),
  auc_100_groups = task(quote(by_group(y, uniform, vintage)),
    ModelMetrics = modelMetrics(y, uniform, "auc", group_by = frame["g"]),
    yardstick = yardstick::roc_auc(dplyr::group_by(frame, g), truth, p, event_level = "second"),
    read = list(ModelMetrics = function(z) z$summary$auc[order(z$summary$g)], yardstick = function(z) z$.estimate[order(z$g)])),
  mlogLoss_10_classes = task(quote(-mean(log(q10[cbind(seq_along(class10), as.integer(class10))]))),
    ModelMetrics = mlogLoss(class10, q10), caret = caret::mnLogLoss(multi, lev = levels(class10)),
    yardstick = yardstick::mn_log_loss_vec(class10, q10)),
  mauc_10_classes = task(quote(by_class(class10, q10)[1]),
    ModelMetrics = mauc(class10, q10), yardstick = yardstick::roc_auc_vec(class10, q10, estimator = "macro"),
    read = list(ModelMetrics = function(z) z$mauc)))

package_of <- function(route) if (route %in% c("ModelMetrics", "combined", "separate")) character() else
  c(route, if (route == "yardstick") c("hardhat", "dplyr"))
rows <- list()
for (n in sizes) {
  e <- prepare(n)
  for (name in grep(only, names(tasks), value = TRUE)) {
    x <- tasks[[name]]
    want <- as.numeric(eval(x$want, e))
    here <- vapply(names(x$routes), function(r) all(vapply(package_of(r), requireNamespace, NA, quietly = TRUE)), NA)
    run <- lapply(x$routes[here], function(call) eval(base::call("function", NULL, call), e))
    times <- status <- gap <- bytes <- list()
    slow <- FALSE
    for (r in names(run)) {
      start <- Sys.time()
      z <- tryCatch(suppressWarnings(suppressMessages(run[[r]]())), error = identity)
      first <- as.numeric(difftime(Sys.time(), start, units = "secs"))
      slow <- slow || first > 2
      if (inherits(z, "error")) { status[[r]] <- paste("error:", gsub("[\t\n]", " ", conditionMessage(z))); run[[r]] <- NULL; next }
      got <- if (is.null(x$read[[r]])) number(z) else as.numeric(x$read[[r]](z))
      if (!length(want)) want <- got   # no base R formula: the routes have to agree with each other
      gap[[r]] <- if (length(got) != length(want) || !identical(is.na(got), is.na(want))) Inf else
        max(0, abs(got - want) / pmax(1, abs(want)), na.rm = TRUE)
      status[[r]] <- if (gap[[r]] <= 1e-12) "agrees" else "differs"
      log <- tempfile(); Rprofmem(log); suppressWarnings(suppressMessages(run[[r]]())); Rprofmem(NULL)
      bytes[[r]] <- sum(as.numeric(sub(" .*", "", grep("^[0-9]", readLines(log), value = TRUE)))); unlink(log)
      attr(run[[r]], "times") <- max(1, min(100, ceiling(.004 / first)))
      rm(z)
    }
    # Nine paired batches, or three if one call of any route takes over two seconds.
    for (b in seq_len(if (slow) min(3L, batches) else batches)) for (r in names(run)[(seq_along(run) + b) %% length(run) + 1]) {
      reps <- attr(run[[r]], "times"); f <- run[[r]]
      if (!b %% 3) gc(FALSE)
      start <- Sys.time()
      for (i in seq_len(reps)) suppressWarnings(suppressMessages(f()))
      times[[r]] <- c(times[[r]], 1000 * as.numeric(difftime(Sys.time(), start, units = "secs")) / reps)
    }
    own <- median(times[[names(x$routes)[1]]])
    for (r in names(x$routes)) rows[[length(rows) + 1]] <- data.frame(task = name, rows = format(n, scientific = FALSE), route = r,
      version = if (length(package_of(r)) && here[[r]]) as.character(packageVersion(r)) else if (here[[r]]) "-" else "missing",
      ms = if (r %in% names(times)) signif(median(times[[r]]), 4) else NA, iqr = if (r %in% names(times)) signif(IQR(times[[r]]), 3) else NA,
      times_first = if (r %in% names(times)) signif(median(times[[r]]) / own, 4) else NA,
      bytes = if (r %in% names(bytes)) bytes[[r]] else NA, gap = if (r %in% names(gap)) signif(gap[[r]], 3) else NA,
      status = if (r %in% names(status)) status[[r]] else "not installed", batches = length(times[[r]]))
  }
}
table <- do.call(rbind, rows)
write.table(table, a[2], sep = "\t", quote = FALSE, row.names = FALSE)
options(width = 170)
print(table[c("task", "rows", "route", "ms", "times_first", "gap", "status")], row.names = FALSE)
