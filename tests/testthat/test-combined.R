# One scan validates every request. Count the native calls so that a second
# scan or a second ordering cannot return unnoticed.
count_calls <- function(code) {
  ns <- asNamespace("ModelMetrics")
  calls <- c(input_rows_ = 0, threshold_counts_ = 0, group_metrics_ = 0, curve_points_ = 0, sorts = 0)
  watch <- function(name) {
    real <- get(name, ns)
    function(...) {
      calls[[name]] <<- calls[[name]] + 1
      value <- real(...)
      if (name == "threshold_counts_") calls[["sorts"]] <<- calls[["sorts"]] + sum(value$sorts)
      value
    }
  }
  testthat::local_mocked_bindings(
    input_rows_ = watch("input_rows_"), threshold_counts_ = watch("threshold_counts_"),
    group_metrics_ = watch("group_metrics_"), curve_points_ = watch("curve_points_"), .package = "ModelMetrics")
  force(code)
  calls
}

test_that("a mixed request matches the four-row hand calculation", {
  # Only 0.9 clears a strict 0.5. Three pairs win and one ties.
  y <- c(0, 1, 0, 1)
  p <- c(.1, .5, .5, .9)
  z <- modelMetrics(y, p, c("auc", "ce", "brier", "gini"), type = "probability",
                    details = c("confusion", "curves"))
  expect_named(z, c("summary", "details", "diagnostics"))
  expect_equal(z$summary, data.frame(n_input = 4L, n_retained = 4L, weight_sum = 4,
                                     auc = .875, ce = .25, brier = .13, gini = .75))
  expect_identical(z$details$confusion,
                   matrix(c(2, 0, 1, 1), 2, dimnames = list(c("predicted_0", "predicted_1"),
                                                          c("actual_0", "actual_1"))))
  expect_identical(z$details$curves$threshold, c(Inf, .9, .5, .1))
  expect_named(z$details, c("confusion", "curves"))
  expect_equal(z$diagnostics$rows, data.frame(n_input = 4L, n_retained = 4L,
                                              n_dropped = 0L, weight_sum = 4))
  expect_identical(nrow(z$diagnostics$undefined), 0L)
  expect_identical(binaryMetrics(y, p, c("auc", "ce", "brier", "gini"), type = "probability",
                                 details = c("confusion", "curves")), z)
})

test_that("every decision metric keeps its public name and requested position", {
  # TN 2, FP 1, FN 1, TP 3, with one negative exactly at the cutoff.
  y <- c(0, 0, 0, 1, 1, 1, 1)
  p <- c(.2, .5, .9, .3, .7, .8, .9)
  want <- c(tpr = 3/4, precision = 3/4, ppv = 3/4, npv = 2/3, recall = 3/4, sensitivity = 3/4,
            specificity = 2/3, tnr = 2/3, f1Score = 3/4, fScore = 15/20, balancedAccuracy = 17/24,
            youdenJ = 5/12, jaccard = 3/5, lrPlus = 9/4, lrMinus = 3/8, diagnosticOdds = 6,
            kappa = 5/12, mcc = 5/12, accuracy = 5/7, ce = 2/7, fpr = 1/3, fnr = 1/4)
  z <- modelMetrics(y, p, names(want), beta = 2)
  expect_equal(unlist(z$summary[-(1:3)]), want)
  # TP 2, FP 2, FN 1 separates F1, 4/7, from F2, 10/16. Beta reaches both outputs.
  z <- modelMetrics(c(0, 0, 0, 0, 1, 1, 1), c(.1, .2, .6, .7, .4, .8, .9),
                    c("fScore", "f1Score"), beta = 2, thresholds = .5)
  expect_equal(z$summary[4:5], data.frame(fScore = 10/16, f1Score = 4/7))
  expect_equal(z$details$thresholds[c("fScore", "f1Score")], z$summary[4:5])
  # Equality now counts as positive, so the tied negative moves to FP.
  expect_equal(modelMetrics(y, p, c("specificity", "ce"), inclusive = TRUE)$summary[4:5],
               data.frame(specificity = 1/3, ce = 3/7))
})

test_that("curve scalars match the hand-checked ranking fixtures", {
  z <- modelMetrics(c(1, 0, 1), c(.9, .5, .1),
                    c("average_precision", "pr_auc_trapezoid", "auc", "ks_threshold"))
  expect_equal(unlist(z$summary[-(1:3)]),
               c(average_precision = 5/6, pr_auc_trapezoid = 19/24, auc = 1/2, ks_threshold = .9))
  z <- modelMetrics(c(0, 0, 1, 1), c(.1, .7, .6, .9), c("pauc", "ks"), fpr_range = c(.25, .75))
  expect_equal(unlist(z$summary[-(1:3)]), c(pauc = 3/8, ks = 1/2))
})

test_that("combined results equal separate calls on the same rows and weights", {
  set.seed(2020)
  decisions <- c("accuracy", "balancedAccuracy", "fpr", "fnr", "youdenJ", "jaccard", "lrPlus",
                 "lrMinus", "diagnosticOdds", "precision", "recall", "specificity", "npv",
                 "f1Score", "mcc", "kappa")
  curves <- c("auc", "pauc", "ks", "ks_signed", "ks_threshold", "average_precision", "pr_auc_trapezoid")
  for (trial in 1:40) {
    n <- sample(5:60, 1)
    y <- factor(sample(c("no", "yes", NA), n, TRUE, c(5, 5, 1)), levels = c("yes", "no"))
    p <- sample(c(0:10 / 10, NA), n, TRUE)
    w <- if (trial %% 3) sample(c(0, .25, 1, 3, NA), n, TRUE)
    lower <- trial %% 4 == 0
    opts <- list(event = if (trial %% 2) "yes" else "no", weights = w, na_rm = TRUE,
                 direction = if (lower) "lower" else "higher")
    rule <- c(opts, list(cutoff = .4, inclusive = trial %% 5 == 0))
    probability <- if (!lower) c("brier", "logLoss")
    cuts <- c(.4, .9, 0, .4)
    before <- serialize(list(y, p, w), NULL)
    z <- do.call(modelMetrics, c(list(y, p, c(curves, "gini", "ce", probability, decisions)), rule,
                                 list(thresholds = cuts, details = c("gains", "curves", "deciles"),
                                      type = if (lower) "score" else "probability",
                                      fpr_range = c(.2, .7))))
    expect_identical(serialize(list(y, p, w), NULL), before)
    alone <- function(f, ...) suppressWarnings(do.call(f, c(list(y, p), ...)))
    for (m in decisions) expect_identical(z$summary[[m]], alone(m, rule), info = m)
    expect_identical(z$summary$ce, alone("ce", rule, type = "score"))
    for (m in probability)
      expect_identical(z$summary[[m]], alone(m, opts[c("event", "weights", "na_rm")]), info = m)
    ranking <- alone("ranking_curves", opts, list(fpr_range = c(.2, .7)))
    for (m in curves) expect_identical(z$summary[[m]], ranking[[m]], info = m)
    expect_equal(z$summary$gini, alone("gini", opts), tolerance = 1e-14)
    gains <- alone("gains_table", opts)
    expect_identical(z$details, list(gains = gains$points, curves = ranking$points,
                                     deciles = gains$deciles, thresholds = z$details$thresholds))
    expect_identical(z$details$thresholds$cutoff, cuts)
    for (j in seq_along(cuts)) {
      at <- rule
      at$cutoff <- cuts[j]
      for (m in c("recall", "ce"))
        expect_equal(z$details$thresholds[[m]][j],
                     alone(m, at, if (m == "ce") list(type = "score")), tolerance = 1e-14)
    }
  }
})

test_that("lower scores rank events the same with and without curves", {
  # Two of the three pairs win when a lower score means the event.
  y <- c(1, 0, 1, 1)
  x <- c(300, 500, 700, 400)
  for (w in list(NULL, c(2, 2, 2, 2))) {
    expect_equal(modelMetrics(y, x, "auc", weights = w, direction = "lower")$summary$auc, 2/3)
    expect_equal(modelMetrics(y, x, c("auc", "ks"), weights = w, direction = "lower")$summary$auc, 2/3)
  }
  # With weights 3, 1, 2, 5 the winning events carry 8 of 10 units.
  expect_equal(modelMetrics(y, x, c("auc", "gini"), weights = c(3, 1, 2, 5),
                            direction = "lower")$summary[4:5], data.frame(auc = .8, gini = .6))
})

test_that("one scan and at most one ordering serve the whole request", {
  y <- rep(0:1, 20)
  p <- rep(c(.2, .6, .4, .9, .7), 8)
  none <- c(input_rows_ = 1, threshold_counts_ = 0, group_metrics_ = 0, curve_points_ = 0, sorts = 0)
  one <- replace(none, "group_metrics_", 1)
  expect_identical(count_calls(modelMetrics(
    y, p, c("recall", "mcc", "brier", "logLoss", "ce"), type = "probability",
    details = "confusion")), one)
  ranked <- replace(one, c("threshold_counts_", "sorts"), 1)
  expect_identical(count_calls(modelMetrics(
    y, p, c("auc", "gini", "ks", "pauc", "recall", "brier"), type = "probability",
    thresholds = c(.1, .9, .5), details = c("curves", "gains", "deciles", "confusion"))),
    replace(ranked, "curve_points_", 1))
  # Without a table of curves, their areas never leave native code.
  expect_identical(count_calls(modelMetrics(y, p, c("auc", "ks"))), replace(ranked, "group_metrics_", 0))
  # Fixed cutoffs alone need one pass over the rows and no ordering.
  expect_identical(count_calls(modelMetrics(y, p, "recall", thresholds = c(.5, .2))),
                   replace(none, "threshold_counts_", 1))
  # Without curves, AUC and Gini share one call to the fast pair count.
  expect_identical(count_calls(modelMetrics(y, p, c("auc", "gini", "somers_d", "recall"))),
                   one)
  expect_identical(count_calls(modelMetrics(y, p, c("auc", "gini"), weights = rep(1:4, 10))), one)
})

test_that("undefined results carry reasons without warnings or lost metrics", {
  all_details <- c("confusion", "curves", "gains", "deciles")
  ask <- function(y, p, ...) modelMetrics(y, p, c("auc", "recall", "specificity", "brier", "ks"),
                                         type = "probability", thresholds = .15,
                                         details = all_details, ...)
  expect_silent(z <- ask(c(0, 0), c(.1, .2)))
  expect_equal(unlist(z$summary[-(1:3)]),
               c(auc = NA, recall = NA, specificity = 1, brier = .025, ks = NA))
  expect_identical(z$diagnostics$undefined,
                   data.frame(table = c("summary", "summary", "summary", "thresholds"), row = 1L,
                              metric = c("auc", "recall", "ks", "recall"), reason = "one_class",
                              stringsAsFactors = FALSE))
  expect_identical(z$details$thresholds$specificity, .5)
  expect_identical(c(nrow(z$details$curves), nrow(z$details$gains), nrow(z$details$deciles)),
                   c(0L, 0L, 0L))
  # No case clears the cutoff. Recall is zero, and only precision lacks a denominator.
  z <- modelMetrics(0:1, c(.1, .2), c("precision", "recall"))
  expect_identical(z$summary$recall, 0)
  expect_identical(z$diagnostics$undefined[c("metric", "reason")],
                   data.frame(metric = "precision", reason = "zero_denominator",
                              stringsAsFactors = FALSE))
  expect_silent(z <- ask(0:1, c(.1, .9), weights = c(0, 0)))
  expect_true(all(is.na(z$summary[-(1:3)])))
  expect_identical(unique(z$diagnostics$undefined$reason), "zero_weight")
  expect_identical(z$summary$n_retained, 2L)
  expect_silent(z <- ask(c(NA, 1), c(.1, NA), na_rm = TRUE))
  expect_identical(unique(z$diagnostics$undefined$reason), "empty")
  expect_identical(z$diagnostics$rows, data.frame(n_input = 2L, n_retained = 0L,
                                                  n_dropped = 2L, weight_sum = 0))
  expect_identical(unname(z$details$confusion), matrix(0, 2, 2))
})

test_that("requests are explicit and inapplicable options are rejected", {
  y <- 0:1
  p <- c(.2, .9)
  expect_error(modelMetrics(y, p), "at least one")
  expect_error(modelMetrics(y, p, character()), "at least one")
  expect_error(modelMetrics(y, p, "AUC"), "Unknown metrics: AUC.*auc")
  expect_error(modelMetrics(y, p, c("auc", "auc")), "distinct")
  expect_error(modelMetrics(y, p, NA_character_), "distinct")
  expect_error(modelMetrics(y, p, 1), "distinct")
  expect_error(modelMetrics(y, p, "auc", details = "roc"), "Unknown details: roc")
  expect_error(modelMetrics(y, p, "brier"), 'type = "probability"')
  expect_error(modelMetrics(y, p * 2, "auc", type = "probability"), "probability")
  expect_error(modelMetrics(y, p, "auc", type = "probability", direction = "lower"), "higher")
  expect_error(modelMetrics(y, p, "auc", cutoff = .5), "cutoff does not apply")
  expect_error(modelMetrics(y, p, "auc", inclusive = TRUE), "inclusive does not apply")
  expect_error(modelMetrics(y, p, "f1Score", beta = 2), "beta does not apply")
  expect_error(modelMetrics(y, p, "ks", fpr_range = c(0, .5)), "fpr_range does not apply")
  expect_error(modelMetrics(y, p, "recall", cutoff = c(.2, .5)), "thresholds")
  expect_error(modelMetrics(y, p, "recall", thresholds = Inf), "finite")
  expect_error(modelMetrics(y, p, "fScore", beta = 0), "beta")
  expect_error(modelMetrics(y, p, "pauc", fpr_range = c(.5, .5)), "fpr_range")
  expect_error(modelMetrics(y, p, "auc", group = y), "unused")
  expect_error(modelMetrics(y, c(.2, NA), "auc"), "Missing predicted")
  expect_error(modelMetrics(y, .2, "auc"), "same length")
  expect_error(modelMetrics(c(1.5, 2.5), p, "auc"), "binary truth")
  expect_error(modelMetrics(y, p), "Metrics: auc.*diagnosticOdds. Details: confusion")
  expect_error(modelMetrics(y, data.frame(a = p), "auc"), "vector for one score column")
  expect_error(modelMetrics(y, array(p, 2), "auc"), "vector for one score column")
  expect_error(binaryMetrics(y, cbind(a = p, b = 1 - p), "auc"), "modelMetrics")
  expect_error(modelMetrics(y, p, "auc", classes = 0:1), "classes does not apply to one score vector")
  expect_error(modelMetrics(y, p, "auc", average = "macro"), "average does not apply to one score vector")
  expect_error(modelMetrics(y), "modelMetrics\\(\\) requires a predicted vector")
  expect_error(binaryMetrics(y), "binaryMetrics\\(\\) requires a predicted vector")
  expect_error(modelMetrics(lm(dist ~ speed, cars), metrics = "auc"), "not supported for lm")
  # Tables and thresholds can be requested without scalars.
  expect_named(modelMetrics(y, p, thresholds = .5)$details$thresholds,
               c("cutoff", "tp", "fp", "fn", "tn"))
  expect_named(modelMetrics(y, p, details = "curves")$summary, c("n_input", "n_retained", "weight_sum"))
})
