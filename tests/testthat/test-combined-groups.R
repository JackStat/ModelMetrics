ask <- c("auc", "brier", "recall", "precision", "ks")
plain <- function(x) {
  rownames(x) <- NULL
  x
}

test_that("vintages rank perfectly alone and lose a pair when pooled", {
  z <- modelMetrics(c(0, 1, 0, 1), c(.1, .2, .8, .9), c("auc", "brier"), type = "probability",
                    group_by = data.frame(vintage = c("A", "A", "B", "B")), details = "overall")
  expect_equal(z$summary, data.frame(vintage = c("A", "B"), n_input = 2L, n_retained = 2L, weight_sum = 2,
                                     auc = 1, brier = c(.325, .325)))
  expect_equal(z$details, list(overall = data.frame(aggregate = c("pooled", "macro", "weighted"),
                                                    auc = c(.75, 1, 1), brier = .325)))
  expect_identical(z$diagnostics$missing_keys, 0L)
  expect_identical(nrow(z$diagnostics$undefined), 0L)
})

test_that("the contract's omission example keeps empty groups and counts missing keys", {
  y <- c(0, 1, 1, 0, 1, 1)
  p <- c(.1, .8, NA, .2, .6, .7)
  w <- c(1, 2, 3, 0, NA, 1)
  key <- data.frame(site = c("B", "A", "B", "A", "C", NA))
  run <- function(w) modelMetrics(y, p, c("brier", "auc"), type = "probability", weights = w,
                                  group_by = key, na_rm = TRUE, details = "overall")
  expect_error(modelMetrics(y, p, "auc", weights = w, group_by = key), "Missing")
  expect_silent(z <- run(w))
  expect_equal(z$summary, data.frame(site = c("B", "A", "C"), n_input = c(2L, 2L, 1L),
                                     n_retained = c(1L, 2L, 0L), weight_sum = c(1, 2, 0),
                                     brier = c(.01, .04, NA), auc = NA_real_))
  expect_identical(z$diagnostics$missing_keys, 1L)
  expect_identical(z$diagnostics$rows$n_dropped, c(1L, 0L, 1L))
  # The pooled AUC exists although no group has both classes. The weighted
  # Brier mean skips the empty group and equals the pooled score.
  expect_equal(z$details$overall, data.frame(aggregate = c("pooled", "macro", "weighted"),
                                             brier = c(.03, NA, .03), auc = c(1, NA, NA)))
  expect_identical(z$diagnostics$undefined, data.frame(
    site = c("C", "B", "A", "C", NA, NA, NA),
    table = rep(c("summary", "overall"), c(4, 3)), row = c(3L, 1:3, 2L, 2L, 3L),
    metric = c("brier", "auc", "auc", "auc", "brier", "auc", "auc"),
    reason = c("empty", "one_class", "one_class", "empty", "empty", "empty", "one_class"),
    stringsAsFactors = FALSE))
  z <- run(c(1, 0, 3, 0, NA, 1))
  expect_identical(z$summary$weight_sum, c(1, 0, 0))
  expect_identical(z$diagnostics$undefined$reason[z$diagnostics$undefined$table == "summary"],
                   c("zero_weight", "empty", "one_class", "zero_weight", "empty"))
  z <- run(c(0, 0, 3, 0, NA, 1))
  expect_true(all(is.na(z$details$overall[-1])))
  expect_identical(unique(z$diagnostics$undefined$reason[z$diagnostics$undefined$row == 1L &
                                                           is.na(z$diagnostics$undefined$site)]), "zero_weight")
})

test_that("grouped reports equal split-and-apply under any row order and weight scale", {
  set.seed(2100)
  every <- c("auc", "gini", "pauc", "ks", "ks_signed", "ks_threshold", "average_precision",
             "pr_auc_trapezoid", "recall", "precision", "fScore", "mcc", "kappa", "ce", "accuracy")
  tables <- c("curves", "gains", "deciles")
  for (trial in 1:25) {
    n <- sample(20:80, 1)
    y <- sample(c(0, 1, NA), n, TRUE, c(6, 5, 1))
    p <- sample(c(0:10 / 10, NA), n, TRUE)
    w <- if (trial %% 3) sample(c(0, .25, 1, 3, NA), n, TRUE)
    key <- data.frame(vintage = factor(sample(c("q1", "q2", "q3", NA), n, TRUE, c(4, 3, 1, .5)),
                                       levels = c("q3", "q2", "q1")), channel = sample(1:2, n, TRUE))
    lower <- trial %% 4 == 0
    metrics <- c(every, if (!lower) c("brier", "logLoss"))
    args <- list(metrics = metrics, na_rm = TRUE, event = 1, cutoff = .4, thresholds = c(.9, .2, .9),
                 inclusive = trial %% 2 == 0, direction = if (lower) "lower" else "higher", beta = 2,
                 type = if (lower) "score" else "probability", fpr_range = c(.1, .6))
    run <- function(i, scale = 1, ..., details = tables)
      do.call(binaryMetrics, c(list(y[i], p[i], weights = if (!is.null(w)) w[i] * scale,
                                    details = details, ...), args))
    before <- serialize(list(y, p, w, key), NULL)
    expect_silent(z <- run(seq_len(n), group_by = key, details = c(tables, "confusion", "overall")))
    expect_identical(serialize(list(y, p, w, key), NULL), before)
    whole <- !is.na(key$vintage)
    seen <- unique(key[whole, ])
    expect_equal(z$summary[1:2], plain(seen))
    expect_identical(z$diagnostics$missing_keys, sum(!whole))
    of <- function(x, g) {
      at <- x$vintage == seen$vintage[g] & x$channel == seen$channel[g]
      plain(x[which(at), -(1:2), drop = FALSE])
    }
    for (g in seq_len(nrow(seen))) {
      i <- which(whole & key$vintage == seen$vintage[g] & key$channel == seen$channel[g])
      alone <- run(i)
      expect_equal(of(z$summary, g), alone$summary)
      for (name in c(tables, "thresholds")) expect_equal(of(z$details[[name]], g), alone$details[[name]])
      expect_equal(unlist(of(z$details$confusion, g)),
                   c(tp = 0, fp = 0, fn = 0, tn = 0) + run(i, details = "confusion")$details$confusion[c(4, 2, 3, 1)])
      mine <- of(z$diagnostics$undefined, g)
      expect_equal(mine[c("table", "metric", "reason")],
                   alone$diagnostics$undefined[c("table", "metric", "reason")])
    }
    # Pooled values use the rows with complete keys. The means use the groups.
    overall <- z$details$overall
    expect_equal(overall[1, -1], run(which(whole))$summary[-(1:3)])
    mass <- z$summary$weight_sum
    for (m in metrics) {
      expect_equal(overall[2, m], mean(z$summary[[m]]))
      expect_equal(overall[3, m], weighted.mean(z$summary[[m]][mass > 0], mass[mass > 0]))
    }
    # Row order changes only the order of the groups. Scaling weights changes only mass.
    ix <- sample(n)
    moved <- run(ix, 1 / 8, group_by = key[ix, ])
    for (g in seq_len(nrow(seen))) expect_equal(of(moved$summary, g)[-(1:3)], of(z$summary, g)[-(1:3)])
  }
})

test_that("grouped class columns equal separate multiclass reports", {
  set.seed(2101)
  for (trial in 1:25) {
    n <- sample(20:60, 1)
    y <- factor(sample(c("a", "b", "c", NA), n, TRUE, c(5, 4, 3, 1)), levels = c("c", "a", "b"))
    p <- matrix(sample(1:5, 3 * n, TRUE), n, dimnames = list(NULL, c("a", "b", "c")))
    p <- p / rowSums(p)
    p[sample(3 * n, 1)] <- NA
    w <- if (trial %% 2) sample(c(0, 1, 2.5, NA), n, TRUE)
    key <- data.frame(day = as.Date("2026-01-01") + sample(c(0:2, NA), n, TRUE, c(5, 3, 1, 1)))
    run <- function(i, ..., details = "by_class")
      modelMetrics(y[i], if (trial %% 3) p[i, ] else as.data.frame(p[i, ]), c("mauc", "mlogLoss"),
                   type = "probability", weights = w[i], na_rm = TRUE, details = details,
                   average = if (trial %% 2) "prevalence" else "macro", ...)
    expect_silent(z <- run(seq_len(n), group_by = key, details = c("overall", "by_class")))
    expect_named(z$details, c("overall", "by_class"))
    days <- unique(key$day[!is.na(key$day)])
    expect_identical(z$summary$day, days)
    for (g in seq_along(days)) {
      alone <- run(which(key$day == days[g]))
      expect_equal(plain(z$summary[g, -1]), alone$summary)
      expect_equal(plain(z$details$by_class[z$details$by_class$day == days[g], -1]), alone$details$by_class)
    }
    expect_equal(z$details$overall[1, -1], run(which(!is.na(key$day)))$summary[-(1:3)])
  }
})

test_that("groups share one scan and each is ordered at most once", {
  ns <- asNamespace("ModelMetrics")
  calls <- c(input_rows_ = 0, threshold_counts_ = 0, group_metrics_ = 0, sorts = 0)
  watch <- function(name) {
    real <- get(name, ns)
    function(...) {
      calls[[name]] <<- calls[[name]] + 1
      value <- real(...)
      if (name == "threshold_counts_") calls[["sorts"]] <<- calls[["sorts"]] + sum(value$sorts)
      value
    }
  }
  local_mocked_bindings(input_rows_ = watch("input_rows_"), threshold_counts_ = watch("threshold_counts_"),
                        group_metrics_ = watch("group_metrics_"), .package = "ModelMetrics")
  y <- rep(0:1, 30)
  p <- rep(c(.2, .6, .4, .9, .7), 12)
  count <- function(...) {
    calls[] <<- 0
    modelMetrics(y, p, ..., group_by = data.frame(g = rep(1:3, each = 20)))
    unname(calls)
  }
  expect_identical(count(c("recall", "mcc"), details = "confusion"), c(1, 0, 0, 0))
  expect_identical(count(c("auc", "gini", "recall")), c(1, 0, 1, 0))
  expect_identical(count(c("auc", "ks", "recall"), thresholds = c(.1, .5),
                         details = c("curves", "gains", "deciles")), c(1, 1, 0, 3))
  # The pooled ranking needs one further ordering and no further scan.
  expect_identical(count(c("auc", "ks"), details = "overall"), c(1, 2, 0, 4))
})

test_that("group keys keep their type and are validated before scoring", {
  y <- c(0, 1, 0, 1)
  p <- c(.1, .9, .4, .6)
  # Labels that print alike, a factor with an unused level and two nearby doubles stay distinct.
  key <- data.frame(code = c("1", "01", "1", "01"), x = c(.1, .1 + 1e-16 * 2, .1, .1 + 1e-16 * 2))
  z <- modelMetrics(y, p, "ce", group_by = key)
  expect_identical(z$summary$code, c("1", "01"))
  expect_identical(z$summary$x, key$x[1:2])
  f <- factor(c("b", "b", "a", "a"), levels = c("a", "b", "unused"))
  expect_identical(modelMetrics(y, p, "auc", group_by = data.frame(f))$summary$f, f[c(1, 3)])
  # A character event comes from the whole input, even where a group lacks a class.
  z <- modelMetrics(c("good", "good", "late", "late"), p, "recall", group_by = data.frame(g = c(1, 1, 2, 2)))
  expect_identical(z$summary$recall, c(NA, .5))
  expect_error(modelMetrics(y, p, "auc", group_by = f), "group_by must be an aligned data frame")
  expect_error(modelMetrics(y, p, "auc", group_by = data.frame(g = 1:3)), "aligned")
  expect_error(modelMetrics(y, p, "auc", group_by = data.frame(g = c(1, 1, 2, NA))), "Missing g at row 4")
  expect_error(modelMetrics(y, p, "auc", group_by = data.frame(auc = f)), "auc has the name of a report column")
  expect_error(modelMetrics(y, p, "auc", details = "curves", group_by = data.frame(tpr = f)), "tpr")
  expect_error(modelMetrics(y, p, "auc", details = "overall"), "overall requires group_by")
  expect_error(modelMetrics(y, p, details = "overall", group_by = data.frame(f)), "at least one metric")
  expect_error(modelMetrics(y, p, "ce", weights = rep(1e308, 4), details = "overall",
                            group_by = data.frame(g = 1:4)), "overflow")
  # No complete key leaves an empty report with the same columns.
  expect_silent(z <- modelMetrics(y, p, ask, type = "probability", thresholds = .5, na_rm = TRUE,
                                  group_by = data.frame(g = rep(NA, 4)),
                                  details = c("curves", "gains", "deciles", "confusion", "overall")))
  expect_identical(nrow(z$summary), 0L)
  expect_named(z$summary, c("g", "n_input", "n_retained", "weight_sum", ask))
  expect_identical(unname(vapply(z$details, nrow, 1L)), c(0L, 0L, 0L, 0L, 3L, 0L))
  expect_identical(unique(z$diagnostics$undefined$reason), "empty")
  expect_identical(z$diagnostics$missing_keys, 4L)
})
