plain <- function(x) {
  rownames(x) <- NULL
  x
}
# Direct weighted sums over an explicit membership test for each bin.
direct_bins <- function(y, p, w, edges) {
  k <- length(edges) - 1L
  total <- sum(w)
  do.call(rbind, lapply(seq_len(k), function(b) {
    i <- w > 0 & p >= edges[b] & (p < edges[b + 1L] | (b == k & p == 1))
    mass <- sum(w[i])
    mean_predicted <- if (any(i)) sum(w[i] * p[i]) / mass else NA_real_
    event_rate <- if (any(i)) sum(w[i] * y[i]) / mass else NA_real_
    data.frame(bin = b, lower = edges[b], upper = edges[b + 1L], n = sum(i), events = sum(y[i]),
               weight = mass, share = if (total > 0) mass / total else NA_real_,
               mean_predicted = mean_predicted, event_rate = event_rate,
               gap = event_rate - mean_predicted)
  }))
}

test_that("the contract fixture gives both scalars and every column of the table", {
  z <- calibration_table(c(0, 1, 0, 1), c(.1, .3, .8, 1), bins = c(0, .5, 1))
  expect_equal(z, list(
    bins = data.frame(bin = 1:2, lower = c(0, .5), upper = c(.5, 1), n = 2L, events = 1L, weight = 2,
                      share = .5, mean_predicted = c(.2, .9), event_rate = .5, gap = c(.3, -.4)),
    ece = .35, oe = 10 / 11, n_input = 4L, n_retained = 4L, weight_sum = 4, reason = NA_character_))
  expect_type(z$bins$n, "integer")
  expect_type(z$bins$events, "integer")
})

test_that("a bin takes its lower edge, and the last bin also takes one", {
  bin <- function(p, ...) which(calibration_table(0, p, ...)$bins$n == 1)
  suppressWarnings(expect_identical(bin(0), 1L))
  expect_identical(bin(1), 10L)
  expect_identical(vapply(1:9 / 10, bin, 1L), 2:10)
  # The neighbouring doubles of an interior edge fall on either side.
  half <- .5 + c(-1, 0, 2) * .Machine$double.eps / 4
  expect_identical(vapply(half, bin, 1L, bins = c(0, .5, 1)), c(1L, 2L, 2L))
  expect_identical(bin(1 - .Machine$double.eps / 2), 10L)
  expect_identical(bin(5e-324, bins = c(0, 5e-324, 1)), 2L)
  # Ten steps of 0.1 drift above the decimal edge that 3 / 10 hits exactly.
  expect_identical(bin(.3), 4L)
  expect_identical(bin(.3, bins = seq(0, 1, .1)), 3L)
  expect_identical(bin(.7, bins = 0:1), 1L)
})

test_that("perfect, constant and empty cases have exact answers", {
  y <- c(0, 0, 1, 1, 1)
  w <- rep(.1, 5)
  z <- calibration_table(y, y, weights = w)
  expect_identical(z$ece, 0)
  expect_identical(z$oe, 1)
  expect_identical(z$bins$event_rate, c(0, rep(NA, 8), 1))
  expect_identical(z$bins$gap, z$bins$event_rate * 0)
  expect_identical(z$bins$n, c(2L, rep(0L, 8), 3L))
  expect_identical(z$bins$weight[2:9], rep(0, 8))
  expect_identical(z$bins$share[2:9], rep(0, 8))
  # A constant forecast equal to the base rate is calibrated but ranks nothing.
  z <- calibration_table(y, rep(.6, 5), weights = w)
  expect_equal(c(z$ece, z$oe), c(0, 1))
  expect_identical(z$bins$share[7], 1)
  z <- calibration_table(y, rep(.2, 5))
  expect_equal(c(z$ece, z$oe), c(.4, 3))
  # Opposite errors cancel in one bin and show up in two.
  p <- c(.4, .4, .6, .6)
  y <- c(1, 1, 0, 0)
  expect_equal(calibration_table(y, p, bins = 0:1)$ece, 0)
  expect_equal(calibration_table(y, p, bins = c(0, .5, 1))$ece, .6)
  expect_equal(calibration_table(y, p, bins = c(0, .5, 1))$oe, 1)
})

test_that("one class is enough, and only a zero forecast total loses the ratio", {
  expect_silent(z <- calibration_table(c(0, 0), c(.1, .3)))
  expect_equal(c(z$ece, z$oe), c(.2, 0))
  expect_silent(z <- calibration_table(c(1, 1), c(.5, .3)))
  expect_equal(c(z$ece, z$oe), c(.6, 2.5))
  for (y in list(c(0, 0), c(0, 1), c(1, 1))) {
    expect_warning(z <- calibration_table(y, c(0, 0)), "ratio undefined for zero_denominator")
    expect_identical(z$reason, "zero_denominator")
    expect_identical(z$oe, NA_real_)
    expect_identical(z$ece, mean(y))
  }
  # A positive total counts, however small it is, and a zero-weight row does not.
  z <- calibration_table(c(1, 0), c(5e-324, 0))
  expect_identical(z$oe, Inf)
  expect_identical(z$reason, NA_character_)
  tiny <- calibration_table(c(1, 0), c(1e-300, 0), weights = c(1e-300, 1e300))
  expect_equal(tiny$oe / 1e300, 1)
  expect_warning(z <- calibration_table(0:1, 0:1, weights = 1:0), "zero_denominator")
  expect_identical(z$ece, 0)
})

test_that("weights count as copies and common scaling changes only the weight column", {
  y <- c(1, 0, 1, 0, 1, 0)
  p <- c(.05, .05, .5, .5, .97, .2)
  w <- c(1, 3, 2, 4, 1, 0)
  z <- calibration_table(y, p, weights = w)
  expect_identical(z$n_retained, 6L)
  expect_identical(z$bins$n[c(1, 3, 6, 10)], c(2L, 0L, 2L, 1L))
  copies <- calibration_table(rep(y, w), rep(p, w))
  same <- c("weight", "share", "mean_predicted", "event_rate", "gap")
  expect_equal(z$bins[same], copies$bins[same])
  expect_equal(z[c("ece", "oe")], copies[c("ece", "oe")])
  for (scale in c(.17, 1e-300, 1e306)) {
    scaled <- calibration_table(y, p, weights = w * scale)
    expect_equal(scaled$bins[same[-1]], z$bins[same[-1]])
    expect_equal(scaled[c("ece", "oe")], z[c("ece", "oe")])
    expect_equal(scaled$bins$weight / scale, z$bins$weight)
  }
  # Many small cases are not lost behind one large case.
  n <- 1e4
  z <- calibration_table(rep(1:0, c(1, n)), rep(.5, n + 1), weights = c(1e16, rep(1, n)))
  expect_identical(z$bins$weight[6], 1e16 + n)
})

test_that("the table and both scalars equal direct sums on random inputs", {
  set.seed(2200)
  for (trial in 1:60) {
    n <- sample(1:60, 1)
    y <- sample(0:1, n, TRUE)
    p <- sample(c(0, 1, 1:19 / 20, runif(5)), n, TRUE)
    w <- if (trial %% 3) sample(c(0, .5, 1, 4), n, TRUE, c(1, 2, 4, 1)) else rep(1, n)
    edges <- switch(trial %% 4 + 1, 0:10 / 10, c(0, .5, 1), 0:1, c(0, sort(sample(1:19 / 20, 4)), 1))
    z <- suppressWarnings(calibration_table(y, p, bins = edges, weights = if (trial %% 3) w))
    want <- direct_bins(y, p, w, edges)
    expect_equal(z$bins, want)
    expect_equal(z$ece, if (sum(w) > 0) sum(want$share * abs(want$gap), na.rm = TRUE) else NA_real_)
    expect_equal(z$oe, if (sum(w * p) > 0) sum(w * y) / sum(w * p) else NA_real_)
    expect_identical(sum(z$bins$n), sum(w > 0))
    i <- sample(n)
    expect_equal(suppressWarnings(calibration_table(y[i], p[i], bins = edges,
                                                    weights = if (trial %% 3) w[i])), z)
  }
})

test_that("missing rows, event labels and empty inputs follow the shared rules", {
  y <- c(0, 1, NA, 1, 0)
  p <- c(.1, .3, .5, NA, .8)
  w <- c(1, 2, 1, 1, NA)
  expect_error(calibration_table(y, p), "Missing actual at row 3")
  z <- calibration_table(y, p, weights = w, na_rm = TRUE)
  expect_identical(c(z$n_input, z$n_retained), c(5L, 2L))
  expect_equal(z[c("ece", "oe")], calibration_table(0:1, c(.1, .3), weights = 1:2)[c("ece", "oe")])
  label <- ifelse(c(0, 1, 0, 1) == 1, "bad", "good")
  expect_identical(calibration_table(label, c(.1, .3, .8, 1), event = "bad"),
                   calibration_table(c(0, 1, 0, 1), c(.1, .3, .8, 1)))
  expect_error(calibration_table(ifelse(label == "bad", "bad", "Good"), c(.1, .3, .8, 1)), "Supply event")
  blank <- data.frame(bin = 1:2, lower = c(0, .5), upper = c(.5, 1), n = 0L, events = 0L, weight = 0,
                      share = NA_real_, mean_predicted = NA_real_, event_rate = NA_real_, gap = NA_real_)
  run <- function(...) calibration_table(..., bins = c(0, .5, 1), na_rm = TRUE)
  for (input in list(list(numeric(), numeric()), list(NA_real_, .5), list(0:1, c(.2, .7), weights = c(0, 0)))) {
    expect_warning(z <- do.call(run, input), "Calibration undefined for")
    expect_equal(z$bins, blank)
    expect_identical(c(z$ece, z$oe), c(NA_real_, NA_real_))
    expect_identical(z$reason, if (length(input) == 3L) "zero_weight" else "empty")
  }
})

test_that("invalid edges, probabilities and options are errors", {
  y <- c(0, 1)
  p <- c(.2, .7)
  for (bad in list(10, 0, numeric(), c(0, .5), c(.1, 1), c(0, .5, .5, 1), c(0, .7, .3, 1), c(0, NA, 1),
                   c(0, Inf, 1), c("0", "1"), c(FALSE, TRUE), matrix(0:1, 1), NULL, factor(0:1)))
    expect_error(calibration_table(y, p, bins = bad), "increasing edges from 0 to 1")
  expect_error(calibration_table(y, c(.2, 1.1)), "probability in \\[0,1\\] at row 2")
  expect_error(calibration_table(y, c(.2, Inf)), "finite")
  expect_error(calibration_table(0:2, c(.2, .3, .4)), "binary|event")
  expect_error(calibration_table(y, p, c(0, .5, 1)), "unused")
  expect_error(calibration_table(y, p, weights = c(1, -1)), "nonnegative")
  expect_error(calibration_table(y), "requires a predicted vector")
  expect_error(calibration_table(lm(y ~ p)), "not supported for lm")
  native <- function(edges, rows = 2L, keep = TRUE)
    ModelMetrics:::calibration_bins_(y, p, NULL, rows, edges, keep)
  expect_error(native(1), "Invalid calibration dimensions")
  expect_error(native(c(.1, 1)), "Invalid calibration dimensions")
  expect_error(native(c(0, 1), 3L), "Invalid group stretches")
})

test_that("a report returns the same calibration as the separate function", {
  y <- c(0, 1, 0, 1, 1)
  p <- c(.1, .3, .8, 1, .5)
  w <- c(1, 2, 0, 1, 3)
  edges <- c(0, .25, .5, 1)
  one <- calibration_table(y, p, bins = edges, weights = w)
  expect_silent(z <- modelMetrics(y, p, c("oe", "auc", "ece"), type = "probability", weights = w,
                                  details = "calibration", bins = edges))
  expect_named(z$summary, c("n_input", "n_retained", "weight_sum", "oe", "auc", "ece"))
  expect_identical(z$summary$ece, one$ece)
  expect_identical(z$summary$oe, one$oe)
  expect_identical(z$details, list(calibration = one$bins))
  # Empty bins explain themselves through n and are not undefined metrics.
  expect_identical(nrow(z$diagnostics$undefined), 0L)
  default <- modelMetrics(y, p, "ece", type = "probability", details = "calibration")
  expect_identical(default$details$calibration, calibration_table(y, p)$bins)
  expect_identical(default$summary$ece, calibration_table(y, p)$ece)
})

test_that("a missing class does not explain an undefined ratio", {
  expect_silent(z <- modelMetrics(c(0, 0), c(0, 0), c("auc", "oe", "ece", "recall"), type = "probability"))
  expect_identical(z$summary$ece, 0)
  expect_identical(z$diagnostics$undefined, data.frame(
    table = "summary", row = 1L, metric = c("auc", "oe", "recall"),
    reason = c("one_class", "zero_denominator", "one_class"), stringsAsFactors = FALSE))
  for (why in c("empty", "zero_weight")) {
    z <- modelMetrics(c(0, if (why == "empty") NA else 1), c(.5, .5), c("ece", "oe"), type = "probability",
                      weights = c(if (why == "empty") NA else 0, 0), na_rm = TRUE, details = "calibration")
    expect_identical(z$diagnostics$undefined$reason, c(why, why))
    expect_identical(z$details$calibration$n, integer(10))
  }
  # Group A has one class and no forecast mass, B is sound, C loses its only row.
  z <- modelMetrics(c(0, 0, 0, 1, NA), c(0, 0, .5, .9, .2), c("oe", "auc", "ece"), type = "probability",
                    na_rm = TRUE, group_by = data.frame(g = c("A", "A", "B", "B", "C")), details = "overall")
  gap <- z$diagnostics$undefined
  why <- function(table, metric) gap$reason[gap$table == table & gap$metric == metric]
  expect_identical(why("summary", "oe"), c("zero_denominator", "empty"))
  expect_identical(why("summary", "auc"), c("one_class", "empty"))
  expect_identical(why("summary", "ece"), "empty")
  # The weighted means skip C, so each takes the reason from A.
  expect_identical(why("overall", "oe"), c("empty", "zero_denominator"))
  expect_identical(why("overall", "auc"), c("empty", "one_class"))
  expect_equal(z$details$overall$oe, c(1 / 1.4, NA, NA))
  expect_equal(z$details$overall$ece, c(.6 / 4, NA, .6 / 4))
})

test_that("grouped calibration equals separate calls and a pooled call", {
  set.seed(2201)
  for (trial in 1:20) {
    n <- sample(15:60, 1)
    y <- sample(c(0, 1, NA), n, TRUE, c(6, 5, 1))
    p <- sample(c(0:10 / 10, NA), n, TRUE)
    w <- if (trial %% 3) sample(c(0, .25, 1, 3, NA), n, TRUE)
    key <- data.frame(vintage = sample(c("q1", "q2", "q3", NA), n, TRUE, c(4, 3, 1, .5)),
                      channel = sample(1:2, n, TRUE), stringsAsFactors = FALSE)
    edges <- if (trial %% 2) 0:10 / 10 else c(0, .3, .9, 1)
    run <- function(i, ...) modelMetrics(y[i], p[i], c("ece", "brier", "oe"), type = "probability",
                                         weights = w[i], na_rm = TRUE, bins = edges, ...)
    z <- run(seq_len(n), group_by = key, details = c("calibration", "overall"))
    id <- ifelse(is.na(key$vintage), NA, paste(key$vintage, key$channel))
    for (g in seq_len(nrow(z$summary))) {
      name <- paste(z$summary$vintage[g], z$summary$channel[g])
      i <- which(id == name)
      one <- suppressWarnings(calibration_table(y[i], p[i], bins = edges, weights = w[i], na_rm = TRUE))
      bins <- z$details$calibration
      bins <- bins[paste(bins$vintage, bins$channel) == name, ]
      expect_equal(plain(bins[-(1:2)]), one$bins)
      expect_equal(z$summary$ece[g], one$ece)
      expect_equal(z$summary$oe[g], one$oe)
    }
    pooled <- run(!is.na(id))$summary
    expect_equal(unlist(z$details$overall[1, -1]), unlist(pooled[c("ece", "brier", "oe")]))
  }
})

test_that("calibration reuses the row scan and sorts nothing", {
  calls <- list()
  watch <- function(name) {
    force(name)
    original <- getFromNamespace(name, "ModelMetrics")
    function(...) {
      calls[[length(calls) + 1L]] <<- c(list(name), if (name == "calibration_bins_") list(...)[[6L]])
      original(...)
    }
  }
  local_mocked_bindings(input_rows_ = watch("input_rows_"), threshold_counts_ = watch("threshold_counts_"),
                        group_metrics_ = watch("group_metrics_"), calibration_bins_ = watch("calibration_bins_"),
                        .package = "ModelMetrics")
  y <- rep(0:1, 30)
  p <- rep(c(.2, .6, .4, .9, .7), 12)
  g <- data.frame(g = rep(1:3, each = 20))
  modelMetrics(y, p, c("ece", "oe", "brier"), type = "probability", group_by = g)
  expect_identical(calls, list(list("input_rows_"), list("group_metrics_"), list("calibration_bins_", FALSE)))
  calls <- list()
  modelMetrics(y, p, c("ece", "oe"), type = "probability", group_by = g, details = c("calibration", "overall"))
  expect_identical(calls, list(list("input_rows_"), list("calibration_bins_", TRUE),
                               list("calibration_bins_", FALSE)))
  calls <- list()
  modelMetrics(y, p, "recall", type = "probability")
  expect_identical(calls, list(list("input_rows_")))
})

test_that("a report rejects calibration on scores and bins that do nothing", {
  y <- c(0, 1)
  p <- c(.2, .7)
  for (metric in c("ece", "oe"))
    expect_error(modelMetrics(y, p, metric), paste(metric, 'requires type = "probability"'))
  expect_error(modelMetrics(y, p, details = "calibration"), 'calibration requires type = "probability"')
  for (metric in c("oe", "auc", "brier"))
    expect_error(modelMetrics(y, p, metric, type = "probability", bins = 0:1), "bins does not apply")
  expect_error(modelMetrics(y, p, "ece", type = "probability", bins = 5), "increasing edges")
  probs <- cbind(a = c(.2, .7), b = c(.8, .3))
  expect_error(modelMetrics(c("a", "b"), probs, "mlogLoss", type = "probability", bins = 0:1),
               "bins does not apply to class columns")
  expect_error(modelMetrics(y, p, "ece", type = "probability", details = "calibration",
                            group_by = data.frame(bin = 1:2)), "bin has the name of a report column")
})
