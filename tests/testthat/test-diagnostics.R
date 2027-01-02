test_that("four-cell diagnostic formulas agree with mixed_counts", {
  y <- c(0, 0, 0, 1, 1, 1, 1)
  x <- c(.2, .5, .9, .3, .7, .8, .9)
  expected <- c(accuracy = 5/7, balancedAccuracy = 17/24, fpr = 1/3, fnr = 1/4,
                youdenJ = 5/12, jaccard = 3/5, lrPlus = 9/4, lrMinus = 3/8,
                diagnosticOdds = 6)
  for (name in names(expected)) {
    f <- get(name)
    expect_equal(f(y, x), expected[[name]])
    expect_equal(f(y, -x, -.5, direction = "lower"), expected[[name]])
    expect_equal(f(y, x, weights = rep(1e-200, 7)), expected[[name]])
    expect_equal(f(y, x, weights = rep(1e200, 7)), expected[[name]])
  }
  expect_identical(ppv, precision)
  expect_identical(recall, sensitivity)
  expect_identical(recall, tpr)
  expect_identical(specificity, tnr)
})

test_that("thresholds agree with scalar diagnostics on identical rows and weights", {
  y <- factor(c("yes", "no", "yes", "no", "no", "yes", NA))
  x <- c(.2, .1, .5, .5, .8, .9, .3)
  w <- c(.5, 1.5, 0, .25, .75, 2, 1)
  cuts <- c(.5, .35, .5)
  fun <- list(accuracy = accuracy, balanced_accuracy = balancedAccuracy,
              fpr = fpr, fnr = fnr, youden_j = youdenJ, jaccard = jaccard,
              lr_plus = lrPlus, lr_minus = lrMinus, diagnostic_odds = diagnosticOdds)
  for (inc in c(TRUE, FALSE)) {
    result <- .threshold_sweep(y, x, cuts, w, inclusive = inc, na_rm = TRUE,
                               event = "yes", type = "probability")$thresholds
    for (name in names(fun)) {
      values <- vapply(cuts, function(cut) {
        fun[[name]](y, x, cut, weights = w, inclusive = inc, na_rm = TRUE,
                    event = "yes", type = "probability")
      }, numeric(1))
      expect_equal(values, result[[name]])
    }
  }
  expect_equal(accuracy(y, x, weights = w, na_rm = TRUE), (1.5 + .25 + 2) / sum(w[1:6]))
})

test_that("boundary decisions and undefined ratios retain their own denominators", {
  expect_equal(accuracy(0:1, c(.5, .9)), 1)
  expect_equal(accuracy(0:1, c(.5, .9), inclusive = TRUE), .5)
  expect_equal(accuracy(0, 0), 1)
  expect_equal(lrMinus(0:1, 0:1), 0)
  expect_equal(lrPlus(0:1, 1:0), 0)
  expect_equal(diagnosticOdds(0:1, 1:0), 0)
  expect_warning(lrPlus(0:1, 0:1), "zero_denominator")
  expect_warning(lrMinus(0:1, 1:0), "zero_denominator")
  expect_warning(diagnosticOdds(0:1, 0:1), "zero_denominator")
  for (f in list(balancedAccuracy, fnr, youdenJ, jaccard, lrPlus, lrMinus, diagnosticOdds)) {
    expect_warning(value <- f(0, 0), "one_class")
    expect_identical(value, NA_real_)
  }
  expect_warning(fpr(1, 1), "one_class")
  expect_warning(accuracy(1, 1, weights = 0), "zero_weight")
  expect_warning(accuracy(numeric(), numeric()), "empty")
  expect_error(accuracy(0:1, 0:1, c(.1, .5)), "one cutoff")
  expect_error(accuracy(0:1, 0:1, unknown = TRUE), "unused")
})

test_that("extreme ratios preserve finite odds and exact zeros", {
  y <- c(1, 0, 1, 0)
  x <- c(1, 1, 0, 0)
  expect_equal(diagnosticOdds(y, x, weights = c(1e300, 1e-20, 1e-20, 1e-320)),
               1e300 * 1e-320 / 1e-40, tolerance = 1e-11)
  expect_identical(diagnosticOdds(y, x, weights = c(1e300, 1e-20, 1e-20, 0)), 0)
})
