test_that("boundary and boundary_inclusive give one consistent decision per row", {
  y <- 0:1
  x <- c(.5, .9)
  # MM-05 returned 0, NaN and 0 for specificity, MCC and kappa even
  # though the matrix has one true negative and one true positive.
  expect_identical(confusionMatrix(y, x), diag(2))
  for (f in list(precision, ppv, npv, recall, tpr, sensitivity, specificity, tnr,
                 fScore, f1Score, mcc, kappa))
    expect_equal(f(y, x, .5), 1)
  expect_equal(ce(y, x, type = "probability"), 0)
  expect_equal(confusionMatrix(y, x, inclusive = TRUE), matrix(c(0, 1, 0, 1), 2))
  for (f in list(precision, ppv)) expect_equal(f(y, x, inclusive = TRUE), .5)
  for (f in list(specificity, tnr, kappa)) expect_equal(f(y, x, inclusive = TRUE), 0)
  for (f in list(sensitivity, tpr, recall)) expect_equal(f(y, x, inclusive = TRUE), 1)
  for (f in list(fScore, f1Score)) expect_equal(f(y, x, inclusive = TRUE), 2/3)
  for (f in list(mcc, npv)) {
    expect_warning(value <- f(y, x, .5, inclusive = TRUE), "zero_denominator")
    expect_identical(value, NA_real_)
  }
  expect_equal(ce(y, x, type = "score", inclusive = TRUE), .5)
  expect_equal(confusionMatrix(1:0, x, direction = "lower"), matrix(c(1, 0, 1, 0), 2))
  expect_equal(confusionMatrix(1:0, x, inclusive = TRUE, direction = "lower"), diag(2))
  expect_equal(confusionMatrix(y, c(.5, .5 + .Machine$double.eps / 2)), diag(2))
})

test_that("no_predicted_positive distinguishes an undefined ratio from zero", {
  y <- 0:1
  x <- c(.1, .3)
  # MM-05 returned 0 when precision or NPV had a zero denominator.
  expect_warning(p <- precision(y, x), "zero_denominator")
  expect_identical(p, NA_real_)
  expect_warning(n <- npv(y, 1 - x), "zero_denominator")
  expect_identical(n, NA_real_)
  expect_equal(recall(y, x), 0)
  expect_equal(specificity(y, x), 1)
  expect_equal(f1Score(y, x), 0)
  expect_equal(fScore(y, x, beta = 1), 0)
  expect_equal(ce(y, x, type = "probability"), .5)
  expect_warning(a <- f1Score(c(0, 0), x), "one_class")
  expect_identical(a, NA_real_)
  expect_warning(b <- recall(y, x, weights = c(1, 0)), "one_class")
  expect_identical(b, NA_real_)
  expect_warning(k <- kappa(0, .1), "one_class")
  expect_identical(k, NA_real_)
  expect_equal(kappa(0, .9), 0)
  expect_equal(precision(y, rev(y)), 0)
  expect_equal(npv(y, rev(y)), 0)
  expect_equal(mcc(y, rev(y), .5), -1)
  expect_equal(kappa(y, rev(y)), -1)
})

test_that("mixed_counts and asymmetric weights preserve predicted rows and truth columns", {
  y <- c(0, 0, 0, 1, 1, 1, 1)
  x <- c(.2, .5, .9, .3, .7, .8, .9)
  expect_equal(confusionMatrix(y, x), matrix(c(2, 1, 1, 3), 2))
  expect_equal(precision(y, x), 3/4)
  expect_equal(npv(y, x), 2/3)
  expect_equal(recall(y, x), 3/4)
  expect_equal(specificity(y, x), 2/3)
  expect_equal(f1Score(y, x), 3/4)
  expect_equal(mcc(y, x, .5), 5/12)
  expect_equal(kappa(y, x), 5/12)
  expect_equal(ce(y, x, type = "score"), 2/7)

  truth <- factor(c("n", "n", "y", "y"), levels = c("y", "n"))
  score <- c(.2, .5, .1, .8)
  w <- c(2, 3, 5, 7)
  # TN=2, FP=3, FN=5, TP=7. A transpose would interchange 3 and 5.
  cm <- confusionMatrix(truth, score, .5, TRUE, event = "y", inclusive = TRUE, weights = w)
  expect_identical(cm, matrix(c(2, 3, 5, 7), 2, dimnames =
    list(c("predicted_0", "predicted_1"), c("actual_0", "actual_1"))))
  expect_equal(ce(truth, score, type = "score", weights = w, event = "y", inclusive = TRUE), 8/17)
  expect_equal(fScore(truth, score, .5, 2, event = "y", inclusive = TRUE, weights = w), 35/58)
  expect_equal(fScore(truth, score, .5, .5, event = "y", inclusive = TRUE, weights = w), 35/52)
  expect_equal(fScore(truth, score, .5, 1, weights = w), f1Score(truth, score, weights = w))
  expect_equal(confusionMatrix(truth, score, weights = w), matrix(c(5, 7, 5, 0), 2))
})

test_that("label CE stays literal and thresholding is explicit", {
  expect_equal(ce(0:1, c(.2, .8)), 1)
  expect_equal(ce(0:1, c(.2, .8), type = "probability"), 0)
  expect_equal(ce(0:1, c(10, -5), type = "score", direction = "lower", cutoff = 0), 0)
  expect_equal(ce(c("a", "b", "c"), c("b", "b", "c"), weights = c(1, 3, 0)), .25)
  expect_equal(ce(0:1, c(1, 1), type = "label", weights = c(0, 2)), 0)
  expect_error(ce(0:1, 0:1, cutoff = .5), "Label")
  expect_error(ce(0:1, 0:1, inclusive = FALSE), "Label")
  expect_error(ce(0:1, 0:1, direction = "higher"), "Label")
  expect_error(ce(0:1, 0:1, event = 1), "Label")
  expect_error(ce(0:1, 0:1, type = "auto"), "type")
  expect_error(ce(0:1, 0:1, type = "probability", direction = "lower"), "Probability")
  expect_error(ce(0:1, 0:1, type = "probability", cutoff = -1), "Probability")
  expect_error(ce(0:1, c(0, 2), type = "probability", weights = c(1, 0)), "probability")
  expect_error(ce(0:1, 0:1, weights = 1), "aligned")
  expect_error(confusionMatrix(0:1, 0:1, inclusive = 1), "logical")
  expect_error(recall(0:1, 0:1, direction = "auto"), "direction")
  expect_error(mcc(0:1, 0:1), "cutoff")
  expect_error(input_rows_(0:1, 0:1, NULL, NULL, 1L, "labels", FALSE, .5), "cutoff")
  for (beta in list(0, -1, NA, Inf, NaN, 1:2, "1"))
    expect_error(fScore(0:1, 0:1, beta = beta), "beta")
})

test_that("zero mass and missing rows are reported once without changing labels", {
  y <- c(1, 0, 1, 0, NA)
  x <- c(.9, .5, 0, NA, .2)
  w <- c(2, 1, NA, 1, 1)
  before <- serialize(list(y, x, w), NULL)
  expect_equal(confusionMatrix(y, x, weights = w, na_rm = TRUE), diag(c(1, 2)))
  expect_equal(ce(y, x, weights = w, type = "score", na_rm = TRUE), 0)
  expect_identical(serialize(list(y, x, w), NULL), before)
  expect_identical(confusionMatrix(numeric(), numeric()), matrix(0, 2, 2))
  expect_identical(confusionMatrix(0:1, 0:1, weights = c(0, 0)), matrix(0, 2, 2))
  for (f in list(precision, recall, specificity, npv, f1Score, fScore, mcc, kappa)) {
    expect_warning(a <- f(numeric(), numeric(), .5), "empty")
    expect_identical(a, NA_real_)
    seen <- character()
    value <- withCallingHandlers(f(0:1, 0:1, .5, weights = c(0, 0)), warning = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    expect_identical(value, NA_real_)
    expect_length(seen, 1L)
    expect_match(seen, "zero_weight")
  }
  expect_warning(ce(0:1, 0:1, weights = c(0, 0)), "zero_weight")
  expect_warning(ce(0:1, 0:1, type = "score", weights = c(0, 0)), "zero_weight")
})

test_that("extreme positive weights and beta preserve defined scores", {
  for (w in list(c(1e200, 1e-200), c(1e-200, 1e200), c(1e150, 1e150))) {
    expect_equal(mcc(0:1, 0:1, .5, weights = w), 1)
    expect_equal(kappa(0:1, 0:1, weights = w), 1)
    expect_equal(mcc(0:1, 1:0, .5, weights = w), -1)
  }
  expect_equal(fScore(0:1, c(1, 1), beta = 1e200, weights = c(1e200, 1e-200)), .5)
  smallest <- rep(.Machine$double.xmin * .Machine$double.eps, 2)
  expect_equal(kappa(0:1, 0:1, weights = smallest), 1)
  expect_equal(f1Score(0:1, c(1, 1), weights = smallest), 2/3)
  for (b in c(1e-200, 1e200)) {
    expect_equal(fScore(0:1, 0:1, beta = b), 1)
    expect_equal(fScore(0:1, 0:1 * 0, beta = b), 0)
  }
})

test_that("a single cutoff and the sorted sweep agree on tied and omitted scores", {
  y <- factor(c("n", "y", "n", "y", NA, "n"), levels = c("y", "n"))
  x <- c(-0, 0, -.1, .1, 1, NA)
  w <- c(1, 2, 3, 4, 5, 6)
  expect_error(.threshold_sweep(y, x, 0, keep_blocks = NA), "keep_blocks")
  for (direction in c("higher", "lower")) for (inclusive in c(FALSE, TRUE)) {
    run <- function(cut) .threshold_sweep(y, x, cut, w, event = "y", direction = direction,
                                         inclusive = inclusive, na_rm = TRUE)
    fixed <- run(0)
    sorted <- run(c(0, .1, 0))
    expect_equal(fixed$groups$score_sorts, 0)
    expect_equal(fixed$groups$n_dropped, 2)
    expect_equal(fixed$thresholds, sorted$thresholds[1, ])
    got <- ce(y, x, type = "score", event = "y", cutoff = 0, direction = direction,
              weights = w, inclusive = inclusive, na_rm = TRUE)
    expect_equal(got, fixed$thresholds$ce)
  }
})
