context("One input contract for vector metrics")

test_that("binary mapping is global and rejection precedes native indexing", {
  y <- factor(c("yes", "no"), levels = c("yes", "no"))
  x <- c(.1, .9)
  # MM-02 github.log: specificity on factor codes was NaN; 1/2 AUC was 0.
  expect_equal(specificity(y, x), 1)
  expect_equal(auc(y, x), auc(as.character(y), x, event = "no"))
  expect_equal(auc(y, x, event = "yes"), 0)
  expect_equal(auc(c(1, 2), x, event = 2), 1)
  expect_error(auc(c(1, 2), x), "event")
  expect_error(auc(c("a", "b"), x, event = "c"), "event")
  expect_error(auc(c("a", "a"), x), "event")
  expect_error(auc(c(0, 1, 2), c(.1, .2, NA), na_rm = TRUE), "binary")
  expect_equal(auc(c(TRUE, FALSE), x, event = FALSE), 1)
  expect_equal(auc(0:1, rev(x), direction = "lower"), 1)
  expect_error(auc(y, x, event = NA), "event")
  expect_equal(ce(y, factor(y, levels = rev(levels(y)))), 0)
  expect_equal(ce(c("a", "c", "b"), c("a", "b", "b")), 1/3)
  expect_error(ce(y, 0:1), "labels")
  expect_error(ce(1, Inf), "finite")
})

test_that("one_class, zero_weight and adjacent preserve distinct outcomes", {
  expect_warning(a <- auc(c(0, 0), c(.1, .2)), "one_class")
  expect_identical(a, NA_real_)
  expect_warning(g <- gini(c(0, 0), c(.1, .2)), "one_class")
  expect_identical(g, NA_real_)
  expect_equal(brier(c(0, 0), c(.1, .2)), .025)
  single <- .threshold_sweep(c(0, 0), c(.1, .2), .5)$thresholds
  expect_true(is.na(single$precision))
  expect_true(is.na(single$sensitivity))
  expect_equal(single$specificity, 1)
  y <- c(1, 0, 1)
  s <- c(.2, .1, .9)
  w <- c(0, 1, 0)
  expect_warning(a <- auc(y, s, weights = w), "one_class")
  expect_identical(a, NA_real_)
  expect_equal(brier(y, s, weights = w), .01)
  expect_warning(b <- brier(y, s, weights = w * 0), "zero_weight")
  expect_identical(b, NA_real_)
  z <- .threshold_sweep(y, s, .5, w)
  expect_true(is.na(z$thresholds$sensitivity))
  expect_equal(z$groups$n_retained, 3L)
  x <- c(.5, .5 + .Machine$double.eps / 2)
  expect_equal(auc(0:1, x), 1)
  expect_equal(gini(0:1, x), 1)
  expect_equal(.threshold_sweep(0:1, x, .5)$thresholds$tp, 1)
})

test_that("missing fields share a mask, including overlaps and missing keys", {
  y <- factor(c("yes", NA, "no", "yes", NA, "yes", "no"), levels = c("no", "yes"))
  x <- c(.8, NA, .2, .3, .4, NaN, .1)
  w <- c(2, 1, 0, NA, 3, 1, 4)
  group <- data.frame(site = c("b", "a", "a", "b", "c", "b", NA))
  before <- serialize(list(y, x, w, group), NULL)
  z <- .threshold_sweep(y, x, .5, w, group, na_rm = TRUE)
  expect_identical(as.character(z$keys$site), c("b", "a", "c"))
  expect_equal(z$groups$n_input, c(3, 2, 1))
  expect_equal(z$groups$n_retained, c(1, 1, 0))
  expect_equal(z$groups$n_dropped, c(2, 1, 1))
  expect_equal(z$groups$weight_sum, c(2, 0, 0))
  expect_equal(z$missing_keys, 1)
  expect_equal(z$thresholds$tp, c(2, 0, 0))
  expect_identical(serialize(list(y, x, w, group), NULL), before)
  # MM-02 github.log: na_rm was ignored, producing NA. Errors are 1 and 0.
  expect_equal(mse(c(1, NA, 4), c(2, 3, 4), na_rm = TRUE), .5)
  expect_equal(ce(c(NA, "a", "b"), c("a", NA, "b"), na_rm = TRUE), 0)
  expect_error(mse(c(1, NaN), c(0, 2)), "actual at row 2")
})

test_that("bad data cannot hide behind missing or zero-weight rows", {
  for (f in list(auc, brier, logLoss, ce, gini, mse, mae, rmse, msle, rmsle,
                 confusionMatrix, ppv, precision, npv, sensitivity, recall, tpr,
                 specificity, tnr, fScore, f1Score, kappa)) {
    expect_error(f(0:1, .1), "length")
    expect_error(f(0, c(.1, .9)), "length")
    expect_error(f(0:1, as.Date(0:1)), "vector")
  }
  expect_error(mcc(0:1, 1, .5), "length")
  expect_error(auc(0:1, 0:1, weights = 1), "length")
  expect_error(auc(0:1, 0:1, weights = c(Inf, 1)), "weights")
  expect_error(brier(c(NA, 1), c(-.1, .9), na_rm = TRUE), "probability")
  expect_error(brier(0:1, c(0, 1.1), weights = c(1, 0)), "probability")
  expect_error(logLoss(0:1, c(0, 1.1)), "probability")
  expect_error(logLoss(1.1, 1, "poisson"), "count")
  expect_error(logLoss(1, -1, "poisson"), "nonnegative")
  expect_error(msle(-.5, 0), "nonnegative")
  expect_error(mse(NA_real_, Inf, na_rm = TRUE), "finite")
  expect_error(auc(c(0, 2), c(1, NA), weights = c(1, 0), na_rm = TRUE), "event")
  expect_error(confusionMatrix(0:1, 0:1, 1:2), "cutoff")
  expect_error(fScore(0:1, 0:1, beta = 0), "beta")
  expect_error(mse(1, 2, na_rm = 1), "logical")
  expect_error(auc(0:1, 0:1, typo = 1), "unused")
})

test_that("weights and exact score ties are handled without changing inputs", {
  y <- c(0L, 1L, 0L)
  x <- c(a = .1, b = .5, c = .9)
  w <- c(2, 3, 1)
  original <- serialize(list(x, y, w), NULL)
  # The event beats two negative units and loses to one. Old AUC ignored w.
  expect_equal(auc(y, x, weights = w), 2/3)
  expect_equal(auc(y, x, weights = w * 1e-200), 2/3)
  expect_equal(auc(y, x, weights = w * 1e200), 2/3)
  expect_equal(auc(y, c(1, 1, 2), weights = w), 1/3)
  expect_equal(auc(0:1, c(-2147483647L, 2147483647L), weights = c(1, 1)), 1)
  expect_equal(auc(y, x), .5)
  expect_identical(serialize(list(x, y, w), NULL), original)
  expect_equal(auc(c(FALSE, NA, TRUE), x, na_rm = TRUE), 1)
  expect_equal(brier(c("yes", "yes"), c(.2, .3), event = "no"), .065)
  expect_error(auc(0:1, 0:1, weights = c(-1, 1)), "nonnegative")
  expect_error(auc(0:1, 0:1, weights = c(TRUE, FALSE)), "numeric")
  expect_error(auc(0:1, 0:1, weights = rep(.Machine$double.xmax, 2)), "overflow")
  expect_error(auc(0:1, 0:1, direction = "auto"), "direction")
  expect_error(auc(c(1, Inf), 0:1, event = 1), "finite")
  expect_error(auc(list(0, 1), 0:1), "label")
  expect_error(auc(0:1, 0:1, event = "1"), "event")
  expect_error(logLoss(0:1, 0:1, "poisson", event = 1), "event")
  expect_equal(logLoss(5, 5, "poisson"), 5 - 5 * log(5) + log(120))
  expect_equal(logLoss(1, 0, "poisson"), Inf)
  expect_error(confusionMatrix(0:1, 0:1, use_names = NA), "logical")
  expect_error(.threshold_sweep(0:1, 0:1, 2, type = "probability"), "Probability")
  expect_error(.threshold_sweep(0:1, 0:1, .5, type = "invalid"), "type")
  expect_equal(.threshold_sweep(0:1, 0:1, .5, type = "probability")$thresholds$tp, 1)
})

test_that("multiclass validation precedes indexing and shares one omission mask", {
  y <- factor(c("a", "b"))
  p <- cbind(b = c(.2, .9), a = c(.8, .1))
  before <- serialize(list(y, p), NULL)
  # Positional indexing formerly selected .2 and .1 and gave macro AUC 0.
  expected <- -mean(log(c(.8, .9)))
  expect_equal(mlogLoss(y, p), expected)
  expect_equal(mauc(y, p)$mauc, 1)
  expect_equal(mlogLoss(y, unname(p), classes = c("b", "a")), expected)
  expect_identical(serialize(list(y, p), NULL), before)
  expect_error(mauc(y, unname(p)), "column names")
  expect_error(mlogLoss(c(1, NaN), unname(p), classes = c("1", "NaN")), "actual at row 2")
  expect_equal(mlogLoss(c(1, NaN), unname(p), classes = c("1", "NaN"), na_rm = TRUE),
               -log(.2))
  expect_error(mlogLoss(y, p[1, , drop = FALSE]), "one row")
  expect_error(mauc(y, cbind(a = 1:2, a = 2:1)), "unique")
  expect_error(mlogLoss(y, data.frame(a = 1:2, b = letters[1:2])), "numeric")
  expect_error(mlogLoss(y, p / 2), "sum to one")
  expect_error(mlogLoss(y, p * 2), "probability")
  expect_error(mauc(y, p * Inf), "finite")
  expect_error(mauc(c("a", "c"), p, classes = c("a", "b")), "Unknown")
  expect_error(mauc(y, p, classes = c("b", NA)), "classes")
  expect_error(mauc(c(1, Inf), p), "finite")
  expect_error(observed_probabilities_(c(1, 3), p), "index")
  expect_error(observed_probabilities_(1, p), "dimensions")
  p[1, 1] <- NA
  expect_error(mlogLoss(y, p), "predicted at row 1")
  expect_equal(mlogLoss(y, p, na_rm = TRUE), -log(.9))
  expect_warning(z <- mauc(y, p, na_rm = TRUE), "one_class")
  expect_true(is.na(z$mauc))
  p[2, 1] <- NA
  expect_warning(mlogLoss(y, p, na_rm = TRUE), "empty")
  expect_warning(mauc(y, p, na_rm = TRUE), "empty")
  p[1, 2] <- -1
  expect_error(mlogLoss(y, p, na_rm = TRUE), "probability")
})

test_that("native validation rejects malformed inputs even without R wrappers", {
  scan <- function(y = 0:1, x = 0:1, id = NULL, ng = 1L, kind = "score")
    input_rows_(y, x, NULL, id, ng, kind, FALSE)
  expect_error(scan(x = 1), "aligned")
  expect_error(scan(x = matrix(0:1)), "aligned")
  expect_error(scan(y = c("a", "b")), "numeric")
  expect_error(scan(ng = 0L), "dimensions")
  expect_error(scan(id = 1L), "dimensions")
  expect_error(scan(id = 1:2), "group index")
  expect_error(scan(kind = "other"), "scale")
  expect_error(scan(y = c(0, -Inf)), "finite")
})

test_that("declared vocabularies and group keys are checked before splitting", {
  f <- factor(c("a", "b"), levels = c("b", "a"))
  expect_equal(auc(f, 1:2, event = f[2]), 1)
  expect_error(auc(factor(f, levels = c("a", "b", "c")), 1:2), "binary")
  expect_error(mse(f, 1:2), "numeric")
  expect_error(.threshold_sweep(f, 1:2, .5, group = data.frame(id = I(list(1, 2)))), "atomic")
  expect_error(.threshold_sweep(f, 1:2, .5, group = data.frame(id = c(Inf, 1))), "Nonfinite")
  # Each group has a singleton label but the event comes from the whole input.
  z <- .threshold_sweep(f, c(.8, .1), .5, group = data.frame(id = 1:2))
  expect_equal(z$thresholds$tp, c(1, 0))
  expect_equal(z$thresholds$tn, c(0, 1))
  for (metric in list(mse, rmse, mae, msle, rmsle, logLoss)) {
    expect_warning(value <- metric(c(0, NA), c(NA, 1), na_rm = TRUE), "empty")
    expect_identical(value, NA_real_)
  }
})

test_that("weighted ranking matches an independent pair count after omission", {
  set.seed(505)
  for (trial in 1:20) {
    y <- c(0L, 1L, sample(c(0L, 1L, NA_integer_), 14L, replace = TRUE))
    x <- c(0, 1, sample(c(-2:2, NA), 14L, replace = TRUE))
    w <- c(1, 2, sample(c(0:4, NA), 14L, replace = TRUE))
    pos <- which(y == 1 & !is.na(x) & w > 0)
    neg <- which(y == 0 & !is.na(x) & w > 0)
    pairs <- outer(w[pos], w[neg])
    win <- outer(x[pos], x[neg], ">") + outer(x[pos], x[neg], "==") / 2
    want <- sum(win * pairs) / sum(pairs)
    expect_equal(auc(y, x, weights = w, na_rm = TRUE), want)
    expect_equal(auc(y, x, weights = w, na_rm = TRUE, direction = "lower"), 1 - want)
  }
})

test_that("probability rows allow single-precision rounding and nothing coarser", {
  single <- function(x) {
    x[] <- readBin(writeBin(as.vector(x), raw(), size = 4L), "numeric", length(x), size = 4L)
    x
  }
  y <- c("a", "b", "c")
  p <- cbind(a = c(.7, .2, .1), b = c(.2, .7, 1/3), c = c(.1, .1, 17/30))
  q <- single(p)
  expect_gt(max(abs(rowSums(q) - 1)), 1e-9)
  expect_equal(mlogLoss(y, q), -mean(log(c(.7, .7, 17/30))), tolerance = 1e-7)
  expect_equal(mlogLoss(y, as.data.frame(q)), mlogLoss(y, q))
  expect_equal(modelMetrics(y, q, "mlogLoss", type = "probability")$summary$mlogLoss, mlogLoss(y, q))
  shift <- function(by) replace(p, 1, .7 + by)
  for (by in c(-9e-7, 9e-7)) expect_equal(mlogLoss(y, shift(by)), mlogLoss(y, p), tolerance = 1e-6)
  for (by in c(-2e-6, 2e-6, 1e-4)) expect_error(mlogLoss(y, shift(by)), "sum to one within 1e-6")
})

test_that("text labels need an event when their order depends on the locale", {
  x <- c(.1, .9)
  # Results that were already the same everywhere keep the default.
  for (y in list(c("no", "yes"), c("No", "Yes"), c("Case", "control"), c("0", "1"),
                 c("<=50K", ">50K")))
    expect_equal(auc(y, x), 1)
  for (y in list(c("Good", "bad"), c("bad", "Good"), c("a", "A"), c("Yes", "no"))) {
    expect_error(auc(y, x), "Supply event.*locale")
    expect_error(brier(y, x), "Supply event.*locale")
    expect_error(confusionMatrix(y, x), "Supply event.*locale")
    expect_error(modelMetrics(y, x, "auc"), "Supply event.*locale")
    expect_equal(auc(y, x, event = y[2]), 1)
    expect_equal(auc(y, x, event = y[1]), 0)
    # Factor levels state the order, and direct labels have no event.
    expect_equal(auc(factor(y, levels = y), x), 1)
    expect_equal(ce(y, rev(y)), 1)
  }
  expect_error(auc(c("Good", NA, "bad"), c(.1, .5, .9), na_rm = TRUE), "Supply event")
})

test_that("the default text event is the same in every locale", {
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old))
  outcome <- function(y) tryCatch(auc(y, c(.1, .9)), error = function(e) "event needed")
  labels <- list(c("no", "yes"), c("Good", "bad"), c("a", "A"), c("Case", "control"))
  for (locale in c("C", "en_US.UTF-8")) {
    if (suppressWarnings(Sys.setlocale("LC_COLLATE", locale)) == "") next
    expect_identical(lapply(labels, outcome), list(1, "event needed", "event needed", 1))
  }
})

# One number per row, in the forms that predict() and other packages return.
test_that("matrices, time series and labelled numbers count as vectors", {
  y <- c(0, 0, 1, 1, 0, 1)
  p <- c(.1, .6, .35, .8, .2, .9)
  w <- c(1, 2, 1, 3, 1, 1)
  forms <- list(ts = function(x) ts(x, start = 2000, frequency = 12),
                column = function(x) matrix(x, dimnames = list(NULL, "s0")),
                row = function(x) matrix(x, 1), block = function(x) matrix(x, 3), array = function(x) array(x, 6),
                AsIs = I, labelled = function(x) structure(x, label = "risk", class = c("labelled", "numeric")))
  metrics <- list(auc, gini, somers_d, brier, logLoss, mse, mae, rmse, msle, rmsle, confusionMatrix, ppv,
                  precision, npv, sensitivity, recall, tpr, specificity, tnr, fnr, fpr, fScore, f1Score, kappa,
                  accuracy, balancedAccuracy, diagnosticOdds, jaccard, lrMinus, lrPlus, youdenJ,
                  function(...) mcc(..., cutoff = .5), function(...) ce(..., type = "probability"),
                  ranking_curves, gains_table, calibration_table)
  for (f in metrics) for (form in forms) {
    want <- f(y, p, weights = w)
    expect_identical(f(form(y), p, weights = w), want)
    expect_identical(f(y, form(p), weights = w), want)
    expect_identical(f(y, p, weights = form(w)), want)
  }
  for (form in forms) expect_identical(ce(form(y), form(c(0, 1, 1, 1, 0, 1))), 1 / 6)
  expect_identical(auc(matrix(c("no", "yes")), c(.1, .9)), 1)

  # A report reads one column as scores, and several as classes.
  for (form in forms[c("ts", "column", "array", "AsIs", "labelled")])
    for (f in list(modelMetrics, binaryMetrics)) {
      report <- function(y, p, w)
        f(y, p, c("auc", "brier"), type = "probability", thresholds = c(.3, .5), weights = w)
      expect_identical(report(form(y), form(p), form(w)), report(y, p, w))
    }
  expect_error(binaryMetrics(y, matrix(p, 3)), "one score vector")
  expect_error(auc(y, cbind(1 - p, p)), "mauc")
  for (f in list(rmse, f1Score, logLoss)) expect_error(f(y, cbind(1 - p, p)), "same length")
  q <- unname(cbind(1 - p, p))
  for (form in forms) {
    expect_identical(mlogLoss(form(y + 1), q, classes = 1:2), mlogLoss(y + 1, q, classes = 1:2))
    expect_identical(mauc(form(y + 1), q, classes = 1:2), mauc(y + 1, q, classes = 1:2))
  }

  # TRUE and FALSE are 1 and 0. Dates, times and integer64 store something else.
  for (f in list(mse, mae, rmse, msle, rmsle)) {
    expect_identical(f(y == 1, p), f(y, p))
    expect_identical(f(y, p > .5), f(y, as.numeric(p > .5)))
  }
  for (x in list(as.Date(p), as.POSIXct(p, tz = "UTC"), as.difftime(p, units = "secs"),
                 structure(p, class = "integer64"), factor(p), as.character(p), as.list(p), p + 0i)) {
    expect_error(rmse(y, x), "numeric vector")
    expect_error(rmse(x, y), "numeric vector")
    expect_error(auc(y, x), "numeric vector")
  }
})

test_that("fitted models can have a time series or a labelled outcome", {
  set.seed(28)
  d <- data.frame(x = rnorm(60))
  d$u <- cumsum(rnorm(60)) + 20
  d$b <- as.integer(d$x + rnorm(60) > 0)
  forms <- list(ts, matrix, I, function(x) structure(x, label = "u", class = c("labelled", "numeric")))
  for (form in forms) {
    e <- d
    e$u <- form(d$u)
    e$b <- form(d$b)
    expect_equal(rmse(lm(u ~ x, e)), rmse(lm(u ~ x, d)), tolerance = 1e-12)
    expect_equal(auc(glm(b ~ x, binomial, e)), auc(glm(b ~ x, binomial, d)), tolerance = 1e-12)
  }
  skip_if_not_installed("rpart")
  e <- d
  e$u <- ts(d$u)
  expect_equal(mae(rpart::rpart(u ~ x, e)), mae(rpart::rpart(u ~ x, d)), tolerance = 1e-12)
  skip_if_not_installed("randomForest")
  fit <- function(data) { set.seed(1); randomForest::randomForest(u ~ x, data, ntree = 50) }
  expect_equal(mae(fit(e)), mae(fit(d)), tolerance = 1e-12)
})
