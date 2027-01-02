# Large enough for eight workers.
worker_data <- function(n = 200000) {
  set.seed(2401)
  d <- data.frame(p = runif(n), g = sample(c(1:40, rep(41L, 40)), n, TRUE), w = sample(0:3, n, TRUE) / 2)
  d$y <- as.numeric(runif(n) < .1 + .6 * d$p)
  d$y[d$g == 7] <- 0
  d$w[d$g == 8] <- 0
  d$p[sample(n, 50)] <- NA
  d$g[sample(n, 50)] <- NA
  d
}

# R CMD check caps threads at two through this variable. NA unsets it.
with_limit <- function(value, code) {
  name <- "_R_CHECK_LIMIT_CORES_"
  old <- Sys.getenv(name, NA)
  set <- function(x) if (is.na(x)) Sys.unsetenv(name) else do.call(Sys.setenv, stats::setNames(list(x), name))
  on.exit(set(old))
  set(value)
  code
}

test_that("the number of threads never changes a report", {
  # Two threads on CRAN, and more than most computers have elsewhere.
  counts <- if (identical(Sys.getenv("NOT_CRAN"), "true")) c(2, 4, 8) else 2
  d <- worker_data()
  metrics <- c("auc", "brier", "logLoss", "ece", "recall")
  ask <- function(threads, ...) modelMetrics(d$y, d$p, ..., group_by = d["g"], na_rm = TRUE, threads = threads)
  plain <- function(threads) ask(threads, metrics, type = "probability", details = c("calibration", "overall"))
  curves <- function(threads) ask(threads, c("auc", "ks", "pauc"), weights = d$w, direction = "lower",
                                  thresholds = c(.2, .7), details = c("gains", "deciles"))
  p <- matrix(rexp(3 * nrow(d)), ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  label <- factor(colnames(p)[1 + d$g %% 3], levels = colnames(p))
  classes <- function(threads) modelMetrics(label, p / rowSums(p), c("mauc", "mlogLoss"), type = "probability",
    details = "by_class", weights = d$w, group_by = data.frame(h = d$g %/% 20), na_rm = TRUE, threads = threads)
  for (run in list(plain, curves, classes)) {
    one <- run(1)
    for (threads in counts) for (again in 1:3) expect_identical(with_limit(NA, run(threads)), one)
  }
})

test_that("grouped kernels agree with the separate functions on every input type", {
  d <- stats::na.omit(worker_data(3000))
  for (p in list(d$p, as.integer(100 * d$p), d$p > .5)) for (w in list(NULL, d$w, rep(2L, nrow(d)), d$w > 0))
    for (direction in c("higher", "lower")) for (y in list(d$y, as.integer(d$y), d$y == 1)) {
      if (is.logical(w)) w <- as.numeric(w)
      z <- modelMetrics(y, p, c("auc", "gini"), weights = w, group_by = d["g"], direction = direction, threads = 2)
      alone <- vapply(z$summary$g, function(g) {
        i <- d$g == g
        suppressWarnings(auc(y[i], p[i], weights = w[i], direction = direction))
      }, 0)
      expect_equal(z$summary$auc, alone, tolerance = 1e-12)
    }
})

test_that("threads must be a whole number and stay within the check limit", {
  y <- c(0, 1, 0, 1)
  p <- c(.1, .5, .5, .9)
  for (bad in list(0, -1, 1.5, NA, NA_real_, Inf, "2", TRUE, 1:2, numeric(), NULL, factor(1)))
    expect_error(modelMetrics(y, p, "auc", threads = bad), "threads must be a whole number")
  expect_error(modelMetrics(factor(y), cbind(`0` = 1 - p, `1` = p), "mauc", threads = 0), "threads must be")
  expect_identical(modelMetrics(y, p, "auc", threads = 64), modelMetrics(y, p, "auc"))
  expect_identical(with_limit("TRUE", .check_threads(8)), 2L)
  expect_identical(with_limit("TRUE", .check_threads(1)), 1L)
  expect_identical(with_limit("false", .check_threads(8)), 8L)
  expect_identical(with_limit(NA, .check_threads(1e6)), 1024L)
})

test_that("an error in one group reaches R and leaves no thread behind", {
  n <- 100000L
  y <- rep(0:1, n / 2)
  x <- as.numeric(seq_len(n) %% 1000)
  ends <- as.integer(1:10 * (n / 10))
  for (bad in c(1L, n / 2L, n)) {
    broken <- replace(x, bad, NaN)
    for (i in 1:5) {
      expect_error(threshold_counts_(y, broken, NULL, ends, .5, FALSE, TRUE, threads = 2L), "Invalid retained row")
      expect_error(group_metrics_(y, broken, NULL, ends, rep(1, 10), rep(TRUE, 10), FALSE, FALSE, FALSE, 2L),
                   "finite AUC scores")
    }
  }
  expect_identical(group_metrics_(y, x, NULL, ends, rep(1, 10), rep(TRUE, 10), FALSE, FALSE, FALSE, 2L),
                   group_metrics_(y, x, NULL, ends, rep(1, 10), rep(TRUE, 10), FALSE, FALSE, FALSE, 1L))
})

test_that("native grouping rejects malformed calls before it reads them", {
  y <- c(0, 1, 0)
  arrange <- function(columns = list(y), id = c(1L, 2L, 1L), groups = 2L, keep = NULL)
    arrange_rows_(columns, id, groups, keep, 3L, TRUE)
  expect_identical(arrange(), list(columns = list(c(0, 0, 1)), ends = 2:3, rows = c(1L, 3L, 2L)))
  # A dropped row may lack a group, and a group may lose every row.
  expect_identical(arrange(id = c(2L, NA, 2L), groups = 3L, keep = c(TRUE, FALSE, TRUE)),
                   list(columns = list(c(0, 0)), ends = c(0L, 2L, 2L), rows = c(1L, 3L)))
  for (id in list(c(1L, 3L, 1L), c(0L, 1L, 1L), c(1L, NA, 1L))) expect_error(arrange(id = id), "group index")
  for (id in list(1:2, c(1, 2, 1))) expect_error(arrange(id = id), "group dimensions")
  expect_error(arrange(id = NULL), "group dimensions")
  expect_error(arrange(keep = TRUE), "group dimensions")
  expect_error(arrange(list(1:2)), "aligned")
  expect_error(arrange(list(letters[1:3])), "numeric or logical")
  score <- function(w = NULL, total = 3, ranked = TRUE) group_metrics_(y, y, w, 3L, total, ranked, FALSE, TRUE, TRUE, 1L)
  expect_identical(score()$auc, 1)
  for (w in list(1:3, c(1, 1), c(TRUE, TRUE, TRUE))) expect_error(score(w), "Invalid weights")
  expect_error(score(total = c(1, 2)), "group dimensions")
  expect_error(score(ranked = logical()), "group dimensions")
  scores <- cbind(c(.1, .8, .2), c(.9, .2, .8))
  rank <- function(code = c(2L, 1L, 2L), x = scores, columns = 1:2, ends = 3L, rows = NULL)
    class_areas_(code, x, columns, NULL, ends, rows, 1L)
  expect_identical(rank()$auc, matrix(1, 1, 2))
  expect_identical(rank(x = as.data.frame(scores)), rank())
  expect_identical(rank(rows = 3:1)$auc, matrix(1, 1, 2))
  for (bad in list(c(2, 1, 2), c(2L, 1L))) expect_error(rank(bad), "class dimensions|stretches")
  for (bad in list(1:2, c(1, 2, 3))) expect_error(rank(rows = bad), "class dimensions")
  expect_error(rank(x = scores[1:2, ]), "class dimensions")
  expect_error(rank(x = list()), "class dimensions")
  for (bad in list(0:1, 2:3, c(1L, NA))) expect_error(rank(columns = bad), "class column")
  for (bad in list(c(3L, 1L, 2L), c(0L, 1L, 2L))) expect_error(rank(bad), "class row")
  for (bad in list(c(1L, 2L, 4L), c(0L, 1L, 2L))) expect_error(rank(rows = bad), "class row")
})

test_that("whole-number keys are numbered like any other key", {
  slow <- function(x) match(x, unique(x[!is.na(x)]))
  set.seed(2405)
  top <- .Machine$integer.max
  for (x in list(integer(), NA_integer_, 5L, c(3L, 1L, NA, 3L, 2L), c(-top, top, -top), c(top, top - 1L, NA),
                 sample(-50:50, 500, TRUE), sample(top, 500), c(NA, 1000L, 1L)))
    expect_identical(.group_keys(data.frame(x), length(x), TRUE)$id, slow(x))
  z <- .group_keys(data.frame(a = c(2L, 2L, 1L, NA), b = c("x", "y", "x", "x")), 4L, TRUE)
  expect_identical(z$keys$a, c(2L, 2L, 1L))
  expect_identical(first_rows_(c(NA, 1L, 1L, 2L, NA, 1L, 3L)), c(2L, 4L, 7L))
})

test_that("class columns report the same problems in matrices and data frames", {
  p <- matrix(c(.5, .2, .5, .8), 2, dimnames = list(NULL, c("a", "b")))
  y <- c("a", "b")
  large <- function(x) x[rep(1:2, 600), ]
  for (shape in list(identity, as.data.frame)) for (size in list(identity, large)) {
    ask <- function(bad, loss = TRUE) {
      q <- size(p)
      q[nrow(q), 2] <- bad
      label <- rep(y, nrow(q) / 2)
      if (loss) mlogLoss(label, shape(q), na_rm = TRUE) else mauc(label, shape(q), na_rm = TRUE)
    }
    for (bad in c(Inf, -Inf)) for (loss in c(TRUE, FALSE)) expect_error(ask(bad, loss), "must be finite")
    expect_error(ask(1.5), "\\[0,1\\]")
    expect_error(ask(-.1), "\\[0,1\\]")
    expect_error(ask(.8 + 2e-6), "sum to one")
    expect_silent(ask(.8 + 5e-7))
    kept <- size(p)[-nrow(size(p)), , drop = FALSE]
    label <- rep(y, nrow(size(p)) / 2)[-nrow(size(p))]
    expect_identical(ask(NA), suppressWarnings(mlogLoss(label, kept, classes = c("a", "b"))))
  }
})

test_that("gaps and extremes in a group look the same as in separate calls", {
  # A missing value stays NA. NaN would show that a kernel divided by zero.
  p <- cbind(a = c(.1, .2, .3), b = c(.9, .8, .7))
  for (w in list(NULL, c(1, 2, 3))) {
    z <- modelMetrics(c("a", "a", "b"), p, "mauc", group_by = data.frame(g = c(1, 1, 2)),
                      weights = w, details = "by_class")
    expect_identical(z$details$by_class$auc, rep(NA_real_, 4))
    expect_identical(z$summary$mauc, rep(NA_real_, 2))
  }
  # Equal scores leave no gap, so the curve starts and ends at its first point.
  for (direction in c("higher", "lower"))
    expect_identical(modelMetrics(0:1, c(.5, .5), "ks_threshold", direction = direction)$summary$ks_threshold,
                     if (direction == "lower") -Inf else Inf)
  # Each class has its own scale, so neither may overflow or vanish.
  for (size in list(c(1e300, 1), c(1, 1e300), c(1e-300, 1e300))) {
    w <- c(1, 1, 2, 3) * size[c(1, 2, 1, 2)]
    expect_equal(modelMetrics(c(0, 1, 0, 1), 1:4 / 10, "auc", weights = w)$summary$auc, 10 / 12, tolerance = 1e-14)
  }
})

test_that("an impossible probability is an error even beside a missing one", {
  for (bad in c(1.5, -.5)) {
    p <- cbind(a = c(bad, .4), b = c(NA, .6))
    expect_error(mlogLoss(c("a", "b"), p, na_rm = TRUE), "\\[0,1\\]")
  }
})
