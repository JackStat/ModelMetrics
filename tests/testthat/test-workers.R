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
  skip_on_cran()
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
    for (threads in c(2, 4, 8)) for (again in 1:3) expect_identical(with_limit(NA, run(threads)), one)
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
