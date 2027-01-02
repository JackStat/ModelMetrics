context("Grouped threshold sweep")

test_that("composite keys distinguish adjacent doubles and many columns", {
  key <- data.frame(x = c(.5, .5 + .Machine$double.eps / 2, .5))
  for (i in 1:55) key[[paste0("key", i)]] <- c("a b", "a", "a b")
  z <- .threshold_sweep(c(TRUE, FALSE, FALSE), c(.3, .5, .9), c(.4, .4), group = key)
  expect_equal(z$groups$n_input, c(2L, 1L))
  expect_equal(z$thresholds$fp, c(1, 1, 1, 1))
  expect_equal(z$groups$score_sorts, c(0L, 0L))
})

test_that("exact ties move as a block and comparisons preserve cutoff order", {
  x <- c(-0, 0, .5, .5, .5 + .Machine$double.eps / 2, .9, 1)
  y <- c(0, 1, 0, 1, 1, 0, 1)
  w <- c(0, .4, .75, 2, 1, 1, .25)
  cuts <- c(.5, 0, .5, 2, -1, .9, x[5])
  for (lower in c(FALSE, TRUE)) for (inc in c(FALSE, TRUE)) {
    got <- .threshold_sweep(y, x, cuts, w, inclusive = inc, keep_blocks = TRUE,
                            direction = if (lower) "lower" else "higher")
    expect_equal(got$thresholds$cutoff, cuts)
    expect_equal(as.matrix(got$thresholds[, -(1:2)]),
                 direct_table(y, x, cuts, w, inc, lower), tolerance = 1e-12)
    expect_equal(got$groups$score_sorts, 1L)
    expect_equal(got$blocks[[1]][, "score"], sort(unique(x), decreasing = !lower))
    expect_equal(unname(got$blocks[[1]][got$blocks[[1]][, 1] == .5, ]), c(.5, .75, 2))
  }
  strict <- .threshold_sweep(0:1, c(.5, .9), .5)
  inclusive <- .threshold_sweep(0:1, c(.5, .9), .5, inclusive = TRUE)
  expect_equal(strict$groups$score_sorts, 0L)
  expect_equal(strict$thresholds$specificity, 1)
  expect_equal(inclusive$thresholds$specificity, 0)
  expect_true(is.na(inclusive$thresholds$mcc))
  expect_equal(inclusive$thresholds$kappa, 0)
})

test_that("group and tuning combinations match direct counts and every derived statistic", {
  set.seed(50)
  n <- 240L
  key <- data.frame(fold = sample(1:4, n, TRUE), tune = sample(c("a", "b"), n, TRUE))
  y <- sample(0:1, n, TRUE)
  x <- sample(seq(-1, 1, by = .125), n, TRUE)
  w <- sample(c(0, .125, .75, 1, 3), n, TRUE)
  for (perm in list(seq_len(n), sample.int(n))) for (inc in c(FALSE, TRUE)) {
    for (cuts in list(.5, c(.5, seq(-1, 1, by = .05), .5))) {
      z <- .threshold_sweep(y[perm], x[perm], cuts, w[perm], key[perm, ], inc)
      expect_equal(z$keys, unique(key[perm, ]))
      # Fixed cutoffs place each row by comparison. Only curves sort scores.
      expect_equal(z$groups$score_sorts, rep(0L, 8))
      for (i in seq_len(nrow(z$keys))) {
        take <- key$fold == z$keys$fold[i] & key$tune == z$keys$tune[i]
        want <- direct_table(y[take], x[take], cuts, w[take], inc)
        actual <- z$thresholds[z$thresholds$group_id == i, -(1:2)]
        expect_equal(unname(as.matrix(actual)), unname(want), tolerance = 1e-12)
        expect_equal(z$groups$weight_sum[i], sum(w[take]))
      }
    }
  }
})

test_that("exclusions retain complete keys and distinguish undefined values from zero", {
  key <- data.frame(fold = c("b", "a", "a", "c", NA, "d", "d", "e", "e"))
  z <- .threshold_sweep(c(1, 1, 0, 0, 1, NA, 0, 0, 1), c(NA, 0, 1, 0, 1, 1, NaN, .1, .2),
                        .5, c(1, 0, 0, 2, 3, 1, NA, 1, 1), key, na_rm = TRUE)
  expect_equal(z$missing_keys, 1L)
  expect_equal(z$groups$n_input, c(1, 2, 1, 2, 2))
  expect_equal(z$groups$n_retained, c(0, 2, 1, 0, 2))
  expect_equal(z$groups$weight_sum, c(0, 0, 2, 0, 2))
  expect_equal(z$thresholds$f1[5], 0)
  expect_equal(z$thresholds$specificity[3], 1)
  expect_equal(z$diagnostics$reason[z$diagnostics$metric == "precision"],
               c("empty", "zero_weight", "one_class", "empty", "zero_denominator"))
  expect_equal(nrow(z$diagnostics), sum(is.na(z$thresholds)))
  expect_equal(nrow(.threshold_sweep(0, 0, .5, group = data.frame(x = NA),
                                    na_rm = TRUE)$thresholds), 0L)
  expect_equal(.threshold_sweep(numeric(), numeric(), .5)$groups$n_input, 0)
})

test_that("tiny residual masses survive and scaling weights preserves rates", {
  z <- .threshold_sweep(c(1, 1), c(.9, .1), c(.5, .5), c(1e20, 1))
  expect_equal(z$thresholds$fn, c(1, 1))
  y <- c(0, 0, 0, 1, 1, 1, 1)
  x <- c(.2, .5, .9, .3, .7, .8, .9)
  base <- .threshold_sweep(y, x, .5)$thresholds
  expect_equal(base$diagnostic_odds, 6)
  expect_equal(base$kappa, 5 / 12)
  large <- .threshold_sweep(y, x, .5, rep(1e150, 7))$thresholds
  expect_equal(large[, -(1:6)], base[, -(1:6)])
})

test_that("MCC preserves tiny positive margins and rejects zero margins", {
  for (w in list(c(1, 1e-200), c(1e-200, 1))) {
    correct <- .threshold_sweep(0:1, c(.1, .9), c(.5, 1), w)
    reversed <- .threshold_sweep(0:1, c(.9, .1), .5, w)
    expect_equal(correct$thresholds$mcc, c(1, NA_real_), tolerance = 1e-12)
    expect_equal(reversed$thresholds$mcc, -1, tolerance = 1e-12)
    expect_equal(correct$diagnostics$row[correct$diagnostics$metric == "mcc"], 2L)
  }
  single <- .threshold_sweep(0:1, c(.1, .9), .5, c(1, 0))
  expect_true(is.na(single$thresholds$mcc))
  expect_equal(single$diagnostics$reason[single$diagnostics$metric == "mcc"], "one_class")
})

test_that("invalid inputs fail before counting, even on omitted and zero weight rows", {
  expect_error(.threshold_sweep(1, 1, .5, inclusive = NA), "logical")
  expect_error(.threshold_sweep(1, 1, .5, direction = "auto"), "direction")
  expect_error(.threshold_sweep(1, 1, numeric()), "cutoff")
  expect_error(.threshold_sweep(1, 1, Inf), "cutoff")
  expect_error(.threshold_sweep(0:1, 1, .5), "aligned")
  expect_error(.threshold_sweep(0:1, 0:1, .5, 1), "aligned")
  expect_error(.threshold_sweep(2, NA_real_, .5, 0, na_rm = TRUE), "truth")
  expect_error(.threshold_sweep(NA, Inf, .5, na_rm = TRUE), "finite")
  expect_error(.threshold_sweep(1, NA_real_, .5, -1, na_rm = TRUE), "weights")
  expect_error(.threshold_sweep(1, NA_real_, .5), "score at row 1")
  expect_error(.threshold_sweep(1, 1, .5, group = data.frame(x = 1:2)), "group")
  expect_error(.threshold_sweep(1, 1, .5, group = data.frame(x = NA)), "x at row 1")
  expect_error(.threshold_sweep(0:1, 0:1, .5, rep(1e308, 2)), "overflow")
})

test_that("native counting rejects malformed groups, vectors and nonfinite cutoffs", {
  call_counts <- function(y = 0L, x = .1, rows = 1L, cut = .5) {
    threshold_counts_(y, x, 1, rows, cut, FALSE, FALSE)
  }
  for (rows in list(0L, 2L, 1, NA_integer_, integer(), c(2L, 1L))) expect_error(call_counts(rows = rows), "stretches")
  expect_error(call_counts(y = 2L), "row")
  expect_error(call_counts(x = Inf), "row")
  expect_error(call_counts(x = numeric()), "aligned")
  expect_error(call_counts(cut = NA_real_), "cutoff")
  expect_error(call_counts(cut = numeric()), "dimensions")
})
