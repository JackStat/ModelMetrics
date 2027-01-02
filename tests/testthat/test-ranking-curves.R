test_that("the two precision-recall conventions differ on the three-row fixture", {
  z <- ranking_curves(c(1, 0, 1), c(.9, .5, .1))
  expect_equal(z$points, data.frame(
    threshold = c(Inf, .9, .5, .1), tp = c(0, 1, 1, 2), fp = c(0, 0, 1, 1),
    fpr = c(0, 0, 1, 1), tpr = c(0, .5, .5, 1), recall = c(0, .5, .5, 1),
    precision = c(1, 1, .5, 2/3)))
  expect_equal(z$average_precision, 5/6)
  expect_equal(z$pr_auc_trapezoid, 19/24)
  expect_equal(z$auc, .5)
  expect_identical(z$pauc, z$auc)
  expect_equal(c(z$ks, z$ks_signed, z$ks_threshold), c(.5, .5, .9))
})

test_that("ROC integration clips slopes and preserves vertical segments at boundaries", {
  y <- c(0, 0, 1, 1)
  x <- c(.1, .7, .6, .9)
  z <- ranking_curves(y, x, fpr_range = c(.25, .75))
  expect_equal(z$points$fpr, c(0, 0, .5, .5, 1))
  expect_equal(z$points$tpr, c(0, .5, .5, 1, 1))
  expect_identical(z$auc, .75)
  expect_identical(z$pauc, .375)
  expect_equal(z$ks_threshold, .9)
  expect_equal(ranking_curves(y, x, fpr_range = c(.25, .5))$pauc, .125)
  expect_equal(ranking_curves(y, x, fpr_range = c(.5, .75))$pauc, .25)
  # A single tied group traces the diagonal, whose area is (b^2 - a^2)/2.
  z <- ranking_curves(y, rep(.35, 4), fpr_range = c(.2, .6))
  expect_equal(z$pauc, .16)
  expect_equal(z$points$threshold, c(Inf, .35))
  expect_equal(c(z$auc, z$ks, z$average_precision, z$pr_auc_trapezoid), c(.5, 0, .5, .75))
  expect_identical(z$ks_threshold, Inf)
})

test_that("KS retains the first maximizing threshold, its sign and the score scale", {
  inverse <- ranking_curves(0:1, 1:0)
  expect_equal(c(inverse$auc, inverse$ks, inverse$ks_signed, inverse$ks_threshold),
               c(0, 1, -1, 1))
  better <- ranking_curves(0:1, 1:0, direction = "lower")
  expect_equal(better$points$threshold, c(-Inf, 0, 1))
  expect_equal(c(better$auc, better$ks, better$ks_signed, better$ks_threshold), c(1, 1, 1, 0))
  thirds <- ranking_curves(rep(1:0, 3), 6:1)
  expect_equal(thirds$ks, 1/3)
  expect_identical(thirds$ks_threshold, 6)
  for (w in list(c(.1, .3), c(.12345, .67891), c(1e-300, 1e300))) {
    same <- ranking_curves(0:1, c(-0, +0), weights = w)
    expect_identical(same$ks, 0)
    expect_identical(same$ks_threshold, Inf)
    expect_equal(nrow(same$points), 2L)
  }
  adjacent <- ranking_curves(0:1, c(.5, .5 + .Machine$double.eps / 2))
  expect_identical(adjacent$auc, 1)
  expect_equal(nrow(adjacent$points), 3L)
})

test_that("weighted points reproduce literal cases and the same inclusive cutoff sweep", {
  y <- c(0, 1, 0, 1, 0, 1)
  x <- c(-1, 0, 0, 0, .5, 1)
  w <- c(2, 1, 3, 5, 0, 1)
  index <- rep(seq_along(y), w)
  for (direction in c("higher", "lower")) {
    z <- ranking_curves(y, x, weights = w, direction = direction)
    literal <- ranking_curves(y[index], x[index], direction = direction)
    expect_equal(z$points, literal$points)
    expect_equal(z$auc, auc_pairs(y, x * if (direction == "higher") 1 else -1, w))
    expect_equal(z$auc, auc(y, x, weights = w, direction = direction))
    expect_equal(z$points$precision[4], 7/12)
    expect_false(.5 %in% z$points$threshold)
    expect_equal(z, ranking_curves(rev(y), rev(x), weights = rev(w), direction = direction))
    sweep <- .threshold_sweep(y, x, z$points$threshold[-1], w, direction = direction,
                              inclusive = TRUE, keep_blocks = TRUE)
    expect_identical(sweep$groups$score_sorts, 1L)
    expect_equal(z$points$tp[-1], sweep$thresholds$tp)
    expect_equal(z$points$fp[-1], sweep$thresholds$fp)
    reuse <- .curve_summary(sweep$blocks[[1]], direction, c(0, 1))
    expect_equal(reuse, z[names(reuse)])
  }
})

test_that("joint omission, event selection and degenerate cases have explicit results", {
  z <- ranking_curves(factor(c("yes", "no", "no", "yes")), c(1, 0, NA, .8),
                      weights = c(2, 3, 1, NA), event = "yes", na_rm = TRUE)
  expect_equal(c(z$auc, z$n_input, z$n_retained, z$weight_sum), c(1, 4, 2, 5))
  expect_true(is.na(z$reason))
  expect_warning(single <- ranking_curves(c(1, 0, 1), c(.2, .1, .9),
                                         weights = c(0, 1, 0)), "one_class")
  expect_warning(zero <- ranking_curves(0:1, 0:1, weights = c(0, 0)), "zero_weight")
  expect_warning(empty <- ranking_curves(NA_real_, 1, na_rm = TRUE), "empty")
  expect_equal(c(single$reason, zero$reason, empty$reason), c("one_class", "zero_weight", "empty"))
  for (d in list(single, zero, empty)) {
    expect_equal(d$points, z$points[0, ])
    expect_true(all(is.na(unlist(d[2:8]))))
  }
})

test_that("bad intervals, invalid scores and malformed blocks cannot enter the sweep", {
  for (limits in list(NULL, 0, 0:2, c(0, NA), c(-1, .4), c(.1, 1.1), c(.3, .3),
                      c(.6, .5), c("0", "1"), matrix(0:1)))
    expect_error(ranking_curves(0:1, 0:1, fpr_range = limits), "fpr_range")
  expect_error(ranking_curves(0:1, 0:1, direction = "auto"), "direction")
  expect_error(ranking_curves(0:1, 0:1, c(0, .5)), "unused")
  expect_error(ranking_curves(0:1, c(NA, 1)), "Missing")
  expect_error(ranking_curves(0:1, c(1, Inf), weights = c(1, 0)), "finite")
  expect_error(ranking_curves(0:1, 0:1, weights = c(1, -1)), "nonnegative")
  expect_error(ranking_curves(c(0, .2), 0:1), "binary")
  expect_error(curve_points_(matrix(0, 1, 2), 0, 1), "dimensions")
  expect_error(curve_points_(matrix(c(1, 0, 0), 1), 0, 1), "block mass")
  expect_error(curve_points_(matrix(c(1, 1, 0), 1), 0, 1), "class totals")
  expect_error(curve_points_(matrix(c(1, 1, 1), 1), .8, .1), "interval")
})

test_that("very large and very small weights preserve the same curve", {
  y <- c(0, 1, 0, 1, 0)
  x <- c(-1e308, .5, .5, 1e308, .75)
  w <- c(1, 3, 2, 4, 2)
  z <- ranking_curves(y, x, weights = w, fpr_range = c(.2, .8))
  for (scale in c(1e-300, 1e300)) {
    other <- ranking_curves(y, x, weights = w * scale, fpr_range = c(.2, .8))
    expect_equal(other[2:8], z[2:8], tolerance = 1e-12)
    expect_equal(other$points[4:7], z$points[4:7], tolerance = 1e-12)
    expect_equal(other$auc, auc(y, x, weights = w * scale), tolerance = 1e-12)
  }
})
