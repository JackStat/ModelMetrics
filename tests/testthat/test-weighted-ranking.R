test_that("Gini and Somers' D give ties no net advantage", {
  for (events in combn(4, 2, simplify = FALSE)) {
    y <- as.integer(1:4 %in% events)
    x <- rep(.35, 4)
    for (w in list(NULL, c(.1, .2, .3, .7))) {
      expect_identical(auc(y, x, weights = w), .5)
      expect_identical(gini(y, x, weights = w), 0)
      expect_identical(somers_d(y, x, weights = w), 0)
    }
  }
  expect_identical(gini(c(0, 1, 0, 0, 1), c(.05, .15, .15, .3, .5)), .5)
  expect_identical(somers_d(0:1, c(.5, .5 + .Machine$double.eps / 2),
                            weights = 1:2), 1)
})

test_that("case weights agree with pair credit, literal replication and score orientation", {
  y <- c(0L, 1L, 0L, 1L, 0L, 1L)
  x <- c(.1, .5, .9, .5, .5, .2)
  w <- c(2L, 3L, 1L, 7L, 4L, 0L)
  copies <- rep(seq_along(y), w)
  ref <- auc_pairs(y, x, w)
  expect_equal(auc_ranks(y[copies], x[copies]), ref)
  for (i in list(1:6, 6:1, order(x), order(-x))) {
    a <- auc(y[i], x[i], weights = w[i])
    expect_equal(a, ref, tolerance = 1e-14)
    for (f in list(gini, somers_d)) {
      expect_identical(f(y[i], x[i], weights = w[i]), 2 * a - 1)
      expect_equal(f(y[i], x[i], weights = w[i] * .17), 2 * ref - 1)
      expect_equal(f(y[i], x[i], weights = w[i], direction = "lower"), 1 - 2 * ref)
      expect_equal(f(y[i], x[i], weights = w[i], event = 0), 1 - 2 * ref)
      expect_equal(f(y, x, weights = w), f(y[copies], x[copies]))
    }
  }
  expect_equal(auc(c(FALSE, TRUE, FALSE), 1:3, weights = c(2, 3, 1)), 2/3)
  expect_equal(somers_d(c("N", "Y", "N"), 1:3, event = "Y",
                        weights = c(2, 3, 1), sorted = TRUE), 1/3)
})

test_that("weighted pair credit is stable across extreme scales", {
  y <- c(0, 1, 0)
  tiny <- .Machine$double.xmin * .Machine$double.eps
  for (w in list(c(2, 3, 1) * 1e300, c(2, 3, 1) * 1e-300,
                 c(2 * tiny, 1e300, tiny), c(2e300, tiny, 1e300))) {
    expect_equal(auc(y, 1:3, weights = w), 2/3, tolerance = 1e-14)
    expect_equal(gini(y, 1:3, weights = w), 1/3, tolerance = 1e-14)
  }
  # A long sequence of increments smaller than one ulp of the first weight.
  n <- 50000L
  w <- c(1, rep(1e-16, n), 2, 1)
  y <- c(rep(0, n + 1L), 1, 0)
  x <- c(rep(0, n + 1L), 1, 2)
  expected <- (1 + n * 1e-16) / (2 + n * 1e-16)
  expect_equal(auc(y, x, weights = w), expected, tolerance = 1e-15)
  expect_equal(auc(rev(y), rev(x), weights = rev(w)), expected, tolerance = 1e-15)
})

test_that("binary ranking shares undefined, missing and invalid input rules", {
  for (f in list(gini, somers_d)) {
    expect_warning(a <- f(c(1, 0, 1), c(.2, .1, .9), weights = c(0, 1, 0)), "one_class")
    expect_identical(a, NA_real_)
    expect_warning(a <- f(0:1, 0:1, weights = c(0, 0)), "zero_weight")
    expect_identical(a, NA_real_)
    expect_warning(a <- f(integer(), numeric()), "empty inputs")
    expect_identical(a, NA_real_)
    expect_error(f(c(.1, .5, .9), 1:3), "binary")
    expect_error(f(c(.1, .5, .9), 1:3, event = .5), "binary")
    expect_error(f(0:1, 0:1, weights = c(-1, 1)), "nonnegative")
    expect_error(f(0:1, 0:1, weights = c(1, NA)), "Missing")
    expect_error(f(0:1, 0:1, direction = "auto"), "direction")
    expect_error(f(c(0, 1, 0), c(2, 1, 3), sorted = TRUE), "monotone")
    expect_error(f(0:1, 0:1, unused = 1), "unused")
    expect_identical(f(c(0, 1, 1), c(1, NA, 2), weights = 1:3, na_rm = TRUE), 1)
  }
  native <- getFromNamespace("weighted_auc_", "ModelMetrics")
  expect_error(native(0:1, 0:1, 1), "aligned")
  expect_error(native(0:1, c(1, Inf), 1:2), "Invalid")
  expect_error(native(0:1, 0:1, c(1, -1)), "Invalid")
  expect_identical(native(0:1, 0:1, c(0, 1)), NA_real_)
})
