test_that("pair, rank and ROC references distinguish exact ties and adjacent scores", {
  tiny <- .Machine$double.xmin * .Machine$double.eps
  stopifnot(tiny > 0)
  check <- function(y, x, expected) {
    results <- c(auc_pairs(y, x), auc_ranks(y, x), auc_blocks(y, x), auc(y, x))
    expect_true(all(abs(results - expected) <= 1e-12))
    expect_equal(auc(y, -x), 1 - expected, tolerance = 1e-12)
    expect_equal(auc(y, x, direction = "lower"), 1 - expected, tolerance = 1e-12)
  }
  check(c(0, 1, 0, 0, 1), c(.05, .15, .15, .30, .50), .75)
  check(c(0, 0, 1, 1), rep(.35, 4), .5)
  check(0:1, c(1, 0), 0)
  check(0:1, c(.5, .5 + .Machine$double.eps / 2), 1)
  check(0:1, c(-0, 0), .5)
  check(0:1, c(0, tiny), 1)
  check(0:1, c(-tiny, 0), 1)
  check(0:1, c(-.Machine$double.xmax, .Machine$double.xmax), 1)
})

test_that("ROC steps include every row in a tie and omit zero mass", {
  y <- c(0, 1, 0, 1, 0, 1)
  x <- c(0, .5, .5, -0, 1, .5 + .Machine$double.eps / 2)
  w <- c(1, 2, 4, 3, 0, 1)
  b <- ranking_blocks(y, x, w)
  expect_identical(b$score, c(x[6], .5, 0))
  expect_identical(b$rows, c(1L, 3L, 5L))
  expect_identical(b$tp, c(1, 3, 6))
  expect_identical(b$fp, c(0, 4, 5))
  copies <- rep(seq_along(w), w)
  expected <- auc_ranks(y[copies], x[copies])
  for (i in list(seq_along(x), rev(seq_along(x)), c(4, 2, 6, 5, 3, 1))) {
    for (mass in list(w, w * .125, w * 1e200, w * 1e-200)) {
      answers <- c(auc_pairs(y[i], x[i], mass[i]), auc_blocks(y[i], x[i], mass[i]),
                   auc(y[i], x[i], weights = mass[i]))
      expect_true(all(abs(answers - expected) <= 1e-12))
    }
  }
})

test_that("missing class mass is undefined and invalid reference inputs fail", {
  for (y in list(numeric(), c(0, 0), c(1, 1))) {
    x <- seq_along(y)
    expect_identical(auc_pairs(y, x), NA_real_)
    expect_identical(auc_ranks(y, x), NA_real_)
    expect_identical(auc_blocks(y, x), NA_real_)
    expect_warning(value <- auc(y, x), if (length(y)) "one_class" else "empty")
    expect_identical(value, NA_real_)
  }
  for (w in list(c(0, 0), c(1, 0), c(0, 1))) {
    expect_identical(auc_pairs(0:1, 0:1, w), NA_real_)
    expect_identical(auc_blocks(0:1, 0:1, w), NA_real_)
    expect_warning(value <- auc(0:1, 0:1, weights = w), if (sum(w)) "one_class" else "zero_weight")
    expect_identical(value, NA_real_)
  }
  expect_error(auc_pairs(rep(0:1, 1001), seq_len(2002)), "one million")
  expect_error(auc_blocks(0:1, c(0, Inf)))
  expect_error(auc_pairs(c(0, 2), 0:1))
  expect_error(auc_ranks(0:1, .5))
  expect_error(auc_pairs(0:1, 0:1, c(1, -1)))
})
