test_that("macro and prevalence means combine the same named areas", {
  y <- c("a", "a", "b", "c")
  p <- cbind(c = 3:0, b = 1, a = 3:0)
  z <- mauc(y, p)
  expect_identical(z, list(mauc = .5, auc = c(a = 1, b = .5, c = 0)))
  expect_identical(z$mauc, mean(z$auc))
  pop <- mauc(y, as.data.frame(p), average = "prevalence")
  expect_identical(pop$auc, z$auc)
  expect_identical(pop$mauc, .625)
  expect_identical(mauc(y, p, weights = rep(.2, 4), average = "prevalence"), pop)
  # Retained masses 4, 2, 4. Within-class ranking is unchanged.
  w <- c(1, 3, 2, 4)
  for (scale in c(1, 1e-300, 1e300, .Machine$double.xmin * .Machine$double.eps)) {
    weighted <- mauc(y, p, weights = w * scale, average = "prevalence")
    expect_equal(weighted, list(mauc = .5, auc = z$auc))
  }
})

test_that("weighted tied pairs match binary calls and row replication", {
  y <- factor(c("C", "A", "B", "B", "C", "A"), levels = c("B", "C", "A"))
  p <- cbind(C = c(3, 3, 1, 2, 1, 4), A = c(1, 2, 2, 1, 2, 0), B = c(3, 2, 4, 3, 1, 3))
  w <- c(1, 3, 2, 0, 5, 2)
  before <- serialize(list(y, p, w), NULL)
  ref <- vapply(levels(y), function(k) auc(y == k, p[, k], weights = w), 0)
  mass <- vapply(levels(y), function(k) sum(w[y == k]), 0)
  ix <- c(2, 1, 6, 3, 5, 4)
  freq <- rep(seq_along(w), w)
  for (avg in c("macro", "prevalence")) {
    z <- mauc(y, p, weights = w, average = avg)
    expect_equal(z$auc, ref)
    expect_equal(z$mauc, if (avg == "macro") mean(ref) else sum(ref * mass) / sum(w))
    expect_equal(mauc(y[freq], p[freq, ], average = avg), z)
    expect_equal(mauc(y[ix], as.data.frame(p[ix, 3:1]), weights = w[ix] / 8, average = avg), z)
    expect_equal(mauc(y, unname(p[, levels(y)]), classes = levels(y),
                      weights = w, average = avg), z)
  }
  expect_identical(serialize(list(y, p, w), NULL), before)
})

test_that("all classes share one complete-case mask and class vocabulary", {
  y <- c("a", "b", "c", "c", NA, "a", "b")
  p <- cbind(b = c(1, 2, 3, NA, 5, 6, 7), c = 1:7, a = 7:1)
  w <- c(1, 2, 4, 3, 1, NA, 0)
  expect_error(mauc(y, p, weights = w), "Missing")
  expect_equal(mauc(y, p, weights = w, na_rm = TRUE, average = "prevalence"),
               mauc(y[1:3], p[1:3, ], weights = w[1:3], average = "prevalence"))
  w[3] <- 0
  for (avg in c("macro", "prevalence")) {
    expect_warning(z <- mauc(y, p, weights = w, na_rm = TRUE, average = avg), "one_class in c")
    expect_identical(z, list(mauc = NA_real_, auc = c(a = 1, b = 1, c = NA_real_)))
  }
  w[2] <- 0
  expect_warning(one <- mauc(y, p, weights = w, na_rm = TRUE), "one_class in a, b, c")
  expect_true(all(is.na(unlist(one))))
  expect_warning(zero <- mauc(y, p, weights = rep(0, 7), na_rm = TRUE), "zero_weight")
  expect_identical(zero$auc, c(a = NA_real_, b = NA_real_, c = NA_real_))
  expect_warning(empty <- mauc(y[0], p[0, ], classes = letters[1:3]), "empty")
  expect_identical(empty, zero)
})

test_that("multiclass weighting options are explicit and validated before scoring", {
  p <- cbind(a = 2:1, b = 1:2)
  y <- c("a", "b")
  for (bad in list("micro", "p", NA, NULL, c("macro", "prevalence")))
    expect_error(mauc(y, p, average = bad), "average")
  expect_error(mauc(y, p, "prevalence"), "unused")
  expect_error(mauc(y, p, weights = 1), "length")
  expect_error(mauc(y, p, weights = c(TRUE, FALSE)), "numeric vector")
  expect_error(mauc(y, p, weights = c(NA, 1)), "Missing weights")
  expect_error(mauc(y, p, weights = c(1, -1)), "nonnegative")
  expect_error(mauc(y, p, weights = c(Inf, 0)), "finite")
  expect_error(mauc(c("a", "x"), p, classes = y, weights = c(1, 0)), "Unknown")
})
