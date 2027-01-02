test_that("named_classes selects the displayed label in either input format", {
  y <- c("a", "b", "c")
  p <- cbind(b = c(.1, .7, .1), a = c(.8, .2, .2), c = c(.1, .1, .7))
  # Both pinned 1.x builds selected the diagonal (.1, .2, .7) and gave
  # AUCs .25, .25, 1. With labels each positive beats both negatives.
  expect_equal(-mean(log(diag(p))), 1.4228993164556258)
  positional <- vapply(1:3, function(i) {
    mean((p[i, i] > p[-i, i]) + .5 * (p[i, i] == p[-i, i]))
  }, numeric(1))
  expect_equal(positional, c(.25, .25, 1))
  expect_equal(mean(positional), .5)
  loss <- -log(.8 * .7 * .7) / 3
  for (x in list(p, as.data.frame(p), p[, 3:1], as.data.frame(p[, 3:1]))) {
    before <- serialize(x, NULL)
    expect_equal(mlogLoss(y, x), loss, tolerance = 1e-14)
    expect_equal(mauc(y, x), list(mauc = 1, auc = c(a = 1, b = 1, c = 1)))
    expect_identical(serialize(x, NULL), before)
  }
})

test_that("class order is independent of physical columns and factor codes", {
  # Positive rows beat one, zero and two other rows for -5, 2 and 10.
  y <- c(-5, 2, 10)
  p <- cbind("10" = c(.1, .2, .6), "-5" = c(.6, .7, .2), "2" = c(.3, .1, .2))
  loss <- -mean(log(c(.6, .1, .6)))
  f <- factor(y, levels = c(2, 10, -5))
  for (x in list(p, as.data.frame(p))) {
    expect_equal(mauc(y, x), list(mauc = .5, auc = c("-5" = .5, "2" = 0, "10" = 1)))
    expect_equal(mauc(f, x)$auc, c("2" = 0, "10" = 1, "-5" = .5))
    expect_equal(mauc(f, x, classes = y)$auc, c("-5" = .5, "2" = 0, "10" = 1))
    expect_equal(mlogLoss(y, x), loss)
    expect_equal(mlogLoss(f, x, classes = rev(y)), loss)
    expect_equal(mauc(y, unname(x), classes = c(10, -5, 2))$auc, c("10" = 1, "-5" = .5, "2" = 0))
    expect_equal(mlogLoss(y, unname(x), classes = colnames(p)), loss)
  }
})

test_that("an absent class keeps its place and does not invalidate log loss", {
  p <- cbind(b = c(.1, .7), a = c(.8, .2), c = c(.1, .1))
  y <- factor(c("a", "b"), levels = c("a", "c", "b"))
  for (x in list(p, as.data.frame(p))) {
    expect_warning(ans <- mauc(y, x), "one_class.*c")
    expect_identical(ans, list(mauc = NA_real_, auc = c(a = 1, c = NA_real_, b = 1)))
    expect_warning(explicit <- mauc(as.character(y), x, classes = levels(y)), "one_class")
    expect_identical(explicit, ans)
    expect_equal(mlogLoss(y, x), -mean(log(c(.8, .7))))
    expect_equal(mlogLoss(as.character(y), x, classes = levels(y)), mlogLoss(y, x))
  }
  # Omit the whole row even when a different class has the missing entry.
  q <- rbind(p, c(NA, .2, .7))
  expect_warning(omitted <- mauc(letters[1:3], q, na_rm = TRUE), "one_class")
  expect_identical(omitted$auc, c(a = 1, b = 1, c = NA_real_))
  expect_equal(mlogLoss(letters[1:3], q, na_rm = TRUE), mlogLoss(y, p))
})

test_that("partial and ambiguous vocabularies fail before scoring", {
  y <- factor(c("a", "b"), levels = letters[1:3])
  p <- cbind(a = c(.9, .1), b = c(.1, .9), c = c(0, 0))
  for (metric in list(mauc, mlogLoss)) {
    expect_error(metric(y, unname(p)), "column names")
    expect_error(metric(y, p[, 1:2]), "class")
    expect_error(metric(y, p[, 1:2], classes = c("a", "b")), "class")
    expect_error(metric(y, p, classes = c("a", "a", "c")), "unique")
    expect_error(metric(y, unname(p), classes = c("a", "b")), "class")
    for (bad in c("a", "", NA_character_, "d")) {
      q <- p
      colnames(q)[3] <- bad
      frame <- as.data.frame(p)
      names(frame) <- colnames(q)
      expect_error(metric(y, q), "class")
      expect_error(metric(y, frame, classes = levels(y)), "class")
    }
    expect_error(metric(c("a", "x"), replace(p, 2, NA), classes = levels(y),
                        na_rm = TRUE), "Unknown class")
  }
})

test_that("numeric labels cannot silently round into a different class", {
  p <- cbind("1" = c(.9, .2), "2" = c(.1, .8))
  near <- 1 + .Machine$double.eps
  for (metric in list(mauc, mlogLoss)) {
    expect_error(metric(c(near, 2), p, classes = 1:2), "Unknown class")
    expect_error(metric(c(near, 2), p, classes = c("1", "2")), "Unknown class")
    expect_error(metric(c(near, 2), p), "class")
    expect_error(metric(c(1, near), unname(p), classes = c(1, near)), "unique")
    expect_error(metric(c(1, 3), unname(p), classes = 1:2), "Unknown class")
  }
})

test_that("numeric matching preserves literal column labels and missing rows", {
  y <- c(.5, 0, NA, NaN)
  p <- cbind("0" = c(.1, .8, .2, .3), "0.5" = c(.9, .2, .8, .7))
  expect_equal(mlogLoss(y, p, na_rm = TRUE), -mean(log(c(.9, .8))))
  expect_equal(mauc(y, p, na_rm = TRUE)$mauc, 1)
  colnames(p) <- c("0", "0.50")
  expect_error(mauc(y, p, classes = colnames(p), na_rm = TRUE), "Unknown class")
  expect_equal(mauc(c("0.50", "0"), p[1:2, ])$mauc, 1)
  old <- options(OutDec = ",")
  on.exit(options(old))
  colnames(p) <- c("0", "0,5")
  expect_equal(mauc(y, p, na_rm = TRUE)$mauc, 1)
})

test_that("native loss rejects malformed indices before matrix access", {
  p <- cbind(a = c(.8, .2), b = c(.2, .8))
  for (bad in c(0, -1, 1.5, 3, 2^40, NA, NaN, Inf, -Inf))
    expect_error(observed_probabilities_(c(1, bad), p), "index")
  expect_error(observed_probabilities_(c(1, 2), p[, 1, drop = FALSE]), "dimensions")
})

test_that("class columns match labels in any order with missing outcomes", {
  p <- cbind(a = c(.7, .1, .2, .5), b = c(.2, .6, .2, .3), c = c(.1, .3, .6, .2))
  y <- factor(c("a", "b", "c", NA), levels = c("a", "b", "c"))
  want <- -mean(log(c(.7, .6, .6)))
  for (columns in list(1:3, c(2, 3, 1), c(1, 3, 2))) for (order in list(letters[1:3], c("c", "a", "b"))) {
    q <- p[, columns]
    expect_equal(mlogLoss(factor(y, levels = order), q, na_rm = TRUE), want)
    expect_equal(mlogLoss(as.character(y), q, classes = order, na_rm = TRUE), want)
    expect_equal(mauc(factor(y, levels = order), q, na_rm = TRUE)$auc[c("a", "b", "c")], c(a = 1, b = 1, c = 1))
    expect_error(mlogLoss(factor(y, levels = order), q), "missing", ignore.case = TRUE)
  }
  expect_error(mlogLoss(c("a", "b", "x", NA), p, classes = c("a", "b", "c"), na_rm = TRUE), "Unknown class")
  # A missing number must not match a class whose label is not a number.
  q <- cbind(`1` = c(.8, .4), other = c(.2, .6))
  expect_error(mlogLoss(c(1, NA), q, classes = c("1", "other")), "missing", ignore.case = TRUE)
  expect_equal(mlogLoss(c(1, NA), q, classes = c("1", "other"), na_rm = TRUE), -log(.8))
})
