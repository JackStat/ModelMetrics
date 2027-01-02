test_that("observed probabilities agree with a dense weighted reference at endpoints", {
  y <- factor(c("a", "b", "c", "a"), levels = letters[1:3])
  p <- cbind(b = c(0, 0, .2, 1), a = c(1, .5, .1, 0), c = c(0, .5, .7, 0))
  w <- c(.25, 2, 1.5, 0)
  dense <- outer(as.character(y), colnames(p), "==")
  expected <- weighted.mean(-rowSums(dense * log(pmax(pmin(p, 1 - 1e-15), 1e-15))), w)
  for (x in list(p, as.data.frame(p), p[, 3:1])) {
    expect_equal(mlogLoss(y, x, weights = w), expected, tolerance = 1e-14)
    d <- .class_inputs(y, x, NULL, FALSE, TRUE, w)
    expect_identical(d$predicted, c(1, 0, .7, 0))
    expect_equal(.observed_loss(d), expected)
  }
  for (x in list(diag(1L, 3), data.frame(a = 1:0, b = 0:1))) {
    storage <- if (is.matrix(x)) { storage.mode(x) <- "integer"; x } else x
    labels <- letters[seq_len(nrow(x))]
    expect_equal(mlogLoss(labels, storage, classes = labels), -log(1 - 1e-15))
  }
})

test_that("validation precedes selection and weighting uses a joint mask", {
  p <- cbind(a = c(.8, .2, .1), b = c(.1, .7, .1), c = c(.1, .1, .8))
  y <- letters[1:3]
  w <- c(0, .25, 1)
  expect_error(mlogLoss(y, replace(p, 4, -1), weights = w), "probability")
  expect_error(mlogLoss(y, replace(p, 4, Inf), weights = w), "finite")
  expect_error(mlogLoss(y, replace(p, 4, 0), weights = w), "sum to one")
  expect_error(mlogLoss(y, p, weights = -w), "nonnegative")
  expect_error(mlogLoss(y, p, weights = 1), "length")
  expect_warning(value <- mlogLoss(y, p, weights = w * 0), "zero_weight")
  expect_identical(value, NA_real_)
  p[3, 1] <- NA_real_
  d <- .class_inputs(y, p, NULL, TRUE, TRUE, c(NA, .25, 1))
  expect_identical(d$keep, c(FALSE, TRUE, FALSE))
  expect_equal(.observed_loss(d), -log(.7))
  expect_equal(mlogLoss(y, p, na_rm = TRUE, weights = c(NA, .25, 1)), -log(.7))
  expect_error(observed_probabilities_(1:2, matrix("a", 2, 2)), "numeric")
  expect_error(observed_probabilities_(1:2, 1:2), "dimensions")
})
