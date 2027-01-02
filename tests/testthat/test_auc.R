
context("auc Tests")

test_that("a positive-negative tie contributes half a win", {
  y <- c(0, 1, 0, 0, 1)
  score <- c(.05, .15, .15, .30, .50)
  # The two events win 1.5 and 3 of their three pair comparisons.
  expect_equal(auc(y, score), .75)
  expect_equal(auc(factor(y), score), .75)
  expect_equal(auc(as.character(y), score), .75)
  expect_equal(auc(y, rep(.35, 5)), .5)
})

test_that("auc binary error", {

  Levs = 8
  Size = 100
  y = c(seq_len(Levs), sample(1:Levs, Size - Levs, replace = TRUE))

  xm = matrix(runif(Levs*Size), ncol = Levs)
  xm = xm/rowSums(xm)
  colnames(xm) <- as.character(seq_len(Levs))

  expect_error(auc(y, xm)
    , "auc only works for binary outcomes at this time")

})


test_that("mauc", {

  Levs = 8
  Size = 100
  y = c(seq_len(Levs), sample(1:Levs, Size - Levs, replace = TRUE))

  xm = matrix(runif(Levs*Size), ncol = Levs)
  xm = xm/rowSums(xm)
  colnames(xm) <- as.character(seq_len(Levs))
  # no warnings
  expect_silent(res1 <- mauc(y, xm))
  # estimated
  expect_true(!is.nan(res1$mauc))

  expect_silent(res2 <- mauc(y, as.data.frame(xm)))
  expect_true(res1$mauc == res2$mauc)
  expect_true(all(res1$auc == res2$auc))

  expect_silent(res3 <- mauc(as.character(y), as.data.frame(xm)))
  expect_true(res1$mauc == res3$mauc)
  expect_true(all(res1$auc == res3$auc))

  expect_silent(res4 <- mauc(as.factor(y), as.data.frame(xm)))
  expect_true(res1$mauc == res4$mauc)
  expect_true(all(res1$auc == res4$auc))

})

