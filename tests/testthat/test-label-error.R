test_that("classification error counts explicit decisions", {
  truth <- c(0, 0, 0, 1, 0, 1, 1, 1)
  decision <- rep(0:1, each = 4)
  expect_equal(ce(truth, decision), 0.25)
  expect_error(ce(truth, decision[-1]), "same length")
  expect_error(ce(truth[-1], decision), "same length")
})
