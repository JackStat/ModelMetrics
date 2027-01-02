test_that("classification error counts explicit decisions", {
  truth <- c(0, 0, 0, 1, 0, 1, 1, 1)
  decision <- rep(0:1, each = 4)
  expect_equal(ce(truth, decision), 0.25)
  expect_error(ce(truth, decision[-1]), "same length")
  expect_error(ce(truth[-1], decision), "same length")
})

test_that("classification error distinguishes empty inputs and missing labels", {
  expect_warning(result <- ce(numeric(), numeric()), "empty inputs")
  expect_identical(result, NA_real_)
  expect_error(ce(c(1, NA_real_), c(1, 0)), "missing labels")
  expect_error(ce(c(1, 0), c(1, NaN)), "missing labels")
})
