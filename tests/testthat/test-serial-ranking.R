test_that("issue 29 returns the rank reference and stays in bounds", {
  # Reported on R-devel in 2019. Neither MM-03 scalar build repeated these.
  reported <- c(-0.4122159, -0.4290166, -0.2943601)
  set.seed(52)
  y <- as.numeric(runif(100000) > .5)
  x <- runif(100000)
  p <- sum(y)
  expected <- (sum(rank(x)[y == 1]) - p * (p + 1) / 2) / (p * (length(y) - p))
  expect_equal(expected, 0.50307777185083868, tolerance = 1e-15)
  observed <- auc(y, x)
  expect_identical(observed, expected)
  expect_true(observed >= 0 && observed <= 1 && !observed %in% reported)
})

test_that("ties and adjacent doubles stay distinct across the former route boundary", {
  # MM-02 tie and adjacent. Adjacent scores can be rounded into a tie by
  # the old frankv route when data.table numeric rounding is enabled.
  y <- c(0, 1, 0, 0, 1)
  x <- c(.05, .15, .15, .3, .5)
  expect_equal(auc(y, x), .75)
  expect_identical(auc(y, x, weights = rep(.3, 5)), .75)
  expect_identical(auc(y, x, weights = c(1, 1, 1, 0, 1)), .875)
  expect_equal(auc(y, rep(.5, 5)), .5)
  expect_equal(auc(0:1, c(.5, .5000000000000001)), 1)
  for (n in 9999:10001) {
    y <- rep_len(0:1, n)
    x <- c(.5, .5000000000000001)[y + 1L]
    expect_identical(auc(y, x), 1)
    expect_identical(auc(y, x, direction = "lower"), 0)
    expect_identical(auc(y, x, weights = rep(1, n)), 1)
    expect_identical(auc(y, rep(.5, n)), .5)
    expect_identical(gini(y, x), 1)
    expect_identical(gini(y, -x), -1)
    expect_identical(mauc(y, cbind("0" = -x, "1" = x))$auc, c(1, 1))
  }
})

test_that("serial gain agrees with the ordered cumulative reference", {
  set.seed(10)
  y <- rep_len(0:1, 503L)
  x <- sample.int(9, length(y), replace = TRUE)
  area <- function(z) sum(cumsum(z) / sum(z) - seq_along(z) / length(z))
  for (i in list(seq_along(y), rev(seq_along(y)), sample.int(length(y)))) {
    truth <- y[i]
    score <- x[i]
    expected <- area(truth[order(-score)]) / area(sort(truth, decreasing = TRUE))
    expect_equal(gini(truth, score), expected, tolerance = 1e-12)
  }
})
