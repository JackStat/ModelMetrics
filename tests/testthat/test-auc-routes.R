test_that("sorted verifies retained scores independently of event direction", {
  y <- c(FALSE, TRUE, FALSE, TRUE, TRUE)
  x <- c(-2, 0, 0, 1, 3)
  for (w in list(NULL, rep(2, 5), c(1, 3, 4, 2, 1))) {
    expected <- auc_pairs(y, x, w)
    for (i in list(1:5, 5:1)) {
      expect_equal(auc(y[i], x[i], sorted = TRUE, weights = w[i]), expected)
      expect_equal(auc(y[i], x[i], sorted = TRUE, weights = w[i], direction = "lower"),
                   1 - expected)
    }
    expect_error(auc(y, c(x[1:4], -1), sorted = TRUE, weights = w), "monotone")
  }
  expect_equal(auc(y, c(0, 2, 9, NA, 3), weights = c(1, 2, 0, 3, 4),
                   na_rm = TRUE, sorted = TRUE), 1)
  expect_equal(auc(y, rep(0, 5), sorted = TRUE), .5)
  expect_error(auc(rep(0, 3), c(1, 3, 2), sorted = TRUE), "monotone")
  expect_warning(expect_true(is.na(auc(rep(0, 3), 1:3, sorted = TRUE))), "one_class")
  for (flag in list(1, NA, c(TRUE, FALSE), NULL))
    expect_error(auc(y, x, sorted = flag), "single logical")
})

test_that("optimized AUC preserves exact ties, order and weight identities", {
  n <- 18000L
  i <- seq_len(n)
  y <- as.integer(i %% 3L == 0)
  z <- ((i * 7919L) %% n) / n
  grid <- round(z * 10000) / 10000
  collision <- grid
  collision[c(n - 1L, n)] <- c(.5, .5 + .Machine$double.eps / 2)
  cap <- z
  cap[1:128] <- rep(c(-1, 1), 64)
  for (x in list(z, as.integer(z * 1001), grid, collision, cap, (i %% 79L - 40L) * 1e10,
                 replace(z, n, 1e200), replace(z, 1:2, c(-1e308, 1e308)),
                 replace(grid, n, -1), replace(i %% 5L, n, 1.5),
                 -z * 1e-310)) {
    expected <- auc_ranks(y, x)
    expect_identical(auc(y, x), expected)
    expect_identical(auc(rev(y), rev(x)), expected)
    expect_identical(auc(as.double(y), x, weights = rep(4, n)), expected)
  }
  expect_equal(auc(y == 1, y == 1), 1)
  expect_equal(auc(y, as.integer(i %% 9L)), auc_ranks(y, i %% 9L))
})

test_that("native AUC guards length, type and finiteness before dispatch", {
  native <- getFromNamespace("auc_", "ModelMetrics")
  expect_error(native(0:1, 1), "aligned")
  expect_error(native(0:1, c(1, Inf)), "finite")
  expect_error(native(0:1, c(1L, NA_integer_)), "finite")
  expect_error(native(c(1, 2), 0:1), "binary")
  expect_error(native(letters[1:2], 0:1), "binary")
  expect_error(native(0:1, letters[1:2]), "numeric")
})
