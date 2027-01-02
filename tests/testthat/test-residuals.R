test_that("regression fixture and article probabilities use shared weighted errors", {
  metrics <- c("mae", "mse", "rmse", "msle", "rmsle")
  y <- c(0, 1, 3)
  x <- c(0, 3, 1)
  expect_equal(unname(.residual_metrics(y, x, metrics)),
               c(4/3, 8/3, sqrt(8/3), .3203020092788009, .5659523030068885))
  for (w in list(NULL, c(.25, 1, 3), c(0, 1, 2))) {
    all <- .residual_metrics(y, x, metrics, w)
    scalar <- vapply(metrics, function(m) get(m)(y, x, weights = w), numeric(1))
    expect_identical(all, scalar)
    expect_equal(all[["rmse"]]^2, all[["mse"]])
    expect_equal(all[["rmsle"]]^2, all[["msle"]])
    if (!is.null(w)) {
      expect_equal(all[["mae"]], weighted.mean(abs(y - x), w))
      expect_equal(all[["mse"]], weighted.mean((y - x)^2, w))
      expect_equal(all[["msle"]], weighted.mean((log1p(y) - log1p(x))^2, w))
    }
  }
  y <- c(0, 0, 1, 1)
  a <- c(.1, .2, .3, .4)
  b <- c(.1, .2, .8, .9)
  expect_equal(brier(y, a), .225)
  expect_equal(brier(y, b), .025)
  w <- c(.5, 0, 1, 2)
  for (x in list(a, b)) {
    expected <- weighted.mean((y - x)^2, w)
    expect_equal(brier(y, x, weights = w), expected)
    expect_equal(.residual_metrics(y, x, c("mse", "brier"), w),
                 c(mse = expected, brier = expected))
  }
})

test_that("tiny and extreme residuals preserve representable roots and means", {
  expect_equal(rmsle(0, 1e-20) / 1e-20, 1)
  expect_equal(msle(0, 1e-20) / 1e-40, 1)
  expect_gt(rmsle(1e16, 1e16 + 2), 0)
  expect_equal(rmse(0, 1e-200) / 1e-200, 1)
  expect_equal(rmse(0, 1e200) / 1e200, 1)
  expect_identical(mse(0, 1e200), Inf)
  expect_equal(mse(c(0, 0), c(1e200, 0), weights = c(1e-200, 1)) / 1e200, 1)
  big <- .Machine$double.xmax
  expect_equal(mae(c(big, 0), c(-big, 0)) / big, 1)
  expect_equal(rmse(c(big, 0), c(-big, 0), weights = c(1, 3)) / big, 1)
  expect_equal(brier(0:1, c(1, 0), weights = c(1e307, 1e307)), 1)
  expect_equal(rmse(-2, 1), 3)
  expect_error(msle(0, -.01), "nonnegative")
  expect_error(rmsle(-1, 1, weights = 0), "nonnegative")
  expect_error(brier(1, 2), "probability")
})

test_that("combined residuals respect missingness and weight validity", {
  y <- c(1, NA, 2, 3)
  x <- c(2, 0, 1, NA)
  w <- c(1, 2, NA, 4)
  expect_identical(.residual_metrics(y, x, c("mae", "mse"), w, TRUE), c(mae = 1, mse = 1))
  expect_equal(mae(y, x, weights = w, na_rm = TRUE), 1)
  expect_warning(out <- mse(1, 2, weights = 0), "zero_weight")
  expect_identical(out, NA_real_)
  expect_error(mae(0, 0, weights = -1), "nonnegative")
  expect_error(rmse(0, 0, weights = 1:2), "length")
  expect_error(residual_means_(1, 1, NULL, logical(), 1, TRUE, TRUE, TRUE), "mask")
})
