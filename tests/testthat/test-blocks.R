context("Block kernels")

# Blocks hold 512 rows. These lengths end before, at and after an edge.
sizes <- c(1, 7, 8, 9, 511, 512, 513, 1024, 1500)

block_data <- function(n, seed = n) {
  set.seed(seed)
  z <- runif(n)
  data.frame(y = as.numeric(runif(n) < z), p = z, count = rpois(n, 3), w = rexp(n))
}

losses <- function(d, weights = d$w, ...) {
  c(mse = mse(d$y, d$p, weights = weights, ...), mae = mae(d$y, d$p, weights = weights, ...),
    rmsle = rmsle(d$count, d$p, weights = weights, ...), brier = brier(d$y, d$p, weights = weights, ...),
    logLoss = logLoss(d$y, d$p, weights = weights, ...),
    poisson = logLoss(d$count, d$p + 1, "poisson", weights = weights, ...))
}

test_that("block sums agree with direct formulas at every block edge", {
  for (n in sizes) {
    d <- block_data(n)
    direct <- function(w) {
      mean_of <- function(x) sum(w * x) / sum(w)
      c(mse = mean_of((d$y - d$p)^2), mae = mean_of(abs(d$y - d$p)),
        rmsle = sqrt(mean_of((log1p(d$count) - log1p(d$p))^2)), brier = mean_of((d$y - d$p)^2),
        logLoss = mean_of(-log(ifelse(d$y == 1, d$p, 1 - d$p))),
        poisson = mean_of(-dpois(d$count, d$p + 1, log = TRUE)))
    }
    expect_equal(losses(d), direct(d$w), tolerance = 1e-13)
    expect_equal(losses(d, NULL), direct(rep(1, n)), tolerance = 1e-13)
  }
})

test_that("omitted and zero-weight rows leave every bit of a sum alone", {
  for (n in c(3, 512, 1500)) {
    d <- block_data(n)
    clean <- losses(d)
    unit <- losses(d, NULL)
    at <- sort(sample(4 * n, n))
    wide <- d[rep(NA_integer_, 4 * n), ]
    wide[at, ] <- d
    expect_identical(losses(wide, na_rm = TRUE), clean)
    expect_identical(losses(wide, NULL, na_rm = TRUE), unit)
    wide[-at, ] <- list(1, .25, 2, 0)
    expect_identical(losses(wide), clean)
    expect_identical(auc(wide$y, wide$p, weights = wide$w), auc(d$y, d$p, weights = d$w))
  }
})

test_that("one extreme row among ordinary blocks keeps its contribution", {
  n <- 1300
  y <- rep(0, n)
  x <- rep(c(1, 2), n / 2)
  for (at in c(1, 512, 513, n)) {
    big <- x
    big[at] <- 1e200
    expect_equal(rmse(y, big), 1e200 / sqrt(n))
    expect_equal(mae(y, big), 1e200 / n)
    tiny <- rep(0, n)
    tiny[at] <- 1e-200
    expect_equal(rmse(y, tiny) * 1e200, 1 / sqrt(n))
    w <- rep(1e-310, n)
    expect_equal(mse(y, x, weights = w), 2.5)
    w[at] <- 1e300
    expect_equal(mse(y, x, weights = w), x[at]^2)
  }
  # A wide gap in one block does not disturb the next one.
  y[1] <- 1.7e308
  x[1] <- -1.7e308
  expect_equal(rmse(y, x), 1.7e308 / sqrt(n) * 2)
})

test_that("a bad value is named by row wherever it falls in a block", {
  n <- 1200
  y <- rep(0:1, n / 2)
  p <- rep(c(.25, .5, .75), n / 3)
  for (at in c(1, 511, 512, 513, 1024, 1025, n)) {
    spoil <- function(x, value) replace(x, at, value)
    expect_error(brier(y, spoil(p, NA)), paste("Missing predicted score at row", at), fixed = TRUE)
    expect_error(brier(y, spoil(p, 1.5)), paste("probability in [0,1] at row", at), fixed = TRUE)
    expect_error(auc(spoil(y, 2), p), paste("at row", at))
    expect_error(mse(spoil(y, Inf), p), paste("actual must be finite at row", at))
    expect_error(recall(y, p, weights = spoil(p, -1)), paste("weights must be finite and nonnegative at row", at))
    expect_error(logLoss(spoil(y, .5), p, "poisson"), paste("integer count at row", at))
    # An earlier problem is reported first, even with a later one in its block.
    expect_error(mse(y, replace(spoil(p, Inf), n, NA)), paste("row", at))
    expect_equal(recall(y, spoil(p, NA), na_rm = TRUE), recall(y[-at], p[-at]))
  }
  big <- rep(1e306, n)
  expect_error(recall(y, p, weights = big), "overflow")
  expect_error(modelMetrics(y, p, "recall", weights = big, group_by = data.frame(g = rep(1, n))), "overflow")
})

test_that("the scan reports a mask only if it dropped a row", {
  scan <- function(y, x, ...) input_rows_(y, x, NULL, NULL, 1L, "score", TRUE, ...)
  expect_null(scan(0:1, c(.1, .2))$keep)
  expect_identical(scan(c(0L, NA, 1L), c(.1, .2, .3))$keep, c(TRUE, FALSE, TRUE))
  expect_null(scan(c(0L, NA, 1L), c(.1, .2, .3), cutoff = .5)$keep)
  y <- replace(rep(0:1, 700), 600, NA)
  expect_identical(scan(y, seq_along(y))$keep, !is.na(y))
})

test_that("cutoffs bin rows alike with and without an ordering", {
  set.seed(23)
  n <- 700
  y <- rbinom(n, 1, .4)
  x <- sample(-8:8, n, TRUE) / 8
  for (w in list(NULL, rexp(n))) for (inclusive in c(FALSE, TRUE)) for (direction in c("higher", "lower")) {
    for (cuts in list(0, c(.5, -.5, .5), seq(-1.1, 1.1, .05))) {
      ask <- function(...) .threshold_sweep(y, x, cuts, w, inclusive = inclusive, direction = direction, ...)
      expect_equal(ask()$thresholds, ask(keep_blocks = TRUE)$thresholds, tolerance = 1e-13)
    }
  }
})

test_that("a forecast on an edge opens its bin in short and long lists", {
  for (k in c(4, 32, 33, 34, 64)) {
    edges <- 0:k / k
    p <- rep(edges, 2)
    y <- rep(0:1, each = k + 1)
    for (w in list(NULL, rep(2, length(p)))) {
      expect_equal(calibration_table(y, p, bins = edges, weights = w)$bins$n, c(rep(2, k - 1), 4))
    }
  }
})

test_that("only a request for curves builds their points", {
  built <- logical()
  real <- curve_points_
  local_mocked_bindings(curve_points_ = function(blocks, left, right, points) {
    built <<- c(built, points)
    real(blocks, left, right, points)
  }, .package = "ModelMetrics")
  y <- c(0, 1, 0, 1)
  p <- c(.1, .5, .5, .9)
  modelMetrics(y, p, c("ks", "pauc"))
  modelMetrics(y, p, "ks", details = "gains")
  modelMetrics(y, p, "ks", details = "curves")
  ranking_curves(y, p)
  expect_identical(built, c(FALSE, FALSE, TRUE, TRUE))
})

test_that("the partition and the full sort agree on uneven scores", {
  for (n in c(127, 128, 2047, 2048, 20000)) {
    d <- block_data(n)
    w <- rep(c(1, 2, 3, 5), length.out = n)
    for (x in list(d$p, exp(1400 * d$p - 700), replace(d$p, 1, 1e300), round(d$p, 2))) {
      expect_equal(auc(d$y, x), auc_ranks(d$y, x), tolerance = 1e-12)
      again <- rep(seq_len(n), w)
      expect_equal(auc(d$y, x, weights = w), auc_ranks(d$y[again], x[again]), tolerance = 1e-12)
      curve <- ranking_curves(d$y, x, weights = w)
      expect_equal(curve$auc, auc(d$y, x, weights = w), tolerance = 1e-12)
      expect_false(is.unsorted(-curve$points$threshold))
      numbers <- .curve_summary(cbind(curve$points$threshold, c(0, diff(curve$points$fp)),
                                      c(0, diff(curve$points$tp)))[-1, ], "higher", c(0, 1), FALSE)
      expect_null(numbers$points)
      expect_equal(numbers[-1], curve[names(numbers)[-1]], tolerance = 1e-12)
    }
  }
})

test_that("group keys compare stored values, not printed ones", {
  n <- 6
  ids <- function(...) .group_keys(data.frame(..., stringsAsFactors = FALSE), n, TRUE)$id
  # These times differ by less than a microsecond, the finest that R prints.
  stamp <- as.POSIXct("2026-01-01", tz = "UTC") + c(0, 5e-7, 0, 1e-6, NA, 5e-7)
  expect_identical(ids(t = stamp), c(1L, 2L, 1L, 3L, NA, 2L))
  # Lengths of time print 15 digits, one fewer than these need.
  expect_identical(ids(t = as.difftime(c(1, 1 + 1e-15, 1, NA, 2, 1 + 1e-15), units = "days")),
                   c(1L, 2L, 1L, NA, 3L, 2L))
  expect_identical(ids(d = as.Date("2026-01-01") + c(1, 0, 1, NA, 2, 2)), c(1L, 2L, 1L, NA, 3L, 3L))
  f <- factor(c("b", "a", NA, "b", "c", "a"))
  expect_identical(ids(f = f), c(1L, 2L, NA, 1L, 3L, 2L))
  # A missing value can be a level of its own.
  expect_identical(ids(f = addNA(f)), c(1L, 2L, 3L, 1L, 4L, 2L))
  expect_identical(ids(f = f, g = c(1, 1, 1, 2, NA, 1)), c(1L, 2L, NA, 3L, NA, 2L))
  z <- .group_keys(data.frame(f = f, g = 1L), n, TRUE)
  expect_identical(z$keys$f, f[c(1, 2, 5)])
  expect_identical(nrow(.group_keys(data.frame(g = rep(NA, n)), n, TRUE)$keys), 0L)
})

test_that("pairs of codes stay distinct beyond the integer and double ranges", {
  a <- c(1L, 2L, 1L, NA, 2L)
  b <- c(2L, 1L, 2L, 1L, NA)
  # Products near the top of the range would round two pairs to one double.
  for (top in c(3L, 100000L, .Machine$integer.max - 1L)) {
    expect_identical(.pair_codes(c(a, top, top, top), c(b, top, 1L, 2L)), c(1L, 2L, 1L, NA, NA, 3:5))
  }
})
