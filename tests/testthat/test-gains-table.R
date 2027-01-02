test_that("an all-tied population enters once, regardless of event order", {
  for (pair in combn(4, 2, simplify = FALSE)) {
    z <- gains_table(as.integer(1:4 %in% pair), rep(.35, 4))
    expect_equal(z$points, data.frame(threshold = .35, n = 4L, events = 2L,
                                     weight = 4, event_weight = 2, depth = 1,
                                     capture = 1, event_rate = .5, lift = 1))
    d <- z$deciles
    expect_equal(d$target_depth, 1:10 / 10)
    expect_equal(d$depth, rep(1, 10))
    expect_equal(d$band_n, c(4, rep(0, 9)))
    expect_equal(d$band_capture, c(1, rep(0, 9)))
    expect_identical(d$band_event_rate, c(.5, rep(NA_real_, 9)))
    expect_identical(d$band_lift, c(1, rep(NA_real_, 9)))
  }
})

test_that("mixed counts use realized depth and full score groups", {
  y <- c(0, 0, 0, 1, 1, 1, 1)
  x <- c(.2, .5, .9, .3, .7, .8, .9)
  z <- gains_table(y, x)
  p <- z$points
  d <- z$deciles
  expect_equal(p$threshold, c(.9, .8, .7, .5, .3, .2))
  expect_equal(p$n, 2:7)
  expect_equal(p$events, c(1, 2, 3, 3, 4, 4))
  expect_equal(p$depth, (2:7) / 7)
  expect_equal(p$capture, p$events / 4)
  expect_equal(p$event_rate, p$events / p$n)
  expect_equal(p$lift, p$capture / p$depth)
  expect_equal(p$lift[c(1, 3, 6)], c(7/8, 21/16, 1))
  expect_equal(d$n, c(2, 2, 3, 3, 4, 5, 5, 6, 7, 7))
  expect_equal(d$band_n, c(2, 0, 1, 0, 1, 1, 0, 1, 1, 0))
  expect_equal(d$band_lift, c(7/8, NA, 7/4, NA, 7/4, 0, NA, 7/4, 0, NA))
  expect_identical(gains_table(rev(y), rev(x)), z)
  expect_identical(gains_table(ifelse(y == 1, "bad", "good"), x, event = "bad"), z)
})

test_that("weight frequency and common scaling preserve selection and rates", {
  y <- c(1, 0, 1, 0, 1)
  x <- c(2, 2, 1, -1, 10)
  w <- c(1, 3, 2, 4, 0)
  z <- gains_table(y, x, weights = w)
  expect_identical(z$n_retained, 5L)
  expect_equal(z$points$n, c(2, 3, 4))
  expect_equal(z$points$events, c(1, 2, 2))
  expect_equal(z$points$weight, c(4, 6, 10))
  expect_equal(z$points$event_weight, c(1, 3, 3))
  expect_equal(z$deciles$band_events, c(1, 0, 0, 0, 1, rep(0, 5)))
  expanded <- gains_table(rep(y, w), rep(x, w))
  for (key in c("points", "deciles")) {
    fields <- setdiff(names(z[[key]]), c("n", "events", "band_n", "band_events"))
    expect_equal(z[[key]][fields], expanded[[key]][fields])
    stable <- grep("weight", names(z[[key]]), invert = TRUE, value = TRUE)
    for (scale in c(.17, 1e-300, 1e300))
      expect_equal(gains_table(y, x, weights = w * scale)[[key]][stable], z[[key]][stable])
  }
  decimal <- gains_table(rep(0:1, 5), 10:1, weights = rep(.1, 10))
  expect_equal(decimal$deciles$n, 1:10)
  tiny <- gains_table(c(0, 1, 0), 3:1, weights = c(2, 3, 1e-200))$deciles
  expect_identical(tiny$band_weight[10], 1e-200)
  expect_identical(tiny$band_lift[10], 0)
  expect_identical(tiny$lift[10], 1)
})

test_that("one ordered sweep can feed curves and gains in either direction", {
  y <- c(1, 0, 0, 1, NA)
  x <- c(-0, 0, 1, 1 + .Machine$double.eps, 2)
  for (direction in c("higher", "lower")) {
    z <- gains_table(y, x, direction = direction, na_rm = TRUE)
    expect_equal(c(z$n_input, z$n_retained, z$weight_sum), c(5, 4, 4))
    expect_equal(nrow(z$points), 3)
    s <- .threshold_sweep(y, x, 0, na_rm = TRUE, direction = direction,
                          keep_blocks = TRUE, keep_counts = TRUE)
    expect_identical(s$groups$score_sorts, 1L)
    expect_equal(.gains_summary(s$blocks[[1]]), z[c("points", "deciles")])
    curves <- .curve_summary(s$blocks[[1]], direction, c(0, 1))
    expect_equal(curves$points, ranking_curves(y, x, na_rm = TRUE, direction = direction)$points)
    expect_equal(z$points$capture, curves$points$recall[-1])
    expect_equal(z$points$event_rate, curves$points$precision[-1])
  }
})

test_that("undefined gains retain typed schemas and diagnose invalid inputs", {
  for (reason in c("empty", "one_class", "zero_weight")) {
    args <- switch(reason, empty = list(numeric(), numeric()),
                   one_class = list(0:1, 1:2, weights = c(1, 0)),
                   zero_weight = list(0:1, 1:2, weights = c(0, 0)))
    expect_warning(z <- do.call(gains_table, args), reason)
    expect_identical(z$reason, reason)
    expect_identical(dim(z$points), c(0L, 9L))
    expect_identical(dim(z$deciles), c(0L, 19L))
    expect_type(z$deciles$band_events, "integer")
  }
  expect_error(gains_table(0:1, 1:2, "lower"), "unused")
  expect_error(gains_table(0:1, 1:2, direction = "auto"), "direction")
  expect_error(gains_table(0:1, c(1, NA)), "Missing")
  expect_error(gains_table(0:1, 1:2, weights = c(1, Inf)), "finite")
  expect_error(gains_table(0:1, 1), "length")
  expect_error(.threshold_sweep(0:1, 1:2, 1, keep_counts = TRUE), "keep_blocks")
  expect_error(gains_points_(matrix(0, 1, 3)), "dimensions")
  expect_error(gains_points_(matrix(0, 1, 5)), "block mass")
  expect_error(gains_points_(matrix(c(1, 1, 0, 1, 0), 1)), "both classes")
})
