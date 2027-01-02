test_that("Poisson means stay on their original scale, including zero", {
  # The pinned builds returned 5.78749174278205, 1e-15 and
  # 69.7706999703813 for count5, count0 and impossible_count.
  # P(Y=5) = exp(-5) * 5^5 / 120. At rate zero all mass is at zero.
  expect_equal(logLoss(5, 5, "poisson"), 5 - 5 * log(5) + log(120), tolerance = 1e-14)
  expect_identical(logLoss(0L, 0, "poisson"), 0)
  expect_identical(logLoss(2, 0, "poisson"), Inf)
  expect_identical(logLoss(c(0, 2, 5), c(0, 0, 5), "poisson"), Inf)
  # The individual half-terms would underflow if divided before summing.
  tiny <- .Machine$double.xmin * .Machine$double.eps
  expect_identical(logLoss(c(0, 0), c(tiny, tiny), "poisson"), tiny)
  limit <- .Machine$double.xmax
  upper <- logLoss(numeric(3), rep(limit, 3), "poisson", weights = c(.1, .2, .41))
  expect_true(is.finite(upper))
  expect_equal(upper / limit, 1, tolerance = 1e-14)
  expect_equal(logLoss(0, 1000, "poisson"), 1000)
  expect_equal(logLoss(1, .1, "poisson"), .1 - log(.1))
  for (rate in c(0, .1, 1, 5, 1000)) {
    for (count in c(0L, 1L, 2L, 5L, 200L, 1000L)) {
      expected <- -stats::dpois(count, rate, log = TRUE)
      expect_equal(logLoss(count, rate, distribution = "poisson"), expected, tolerance = 1e-13)
    }
  }
  # log(gamma(y+1)) overflowed at y = 1000, even at the fitted mean.
  for (count in c(1000, 1e6, 1e10, 1e100)) {
    got <- logLoss(count, count, "poisson")
    expect_true(is.finite(got))
    expect_equal(got, -stats::dpois(count, count, log = TRUE), tolerance = 1e-13)
  }
  y <- c(0, 1, 3, 5, 1000)
  mu <- c(0, .1, 1, 5, 1000)
  expect_equal(logLoss(y, mu, "poisson"), -mean(stats::dpois(y, mu, log = TRUE)))
})

test_that("Poisson loss is accurate for every size of count and mean", {
  # Counts below 256 use a table. The smallest means would underflow in a ratio.
  d <- expand.grid(y = c(0:5, 40, 170, 171, 254:257, 1e6),
                   mu = c(0, 5e-324, 1e-300, 1e-290, 1.1e-290, .1, 1, 40.5, 255, 300, 1e10, 1e300))
  got <- mapply(function(y, mu) logLoss(y, mu, "poisson"), d$y, d$mu)
  expect_equal(got, -stats::dpois(d$y, d$mu, log = TRUE), tolerance = 1e-14)
  expect_identical(is.finite(got), d$mu > 0 | d$y == 0)
  expect_identical(logLoss(255, 255, "poisson"), -stats::dpois(255, 255, log = TRUE))
})

test_that("binary endpoints use the observed class after clipping", {
  eps <- 1e-15
  near <- .Machine$double.eps
  x <- c(0, 1e-300, eps / 2, eps, 2 * eps, 1e-12, .1, .5, .9,
         1 - 1e-12, 1 - 2 * eps, 1 - eps, 1 - near, 1)
  clipped <- pmin(1 - eps, pmax(eps, x))
  # A relative check is essential near zero. MM-06 used -log(1-p)
  # and returned 9.992007221626415e-16 at a clipped p of 1e-15.
  for (event in 0:1) {
    observed <- vapply(x, function(p) logLoss(event, p), numeric(1))
    reference <- if (event == 1L) -log(clipped) else -log1p(-clipped)
    expect_true(all(is.finite(observed)))
    expect_equal(observed / reference, rep(1, length(x)), tolerance = 1e-14)
    expect_equal(logLoss(rep(event, length(x)), x), mean(reference), tolerance = 1e-14)
  }
  expect_equal(logLoss(0, 1e-12) / (1e-12 + .5e-24), 1, tolerance = 1e-14)
  expect_equal(logLoss(1, 0), -log(eps))
  expect_equal(logLoss(0, 1), -log1p(-(1 - eps)))
  expect_identical(brier(0:1, 0:1), 0)
  expect_equal(confusionMatrix(0:1, 0:1, cutoff = 0, type = "probability"), diag(2))
})

test_that("omission and case weights precede loss evaluation", {
  y <- c(0, 2, 5, NA, 1, 3)
  mu <- c(0, 0, 5, 2, NaN, 0)
  w <- c(1, 0, 2, 1, 5, NA)
  before <- serialize(list(y, mu, w), NULL)
  expected <- 2 * (5 - 5 * log(5) + log(120)) / 3
  for (scale in c(1, 1e-250, 1e250)) {
    expect_equal(logLoss(y, mu, "poisson", na_rm = TRUE, weights = w * scale), expected)
  }
  expect_identical(serialize(list(y, mu, w), NULL), before)
  expect_identical(logLoss(c(0, 2), c(0, 0), "poisson", weights = c(1e200, 1e-200)), Inf)
  expect_equal(logLoss(c(0, 0), c(1e300, 0), "poisson", weights = c(1e-200, 1e200)) /
               1e-100, 1, tolerance = 1e-14)
  expect_equal(logLoss(c(0, 0), c(10, 12), "poisson", weights = c(5e307, 5e307)), 11)
  f <- factor(c("yes", "no", NA, "yes"), levels = c("yes", "no"))
  p <- c(.8, .1, .9, 0)
  expect_equal(logLoss(f, p, event = "yes", weights = c(2L, 1L, 5L, 0L), na_rm = TRUE),
               -(2 * log(.8) + log1p(-.1)) / 3)
  expect_equal(logLoss(f[1:2], c(.2, .9)), logLoss(c(FALSE, TRUE), c(.2, .9)))
  expect_equal(logLoss(1:2, c(.2, .9), event = 2), logLoss(0:1, c(.2, .9)))
  for (family in c("binomial", "poisson")) {
    expect_warning(z <- logLoss(0:1, c(0, 0), family, weights = c(0, 0)), "zero_weight")
    expect_identical(z, NA_real_)
    expect_warning(z <- logLoss(c(0, NA), c(NA, 0), family, na_rm = TRUE), "empty")
    expect_identical(z, NA_real_)
  }
})

test_that("invalid inputs cannot be clipped, ignored or hidden by an impossible count", {
  expect_error(logLoss(0, -1e-300), "probability")
  expect_error(logLoss(1, 1 + .Machine$double.eps), "probability")
  expect_error(logLoss(0:1, c(0, 2), weights = c(1, 0)), "probability")
  expect_error(logLoss(c(2, 1.1), c(0, 1), "poisson"), "count")
  expect_error(logLoss(c(2, 1), c(0, -1), "poisson", weights = c(1, 0)), "nonnegative")
  expect_error(logLoss(-1, 1, "poisson"), "nonnegative")
  expect_error(logLoss(1, Inf, "poisson"), "finite")
  expect_error(logLoss(NA_real_, -1, "poisson", na_rm = TRUE), "nonnegative")
  expect_error(logLoss(0:1, c(0, 1), weights = 1), "aligned")
  expect_error(logLoss(0:1, c(0, 1), weights = c(1, -1)), "weights")
  expect_error(logLoss(0:1, c(0, 1), weights = c(NA, 1)), "weights at row 1")
  expect_error(logLoss(1, .9, "poisson", event = 1), "event")
  expect_error(logLoss(0, .1, typo = TRUE), "unused")
  expect_error(log_loss_(0:1, 0:1, NULL, TRUE, 2, FALSE), "mask")
  expect_error(log_loss_(0:1, 0:1, NULL, c(TRUE, TRUE), 0, FALSE), "weight")
})

test_that("GLM loss follows its response family and uses evaluation rows once", {
  y <- c(1, 2, 4, 5)
  counts <- glm(y ~ 1, family = poisson())
  expect_equal(logLoss(counts), -mean(stats::dpois(y, mean(y), log = TRUE)))
  expect_equal(logLoss(counts), logLoss(y, fitted(counts), "poisson"))
  binary <- glm(c(0, 1, 1, 0) ~ 1, family = binomial())
  expect_equal(logLoss(binary), log(2))
  expect_error(logLoss(glm(y ~ 1)), "not currently supported")
  expect_error(logLoss(counts, weights = 1:4), "unused")
})

test_that("fitted log loss never silently ignores vector options", {
  for (class_name in c("randomForest", "gbm", "glmerMod", "rpart")) {
    object <- structure(list(), class = class_name)
    expect_error(logLoss(object, weights = 1), "unused")
  }
})

test_that("boosted means are transformed from the link scale exactly once", {
  skip_if_not_installed("gbm")
  set.seed(71)
  d <- data.frame(x = rep(0:1, 40), count = rep(c(1, 3, 4, 6), 20),
                  event = rep(c(0, 0, 0, 1, 0, 1, 1, 1), 10))
  for (family in c("bernoulli", "poisson")) {
    d$y <- if (family == "bernoulli") d$event else d$count
    fit <- gbm::gbm(y ~ x, data = d, distribution = family, n.trees = 10,
                    n.cores = 1, verbose = FALSE)
    mu <- predict(fit, newdata = d, n.trees = 10, type = "response")
    ref <- if (family == "poisson") dpois(d$y, mu, log = TRUE) else
      dbinom(d$y, 1, mu, log = TRUE)
    expect_equal(logLoss(fit), -mean(ref), tolerance = 1e-12)
  }
  bad <- fit
  bad$data <- NULL
  expect_error(logLoss(bad), "keep.data")
  bad <- fit
  bad$data$offset <- 1
  expect_error(logLoss(bad), "offsets")
  bad <- fit
  bad$distribution$name <- "gaussian"
  expect_error(logLoss(bad), "Bernoulli or Poisson")
})

test_that("zero and one counts do not turn a Poisson mixed fit into a binomial fit", {
  skip_if_not_installed("lme4")
  group <- factor(rep(seq_len(8), each = 8))
  d <- data.frame(group, y = as.integer(rep(seq_len(8), 8) <= as.integer(group)))
  fit <- lme4::glmer(y ~ 1 + (1 | group), data = d, family = poisson())
  mu <- predict(fit, type = "response", re.form = NULL)
  expect_equal(logLoss(fit), -mean(dpois(d$y, mu, log = TRUE)), tolerance = 1e-12)
})
