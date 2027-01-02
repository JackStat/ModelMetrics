# The reference comes from original outcomes and prediction APIs, independent
# of the fitted methods. For Gini this checks extraction only (MM-13 owns ties).
adapter_data <- function() {
  d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
  d <- d[rep(seq_len(8), 12), ]
  d$group <- factor(rep(seq_len(12), each = 8))
  d$y[d$group %in% 1:3 & d$x == 0] <- 1
  d$y[d$group %in% 10:12 & d$x == 1] <- 0
  d$label <- factor(d$y, levels = 1:0, labels = c("yes", "no"))
  d$count <- as.integer(d$group) + d$x + d$y
  rownames(d) <- paste0("id", seq_len(nrow(d)))
  d
}

compare_fit <- function(fit, y, p, family, methods) {
  metrics <- list(auc = auc, brier = brier, ce = ce, gini = gini, logLoss = logLoss,
                  mae = mae, mse = mse, rmse = rmse, msle = msle, rmsle = rmsle)
  stopifnot(length(y) == length(p), all(is.finite(p)))
  for (name in names(metrics)) {
    metric <- metrics[[name]]
    if (!name %in% methods) {
      expect_error(metric(fit), "binary|binomial|Bernoulli|not supported|not currently supported|cannot classify")
      next
    }
    expected <- switch(name, ce = mean(y != (p > .5)),
                       logLoss = logLoss(y, p, family), metric(y, p))
    expect_equal(metric(fit), expected, tolerance = 1e-11, info = name)
    expect_error(metric(fit, unused = TRUE), "unused|explicit labels")
  }
}

prob_metrics <- c("auc", "brier", "ce", "gini", "logLoss")
err_metrics <- c("mae", "msle", "rmsle")
all_errors <- c(err_metrics, "mse", "rmse")

test_that("GLMs use the retained frame, response scale and declared family", {
  d <- adapter_data()
  d$x[c(4, 7)] <- NA
  rows <- which(!is.na(d$x))
  fit <- glm(label ~ x, data = d, family = binomial("probit"), na.action = na.exclude,
             weights = 1 + x, y = FALSE)
  p <- predict(fit, type = "response")[rows]
  compare_fit(fit, 1 - d$y[rows], p, "binomial", c(prob_metrics, all_errors))
  # MM-08 accepted a Poisson 0/1 response as binary, reporting AUC .75
  # and Brier .1875 on the eight-row hand fixture.
  hand <- data.frame(x = rep(0:1, each = 4), y = c(0,0,0,1,0,1,1,1))
  counts <- glm(y ~ x, data = hand, family = poisson())
  compare_fit(counts, hand$y, predict(counts, type = "response"), "poisson",
              c("logLoss", all_errors))
  gaussian <- glm(count ~ x, data = d, family = gaussian())
  compare_fit(gaussian, d$count[rows], predict(gaussian, type = "response"),
              "gaussian", all_errors)
  expect_error(auc(glm(y ~ x, d, family = quasibinomial())), "family")
  expect_error(brier(glm(cbind(y, 1-y) ~ x, data = d, family = binomial())), "grouped")
  expect_error(logLoss(glm(y ~ x, data = d, family = binomial(), model = FALSE)), "frame")
  bad <- counts
  bad$fitted.values <- rev(bad$fitted.values)
  expect_error(mae(bad), "aligned")
  bad <- counts
  bad$fitted.values[1] <- -1
  expect_error(mse(bad), "nonnegative")
  bad <- counts
  bad$model$y[1] <- .5
  expect_error(mae(bad), "integer")
})

test_that("linear model errors use retained truth, including after exclusion", {
  d <- adapter_data()
  d$x[3] <- NA
  fit <- lm(count ~ x, data = d, na.action = na.exclude)
  compare_fit(fit, d$count[-3], predict(fit)[-3], "gaussian", setdiff(all_errors, "mae"))
  expect_error(mse(lm(count ~ x, data = d, model = FALSE)), "frame")
  expect_error(rmse(lm(cbind(count, y) ~ x, data = d)), "response")
  bad <- fit
  bad$fitted.values[1] <- Inf
  expect_error(rmse(bad), "finite")
  expect_error(mse(1:3), "predicted vector")
  fit$fitted.values <- rev(fit$fitted.values)
  expect_error(msle(fit), "aligned")
})

test_that("mixed models use conditional means on retained observations", {
  skip_if_not_installed("lme4")
  d <- adapter_data()
  fit <- lme4::glmer(label ~ x + (1 | group), data = d, family = binomial())
  compare_fit(fit, 1 - d$y, predict(fit, type = "response", re.form = NULL),
              "binomial", c(prob_metrics, err_metrics))
  counts <- lme4::glmer(count ~ x + (1 | group), data = d, family = poisson())
  compare_fit(counts, d$count, predict(counts, type = "response", re.form = NULL),
              "poisson", c("logLoss", err_metrics))
})

test_that("forest metrics share event-specific out-of-bag rows", {
  skip_if_not_installed("randomForest")
  d <- adapter_data()
  set.seed(909)
  fit <- randomForest::randomForest(label ~ x, data = d, ntree = 100, norm.votes = FALSE)
  p <- predict(fit, type = "prob")[, "no"]
  fit$votes <- fit$votes[, 2:1]
  compare_fit(fit, 1 - d$y, p, "binomial", c(prob_metrics, err_metrics))
  bad <- fit
  bad$votes <- bad$votes[nrow(d):1, ]
  bad$oob.times <- rev(bad$oob.times)  # Totals still agree on every row.
  expect_error(logLoss(bad), "aligned")
  bad <- fit
  bad$oob.times[1] <- 0
  expect_error(auc(bad), "out-of-bag")
  raw <- randomForest::randomForest(x = d["x"], y = unname(d$label), ntree = 100)
  expect_equal(brier(raw), mean((1 - d$y - predict(raw, type = "prob")[, "no"])^2))
  raw$votes <- raw$votes[nrow(d):1, ]
  expect_error(auc(raw), "aligned")
  reg <- randomForest::randomForest(count ~ x, data = d, ntree = 100)
  compare_fit(reg, d$count, predict(reg), "gaussian", err_metrics)
  reg$predicted <- NULL
  expect_error(mae(reg), "aligned")
})

test_that("forests retain training order when only the response has names", {
  skip_if_not_installed("randomForest")
  d <- adapter_data()
  x <- matrix(d$x, ncol = 1L)
  y <- setNames(d$label, rownames(d))
  set.seed(123)
  for (normalized in c(TRUE, FALSE)) {
    fit <- randomForest::randomForest(x = x, y = y, ntree = 200, norm.votes = normalized)
    expect_identical(names(fit$y), names(y))
    expect_null(rownames(fit$votes))
    p <- predict(fit, type = "prob")[, "no"]
    compare_fit(fit, 1 - d$y, p, "binomial", c(prob_metrics, err_metrics))

    # Identifiers on both sides must still agree, even with valid vote totals.
    rownames(fit$votes) <- rev(names(y))
    expect_error(ce(fit), "aligned")
  }
})

test_that("boosting uses final-tree means instead of link scores", {
  skip_if_not_installed("gbm")
  d <- adapter_data()
  set.seed(710)
  for (dist in c("bernoulli", "poisson", "gaussian")) {
    d$truth <- if (dist == "bernoulli") d$y else d$count
    fit <- gbm::gbm(truth ~ x, data = d, distribution = dist, n.trees = 20,
                    n.cores = 1, verbose = FALSE)
    p <- predict(fit, newdata = d, n.trees = 20, type = "response")
    methods <- switch(dist, bernoulli = prob_metrics, poisson = "logLoss")
    compare_fit(fit, d$truth, p, if (dist == "bernoulli") "binomial" else dist,
                c(methods, err_metrics))
    if (dist == "bernoulli") {
      expect_equal(brier(fit), mean((d$y - p)^2))
      expect_equal(mae(fit), mean(abs(d$y - p)))
      expect_false(isTRUE(all.equal(mae(fit), mean(abs(d$y - fit$fit)))))
    }
  }
  fit$distribution$name <- "laplace"
  expect_error(mae(fit), "distribution")
})

test_that("tree classification uses the named event column on retained rows", {
  skip_if_not_installed("rpart")
  d <- adapter_data()
  d$x[7] <- NA
  fit <- rpart::rpart(label ~ x, data = d, method = "class", y = TRUE, na.action = na.exclude)
  p <- predict(fit, type = "prob")[-7, "no"]
  compare_fit(fit, 1 - d$y[-7], p, "binomial", c(prob_metrics, err_metrics))
  expect_equal(brier(fit), mean((1 - d$y[-7] - p)^2))
  expect_equal(ce(fit), mean((1 - d$y[-7]) != (p > .5)))
  expect_equal(nrow(predict(fit, type = "prob")), nrow(d))
  reg <- rpart::rpart(count ~ x, data = d, method = "anova", y = TRUE, na.action = na.exclude)
  compare_fit(reg, d$count[-7], predict(reg)[-7], "gaussian", err_metrics)
  offset_tree <- rpart::rpart(count ~ x + offset(y), data = d, method = "anova", y = TRUE)
  expect_error(mae(offset_tree), "offsets")
  reg$y <- rev(reg$y)
  expect_error(msle(reg), "aligned")
  fit$method <- "poisson"
  expect_error(logLoss(fit), "tree")
})
