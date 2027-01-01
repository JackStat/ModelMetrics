context("Fitted classification error")

# Same training rows as the MM-46 reproduction.
ce_rows <- function() {
  d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
  train <- d[rep(1:8, 12), ]
  train$group <- factor(rep(1:12, each = 8))
  train$y[train$group %in% 1:3 & train$x == 0] <- 1
  train$y[train$group %in% 10:12 & train$x == 1] <- 0
  train
}

check_decisions <- function(fit, truth, prob) {
  stopifnot(length(truth) == length(prob), all(is.finite(prob)))
  decision <- as.integer(prob > 0.5)
  expected <- sum(truth != decision) / length(truth)
  expect_equal(ce(truth, decision), expected)
  expect_equal(ce(fit), expected)
}

test_that("labels stay literal and binomial response probabilities become decisions once", {
  d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
  fit <- glm(y ~ x, data = d, family = binomial())
  p <- predict(fit, type = "response")
  expect_equal(ce(fit), 0.25)
  expect_equal(ce(d$y, p), 1)
  expect_equal(ce(d$y, as.integer(p > 0.8)), 0.5)
  expect_equal(ce(c(2, 1, 3), c(2, 1, 2)), 1/3)
  expect_error(ce(fit, cutoff = 0.8), "explicit labels")
  check_decisions(fit, d$y, p)

  tied <- glm(y ~ 0, data = d[1:6, ], family = binomial())
  expect_equal(ce(tied), 2/6)
  rev <- transform(d, y = factor(y, levels = c(1, 0)))
  reversed <- glm(y ~ x, data = rev, family = binomial())
  check_decisions(reversed, as.integer(rev$y == "0"), predict(reversed, type = "response"))
  missing <- rbind(d[1:4, ], data.frame(x = NA, y = 1), d[5:8, ])
  omitted <- glm(y ~ x, data = missing, family = binomial(), na.action = na.exclude)
  expect_equal(ce(omitted), 0.25)
  expect_equal(ce(glm(y ~ x, data = d, family = binomial("probit"))), 0.25)
})

test_that("ambiguous fits and unverified rows fail explicitly", {
  d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
  expect_error(ce(lm(y ~ x, data = d)), "explicit class labels")
  expect_error(ce(glm(y ~ x, data = d, family = poisson())), "binomial")
  expect_error(ce(glm(y ~ x, data = d)), "binomial")
  expect_error(ce(glm(cbind(y, 1-y) ~ x, data = d, family = binomial())), "grouped")
  expect_error(ce(glm(y ~ x, data = d, family = binomial(), model = FALSE)), "frame")
  multi <- transform(d, y = factor(c(0, 1, 2, 0, 0, 1, 2, 0)))
  expect_error(ce(glm(y ~ x, data = multi, family = binomial())), "two-level")
  rate <- transform(d, y = (y + 1) / 3)
  expect_error(ce(glm(y ~ x, data = rate, weights = rep(3, 8), family = binomial())),
               "individual Bernoulli")
  fit <- glm(y ~ x, data = d, family = binomial())
  no_names <- fit
  names(no_names$fitted.values) <- NULL
  expect_error(ce(no_names), "aligned")
  fit$fitted.values <- rev(fit$fitted.values)
  expect_error(ce(fit), "aligned")
  fit$fitted.values <- rev(fit$fitted.values)
  fit$fitted.values[1] <- NA_real_
  expect_error(ce(fit), "finite probabilities")
  fit$fitted.values[1] <- 1.2
  expect_error(ce(fit), "finite probabilities")
  fit$fitted.values <- fit$fitted.values[-1]
  expect_error(ce(fit), "aligned")
})

test_that("mixed models include the fitted random effects", {
  skip_if_not_installed("lme4")
  d <- ce_rows()
  fit <- lme4::glmer(y ~ x + (1 | group), data = d, family = binomial())
  p <- predict(fit, type = "response", re.form = NULL)
  check_decisions(fit, d$y, p)
  expect_equal(ce(fit), 18/96)
  count <- lme4::glmer(y ~ x + (1 | group), data = d, family = poisson())
  expect_error(ce(count), "binomial")
})

test_that("forests use the named second class and out-of-bag votes", {
  skip_if_not_installed("randomForest")
  d <- ce_rows()
  set.seed(1234)
  for (lev in list(0:1, 1:0)) {
    d$label <- factor(d$y, levels = lev)
    fit <- randomForest::randomForest(label ~ x, data = d, ntree = 100, norm.votes = FALSE)
    event <- levels(d$label)[2L]
    p <- predict(fit, type = "prob")[, event]
    check_decisions(fit, as.integer(d$label == event), p)
    fit$votes <- fit$votes[, 2:1, drop = FALSE]
    check_decisions(fit, as.integer(d$label == event), p)
  }
  normalized <- randomForest::randomForest(label ~ x, data = d, ntree = 100)
  check_decisions(normalized, as.integer(d$label == "0"), predict(normalized, type = "prob")[, "0"])
  tied <- normalized
  tied$votes[,] <- 0.5
  expect_equal(ce(tied), mean(d$label == "0"))
  bad <- normalized
  bad$votes <- bad$votes[nrow(d):1, ]
  expect_error(ce(bad), "aligned")
  bad <- fit
  bad$oob.times[1] <- 0
  expect_error(ce(bad), "out-of-bag")
  bad <- fit
  bad$votes <- NULL
  expect_error(ce(bad), "out-of-bag")
  bad <- fit
  bad$votes[1, ] <- 0
  expect_error(ce(bad), "totals")
  expect_error(ce(randomForest::randomForest(group ~ x, data = d, ntree = 10)), "binary")
})

test_that("Bernoulli boosting uses the response scale at the final tree", {
  skip_if_not_installed("gbm")
  d <- ce_rows()
  set.seed(1234)
  fit <- gbm::gbm(y ~ x, data = d, distribution = "bernoulli", n.trees = 20,
                  n.cores = 1, verbose = FALSE)
  p <- predict(fit, newdata = d, n.trees = 20, type = "response")
  check_decisions(fit, d$y, p)
  bad <- fit
  bad$data$y[1] <- 2
  expect_error(ce(bad), "binary outcomes")
  bad <- fit
  bad$data <- NULL
  expect_error(ce(bad), "keep.data")
  bad <- fit
  bad$distribution$name <- "gaussian"
  expect_error(ce(bad), "Bernoulli")
  bad <- fit
  bad$nTrain <- 80
  expect_error(ce(bad), "training rows")
  bad <- fit
  bad$data$offset <- rep(1, nrow(d))
  expect_error(ce(bad), "offsets")
  bad <- fit
  bad$n.trees <- 10
  expect_error(ce(bad), "log odds")
})

test_that("classification trees use event probabilities and reject regression", {
  skip_if_not_installed("rpart")
  d <- ce_rows()
  d$label <- factor(d$y, levels = 1:0, labels = c("yes", "no"))
  fit <- rpart::rpart(label ~ x, data = d, method = "class", y = TRUE)
  p <- predict(fit, type = "prob")[, "no"]
  check_decisions(fit, as.integer(d$label == "no"), p)
  expect_equal(ce(fit), 42/96)
  fit$y <- NULL
  expect_error(ce(fit), "y = TRUE")
  expect_error(ce(rpart::rpart(y ~ x, data = d, method = "anova")), "binary")
  expect_error(ce(rpart::rpart(group ~ x, data = d, method = "class")), "binary")
})

test_that("ranking response scores preserves row identity for subsequent fitted CE", {
  d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
  rownames(d) <- paste0("row", seq_len(nrow(d)))
  fit <- glm(y ~ x, data = d, family = binomial())
  p <- predict(fit, type = "response")
  expect_equal(auc(d$y, p), 0.75)
  expect_identical(names(p), rownames(d))
  expect_identical(names(fit$fitted.values), rownames(d))
  expect_equal(ce(fit), 0.25)
})
