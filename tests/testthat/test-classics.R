# Compare the installed data and public functions with the published examples.
test_that("the historical examples load by name without their source packages", {
  sizes <- c(brier1950 = 10, millerNicely1955 = 36, boxCox1964 = 48,
             hanleyMcNeil1982 = 109, altmanBland1994 = 344, m3First2000 = 3003,
             fawcett2006 = 20, robin2011 = 55, chiccoJurman2020 = 600)
  for (name in names(sizes)) {
    e <- new.env(parent = emptyenv())
    utils::data(list = name, package = "ModelMetrics", envir = e)
    expect_true(is.data.frame(e[[name]]))
    expect_equal(nrow(e[[name]]), sizes[[name]])
    expect_false(anyNA(e[[name]]))
  }
})

test_that("Brier Table 1 and the constant forecast use two categories", {
  d <- brier1950
  expect_equal(which(d$rain == 1), 2:4)
  expect_equal(d$probability, c(.7, .9, .8, .4, .2, 0, 0, 0, 0, .1))
  rain <- brier(d$rain, d$probability)
  dry <- brier(1 - d$rain, 1 - d$probability)
  expect_equal(rain, .095)
  expect_equal(rain + dry, .19)
  expect_equal(2 * brier(d$rain, rep(.3, 10)), .42)
  expect_equal(2 * brier(d$rain, rep(.2, 10)), .44)
})

test_that("Miller and Nicely Table XVIII reproduces three articulation scores", {
  d <- millerNicely1955
  expect_equal(sum(d$count), 2000)
  accuracy <- function(groups) {
    1 - ce(rep(groups[d$spoken], d$count), rep(groups[d$heard], d$count))
  }
  expect_equal(accuracy(1:6), .441)
  expect_equal(accuracy(c(1, 2, 1, 3, 4, 4)), .683)
  expect_equal(accuracy(c(1, 1, 1, 2, 2, 2)), .9365)
})

test_that("Box and Cox Table 2 gives residual SS at power one", {
  fit <- stats::lm(time ~ poison + treatment, data = boxCox1964)
  rss <- nrow(boxCox1964) * mse(boxCox1964$time, stats::fitted(fit))
  expect_equal(round(rss, 4), 1.0509)
})

test_that("Hanley and McNeil Tables I and II agree with empirical AUC", {
  d <- hanleyMcNeil1982
  expect_equal(as.vector(table(d$abnormal, d$rating)),
               c(33, 3, 6, 2, 6, 2, 11, 11, 2, 33))
  differences <- outer(d$rating[d$abnormal == 1], d$rating[d$abnormal == 0], "-")
  expect_equal(sum(differences > 0), 2487)
  expect_equal(sum(differences == 0), 310)
  a <- auc(d$abnormal, d$rating)
  expect_equal(a, 2642 / (51 * 58), tolerance = 1e-12)
  expect_equal(round(a, 3), .893)
  expect_equal(auc(rev(d$abnormal), rev(d$rating)), a)
})

test_that("Altman and Bland's scan counts determine four conditional rates", {
  d <- altmanBland1994
  y <- d$actual
  p <- d$predicted
  expect_equal(confusionMatrix(y, p), matrix(c(54, 32, 27, 231), 2))
  expect_equal(sensitivity(y, p), 231 / 258)
  expect_equal(specificity(y, p), 54 / 86)
  expect_equal(ppv(y, p), 231 / 263)
  # Use the table fraction directly, since 54/81 is two thirds.
  expect_equal(npv(y, p), 54 / 81)
})

test_that("M3 Table 6 first-horizon symmetric MAPE agrees at printed precision", {
  d <- m3First2000
  expect_equal(anyDuplicated(d$series), 0L)
  smape <- function(f) {
    scale <- (d$actual + f) / 2
    100 * mae(d$actual / scale, f / scale)
  }
  expect_equal(round(smape(d$naive2), 1), 10.5)
  expect_equal(round(smape(d$theta), 1), 8.4)
})

test_that("Fawcett Figure 3 selects six cases including the score of 0.54", {
  d <- fawcett2006
  # The midpoint avoids relying on the package's equality rule.
  m <- confusionMatrix(d$actual, d$score, .535)
  expect_equal(m, matrix(c(9, 1, 5, 5), 2))
  expect_equal(1 - ce(d$actual, as.numeric(d$score >= .54)), .70)
  expect_equal(auc(d$actual, d$score), .68)
})

test_that("Robin et al. Figure 1 cutoff is recovered on the public subset", {
  # The 113-row public subset and the 141-patient study are distinct.
  for (key in c("wfns", "s100b")) {
    d <- robin2011[robin2011$marker == key, ]
    expect_equal(c(sum(d$good), sum(d$poor)), c(72, 41))
    y <- rep(0:1, c(72, 41))
    x <- c(rep(d$score, d$good), rep(d$score, d$poor))
    # Full AUCs computed independently by pROC 1.19.0.1, not paper pAUCs.
    reference <- if (key == "wfns") .8236789 else .7313686
    expect_equal(round(auc(y, x), 7), reference)
    if (key == "wfns") {
      cuts <- seq(.5, 5.5, 1)
      spec <- vapply(cuts, function(k) specificity(y, x, k), numeric(1))
      sens <- vapply(cuts, function(k) sensitivity(y, x, k), numeric(1))
      eligible <- which(spec >= .9)
      expect_equal(cuts[eligible[which.max((spec + sens)[eligible])]], 4.5)
    }
  }
})

test_that("Chicco and Jurman Table 4 agrees for all six class balances", {
  expected <- rbind(A1 = c(.90, .95, -.03), A2 = c(.24, .12, -.24),
                    B1 = c(.52, .66, .07), B2 = c(.56, .31, .17),
                    C1 = c(.10, .17, -.19), C2 = c(.90, .29, .31))
  for (key in rownames(expected)) {
    d <- chiccoJurman2020[chiccoJurman2020$scenario == key, ]
    result <- with(d, c(1 - ce(actual, predicted), f1Score(actual, predicted),
                        mcc(actual, predicted, .5)))
    expect_equal(round(result, 2), expected[key, ])
  }
})
