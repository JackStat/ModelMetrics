# ModelMetrics

[Package checks and coverage](https://github.com/JackStat/ModelMetrics/actions) · [CRAN](https://cran.r-project.org/package=ModelMetrics) · [Release notes](NEWS.md)

ModelMetrics is an R package for measuring how good a model's predictions are.
It covers binary and multiclass classification, predicted probabilities, counts
and numeric forecasts. Most of the calculations run in C++ through Rcpp.

## Install

Install the [CRAN release](https://cran.r-project.org/package=ModelMetrics) with

```r
install.packages("ModelMetrics")
```

This page describes the development version, which has functions and options
that aren't on CRAN yet. You can install it from GitHub with
[remotes](https://remotes.r-lib.org/). You will need a C++ compiler.

```r
# install.packages("remotes")  # Run once if needed
remotes::install_github("JackStat/ModelMetrics", ref = "codex/integration")
```

## A quick example

A model has given each of eight customers a probability of renewing. In the
outcomes, 1 means the customer renewed. Outcomes and predictions need to be in
the same order.

```r
library(ModelMetrics)

renewed <- c(0, 0, 0, 1, 0, 1, 1, 1)
p <- rep(c(0.25, 0.75), each = 4)

auc(renewed, p)                     # 0.75
brier(renewed, p)                   # 0.1875
ce(renewed, as.integer(p > 0.5))    # 0.25
```

- `auc()` looks at ranking. Of the 16 ways to pair a customer who renewed with
  one who didn't, the model gets 12 right, counting each tie as half.
- `brier()` is the average squared difference between the probabilities and the
  outcomes. Lower is better.
- `ce()` is the share of wrong decisions. With a cutoff of 0.5, the model misses
  the renewal in row 4 and wrongly predicts one in row 5, so 2 out of 8 are wrong.

If you raise the cutoff to 0.8, the model predicts no renewals and half the
decisions are wrong. AUC and the Brier score don't change, because they don't
use a cutoff.

```r
ce(renewed, as.integer(p > 0.8))    # 0.5
confusionMatrix(renewed, p, cutoff = 0.5)
#      [,1] [,2]
# [1,]    3    1
# [2,]    1    3
```

Predicted classes are in the rows of the matrix and observed classes are in the
columns, with class 0 first.

By default `ce()` compares two vectors of labels. Set `type = "probability"` to
have it apply the cutoff for you. In all of the functions that take a cutoff, a
score equal to the cutoff counts as negative unless you set `inclusive = TRUE`.
If a rate can't be calculated, for example precision when nothing is predicted
positive, you get `NA` and a warning.

```r
ce(renewed, p, type = "probability", cutoff = 0.8)  # 0.5
specificity(0:1, c(.5, .9), cutoff = .5)                    # 1
specificity(0:1, c(.5, .9), cutoff = .5, inclusive = TRUE)  # 0
```

## Functions

| To measure | Use | With |
| --- | --- | --- |
| Binary ranking | `auc()`, `gini()`, `somers_d()`, `ranking_curves()`, `gains_table()` | Binary outcomes and scores, higher for more likely events |
| Probability accuracy | `brier()`, `logLoss()` | Binary outcomes and event probabilities |
| Calibration | `calibration_table()` | Binary outcomes, event probabilities and, if you like, your own bin edges |
| Count forecasts | `logLoss(..., distribution = "poisson")` | Counts and predicted means |
| Classification error | `ce()` | Two vectors of labels, or outcomes and probabilities with `type = "probability"` |
| Performance at a cutoff | `confusionMatrix()`, `precision()`, `recall()`, `specificity()`, `npv()` | Binary outcomes, scores and a cutoff |
| Combined measures at a cutoff | `f1Score()`, `fScore()`, `mcc()`, `kappa()` | Binary outcomes, scores and a cutoff |
| Other rates at a cutoff | `accuracy()`, `balancedAccuracy()`, `fpr()`, `fnr()`, `youdenJ()`, `jaccard()`, `lrPlus()`, `lrMinus()`, `diagnosticOdds()` | Binary outcomes, scores and a cutoff |
| Multiclass predictions | `mauc()`, `mlogLoss()` | Class labels and a matrix with one named column per class |
| Several metrics at once | `modelMetrics()`, `binaryMetrics()` | Binary outcomes with one score vector, or class labels with one named column per class for `modelMetrics()` |
| Regression error | `mae()`, `mse()`, `rmse()`, `msle()`, `rmsle()` | Observed and predicted values, zero or above for `msle()` and `rmsle()` |

Here a demand forecast is off by zero, one and two units. The mean absolute
error is one unit. RMSE is higher because it gives more weight to the larger miss.

```r
sales <- c(10, 12, 14)
forecast <- c(10, 11, 16)

mae(sales, forecast)                # 1
round(rmse(sales, forecast), 3)     # 1.291
```

## Report several metrics together

`modelMetrics()` checks the rows once and returns the metrics you name. The
outcomes and probabilities in these examples are made up.

```r
late <- c(0, 1, 0, 1)
risk <- c(.1, .5, .5, .9)
report <- modelMetrics(late, risk, c("auc", "recall", "brier"),
                       type = "probability", thresholds = c(.5, .2))
report$summary             # AUC 0.875, recall 0.5, Brier score 0.13
report$details$thresholds  # recall rises to 1 at the 0.2 cutoff
```

If a metric is undefined, its value is `NA`. Reports don't give a warning, so look
in `report$diagnostics$undefined` for the reason.

For more than two classes, give it one named column per class. Ask for
`"by_class"` to see the AUC of each class as well as the average.

```r
queue <- c("a", "a", "b", "c")
chance <- cbind(a = c(.7, .3, .2, .4), b = c(.2, .5, .6, .2), c = c(.1, .2, .2, .4))
report <- modelMetrics(queue, chance, c("mauc", "mlogLoss"),
                       type = "probability", details = "by_class")
report$summary           # mauc 0.917, mlogLoss 0.747
report$details$by_class  # AUC 0.75 for a, 1 for b and c
```

Use `group_by` to score each group separately. In this made-up example the scores
rank the loans perfectly within each vintage. The score levels differ between the
vintages, so the pooled AUC is lower.

```r
loans <- data.frame(default = c(0, 1, 0, 1), score = c(.1, .2, .8, .9),
                    vintage = c("A", "A", "B", "B"))
report <- modelMetrics(loans$default, loans$score, "auc",
                       group_by = loans["vintage"], details = "overall")
report$summary          # AUC 1 in each vintage
report$details$overall  # pooled 0.75, mean of the vintages 1
```

To see whether the probabilities match what happened, ask for `ece`, `oe` or the
`"calibration"` table. These four loans fall into two bins with one default each.
The low probabilities are too low and the high ones are too high.

```r
defaulted <- c(0, 1, 0, 1)
chance <- c(.1, .3, .8, 1)
report <- modelMetrics(defaulted, chance, c("ece", "oe"), type = "probability",
                       details = "calibration", bins = c(0, .5, 1))
report$summary              # calibration error 0.35, observed over expected 0.91
report$details$calibration  # mean predictions 0.2 and 0.9, event rate 0.5 in both
```

`calibration_table()` gives you the same bins and both numbers without a report.

## Missing values, event labels and weights

Missing values cause an error unless you set `na_rm = TRUE`, which drops any row
with a missing outcome, prediction or weight. If the outcome is a factor, its
second level is the event. Use `event` to choose a different one, and make sure
the scores are for that event. Text labels such as `"Good"` and `"bad"` always
need it, because their sorted order depends on the locale.

```r
outcome <- factor(c("yes", "no", "yes"), levels = c("yes", "no"))
auc(outcome, c(.9, .2, NA), event = "yes", na_rm = TRUE)  # 1
brier(outcome, c(.9, .2, .7), event = "yes", weights = c(1, 2, 1))  # 0.045
```

For count forecasts, ask for the Poisson loss. The predicted means can be above
one. If the predicted mean is zero and the count isn't, the loss is infinite,
unless that row has zero weight.

```r
round(logLoss(5, 5, distribution = "poisson"), 6)  # 1.740302
logLoss(c(2, 5), c(0, 5), "poisson", weights = c(0, 1))  # 1.740302
```

For multiclass predictions, `mauc()` and `mlogLoss()` match column names to the
labels, and the match has to be exact. If the matrix has no column names, pass
them in order with `classes`. For `mlogLoss()`, the probabilities in each row
must sum to one within `1e-6`. If a class doesn't occur in the data you are
scoring, keep its factor level and its column.

`mauc()` returns an AUC for each class and their average. Use
`average = "prevalence"` if common classes should count for more. If the AUC for
any class is undefined, so is the average.

```r
truth <- factor(c("a", "b"))
scores <- cbind(b = c(.2, .9), a = c(.8, .1))
mauc(truth, scores)$mauc             # 1
round(mlogLoss(truth, scores), 3)   # 0.164
mlogLoss(truth, unname(scores), classes = c("b", "a"))  # 0.164252

window_truth <- factor(truth, levels = c("a", "b", "c"))
by_class <- mauc(window_truth, cbind(scores, c = 0))  # warns about c
by_class$auc                                         # a = 1, b = 1, c = NA
by_class$mauc                                        # NA
```

## Fitted models

You can pass some models straight to a metric, as in `auc(fit)`. This works for
`glm`, `lm`, `glmerMod`, `randomForest`, `gbm` and `rpart` fits, though not every
metric supports every model. `?ModelMetrics::fitted_metrics` has the full table.
The result describes the training data, or the out-of-bag predictions for a
random forest, and every row counts once even if the model was fitted with
weights. To evaluate a model on new data, call `predict()` yourself and pass the
outcomes and predictions.

## Results that change from 1.x

- **`ce(fit)` could be wrong** in CRAN 1.2.2.2 and earlier development builds, so
  recalculate any results you got that way. The development version predicts the
  event when its probability is above 0.5. The
  [pharma article](vignettes/articles/pharma.Rmd) has an example.
- **`gini()` depended on row order** when an event and a non-event had the same
  score. Tied pairs now count as zero, and the result is always
  `2 * auc(y, p) - 1`. `somers_d()` gives the same number.
- **`mauc()` and `mlogLoss()`** now match columns by name instead of position.
- **Poisson `logLoss()`** no longer clips predicted means above one.
- **All binary metrics with a cutoff** now treat a score equal to the cutoff the
  same way. Before, some counted it as positive and others as negative.

[Moving from 1.x to 2.0](vignettes/articles/migration.Rmd) has the old and the new
result for every change. The [release notes](NEWS.md) list the new functions too, and
the [numerical review](tools/mm-49/README.md) records how 1.x behaved.

## Articles

- [Getting started](vignettes/articles/start.Rmd) fits a small model, scores held-out rows, and gets a report for all rows and for each group.
- [Which metric should I use?](vignettes/articles/choosing.Rmd) has every function in one table.
- [What AUC counts](vignettes/articles/auc-pairs.Rmd) lists every pair in a small example and shows why a tie counts half.
- [A good ranking isn’t a good probability](vignettes/articles/calibration.Rmd) has two models with the same AUC and different probabilities.
- [Why accuracy misleads on rare events](vignettes/articles/rare-events.Rmd) compares a fraud model with a rule that never flags anything.
- [Reproducing the Classics](vignettes/articles/classics.Rmd) recalculates results from nine published studies. The data come with the development version.
- [Fraud review](vignettes/articles/fraud.Rmd) works out how many alerts to review when each review costs money.
- [Demand forecasting](vignettes/articles/retail.Rmd) has two forecasts that swap places depending on how you measure error.
- [Benchmarks](vignettes/articles/performance.Rmd) compares the speed and memory use of the development version with 1.x and other packages.

To build the documentation site yourself, see the [site build instructions](tools/site/README.md).

## Report a problem

Search [open and closed issues](https://github.com/JackStat/ModelMetrics/issues)
before opening a new one. For a wrong result or a crash, please include a small
example with made-up data, what you expected, what you got, the package version
and the relevant parts of `sessionInfo()`. For a classification metric, say which
class is the event, whether the predictions are scores or probabilities, and what
cutoff you used. Check the output for personal information, file paths and
passwords before you post it.

If the report involves anything confidential, don't open a public issue. Run
`maintainer("ModelMetrics")` in R to get the maintainer's email address, send a
short description and ask how to share the details.

Maintained by Tyler Hunt. Licensed under GPL version 2 or later.

[![CRAN downloads](https://cranlogs.r-pkg.org/badges/ModelMetrics)](https://cran.r-project.org/package=ModelMetrics)
