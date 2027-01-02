# ModelMetrics

[Package checks and coverage](https://github.com/JackStat/ModelMetrics/actions) · [CRAN](https://cran.r-project.org/package=ModelMetrics) · [Release notes](NEWS.md)

ModelMetrics is an R package for evaluating classification and regression
models. Give it observed outcomes and predictions to measure how well a model
ranks cases, estimates probabilities, makes decisions or predicts a numeric
value. Many of the calculations run in C++ through Rcpp.

## Install

Install the [CRAN release](https://cran.r-project.org/package=ModelMetrics) in R.

```r
install.packages("ModelMetrics")
```

To try the development version documented here, install from the integration
branch with [remotes](https://remotes.r-lib.org/). Building from source requires
a C++ toolchain.

```r
# install.packages("remotes")  # Run once if needed
remotes::install_github("JackStat/ModelMetrics", ref = "codex/integration")
```

## One set of predictions, three questions

Suppose a model assigns each of eight customers a probability of renewing.
A renewal is coded as 1. Keep the predictions in the same row order as the
observed outcomes.

```r
library(ModelMetrics)

renewed <- c(0, 0, 0, 1, 0, 1, 1, 1)
p <- rep(c(0.25, 0.75), each = 4)

auc(renewed, p)                     # 0.75
brier(renewed, p)                   # 0.1875
ce(renewed, as.integer(p > 0.5))    # 0.25
```

- **Ranking.** AUC gives the model credit for ranking a customer who renewed
  above one who did not. With half credit for ties, the model scores 12 out of
  16 possible pairs.
- **Probability accuracy.** The Brier score is the mean squared difference
  between each probability and its outcome. Lower scores are better.
- **Decisions.** With a cutoff of 0.5, the model misses the renewal in row 4
  and predicts a renewal incorrectly in row 5. Two mistakes in eight give a
  classification error of 25%.

Raising the cutoff to 0.8 predicts no renewals and doubles the error to 50%.
The ranking and probabilities stay the same.

```r
ce(renewed, as.integer(p > 0.8))    # 0.5
confusionMatrix(renewed, p, cutoff = 0.5)
#      [,1] [,2]
# [1,]    3    1
# [2,]    1    3
```

The matrix has predicted classes in rows and observed classes in columns,
with class 0 first on both axes. The two-vector form of `ce()` compares labels
directly. In the development build, `type = "probability"` applies the
cutoff for you. A score exactly at the cutoff counts as negative by default
across the binary decision metrics. Use `inclusive = TRUE` to count it as
positive. An undefined rate returns `NA` with a warning.

```r
ce(renewed, p, type = "probability", cutoff = 0.8)  # 0.5
specificity(0:1, c(.5, .9), cutoff = .5)                    # 1
specificity(0:1, c(.5, .9), cutoff = .5, inclusive = TRUE)  # 0
```

## Choose a metric

| What do you want to measure? | Functions | What to supply |
| --- | --- | --- |
| Binary ranking | `auc()`, `gini()`, `somers_d()`, `ranking_curves()`, `gains_table()` | Binary outcomes and scores that increase with event likelihood |
| Probability accuracy | `brier()`, `logLoss()` | Binary outcomes and event probabilities |
| Calibration | `calibration_table()` | Binary outcomes, event probabilities and optional bin edges |
| Count forecasts | `logLoss(..., distribution = "poisson")` | Nonnegative integer counts and predicted means |
| Classification error | `ce()` | Comparable labels or probabilities with `type = "probability"` |
| Performance at a cutoff | `confusionMatrix()`, `precision()`, `recall()`, `specificity()`, `npv()` | Binary outcomes, scores and a cutoff |
| Balance and agreement | `f1Score()`, `fScore()`, `mcc()`, `kappa()` | Binary outcomes, scores and a cutoff |
| Multiclass predictions | `mauc()`, `mlogLoss()` | Class labels and named score columns for AUC or named probability columns for loss |
| Several metrics at once | `modelMetrics()`, `binaryMetrics()` | Binary outcomes with one score vector, or class labels with one named column per class for `modelMetrics()` |
| Regression error | `mae()`, `mse()`, `rmse()`, `msle()`, `rmsle()` | Observed and predicted values. Use nonnegative values for log-scale errors. |

For example, a demand forecast misses by zero, one and two units. Its mean
absolute error is one unit. RMSE gives the two-unit miss more weight.

```r
sales <- c(10, 12, 14)
forecast <- c(10, 11, 16)

mae(sales, forecast)                # 1
round(rmse(sales, forecast), 3)     # 1.291
```

## Report several metrics together

Use `modelMetrics()` to check the rows once and return the metrics you name.
This example uses made-up outcomes and probabilities.

```r
late <- c(0, 1, 0, 1)
risk <- c(.1, .5, .5, .9)
report <- modelMetrics(late, risk, c("auc", "recall", "brier"),
                       type = "probability", thresholds = c(.5, .2))
report$summary             # AUC 0.875, recall 0.5, Brier score 0.13
report$details$thresholds  # recall rises to 1 at the 0.2 cutoff
```

An undefined metric is `NA`, and `report$diagnostics$undefined` gives the
reason.

For more than two classes, supply one named column per class. Ask for
`"by_class"` to see each class beside the average.

```r
queue <- c("a", "a", "b", "c")
chance <- cbind(a = c(.7, .3, .2, .4), b = c(.2, .5, .6, .2), c = c(.1, .2, .2, .4))
report <- modelMetrics(queue, chance, c("mauc", "mlogLoss"),
                       type = "probability", details = "by_class")
report$summary           # mauc 0.917, mlogLoss 0.747
report$details$by_class  # AUC 0.75 for a, 1 for b and c
```

Use `group_by` to score each group separately. In this example every vintage
ranks its loans perfectly, but the vintages have different score levels, so
the pooled AUC is lower than either one.

```r
loans <- data.frame(default = c(0, 1, 0, 1), score = c(.1, .2, .8, .9),
                    vintage = c("A", "A", "B", "B"))
report <- modelMetrics(loans$default, loans$score, "auc",
                       group_by = loans["vintage"], details = "overall")
report$summary          # AUC 1 in each vintage
report$details$overall  # pooled 0.75, mean of the vintages 1
```

Ask for `ece`, `oe` or the `"calibration"` table to compare forecasts with what
happened. These four loans fall into two bins. Each bin has one default, so the
low forecasts are too low and the high ones too high.

```r
defaulted <- c(0, 1, 0, 1)
chance <- c(.1, .3, .8, 1)
report <- modelMetrics(defaulted, chance, c("ece", "oe"), type = "probability",
                       details = "calibration", bins = c(0, .5, 1))
report$summary              # calibration error 0.35, observed over expected 0.91
report$details$calibration  # mean forecasts 0.2 and 0.9, event rate 0.5 in both
```

`calibration_table()` returns the same bins and both numbers on their own.

## Working with development inputs

Keep outcomes, predictions and any weights in the same row order. Missing
values raise an error by default. Use `na_rm = TRUE` to drop incomplete rows
together. For binary factors the second level is the default event. Use
`event` to select another label and supply scores for that event. Text
labels such as `"Good"` and `"bad"` always need it, because their sorted
order depends on the locale.

```r
outcome <- factor(c("yes", "no", "yes"), levels = c("yes", "no"))
auc(outcome, c(.9, .2, NA), event = "yes", na_rm = TRUE)  # 1
brier(outcome, c(.9, .2, .7), event = "yes", weights = c(1, 2, 1))  # 0.045
```

For count forecasts, choose Poisson loss explicitly. A mean can exceed one.
A positive count at a zero mean has infinite loss unless its weight is zero.
For either distribution, `weights` sets the contribution of each row to the
mean loss.

```r
round(logLoss(5, 5, distribution = "poisson"), 6)  # 1.740302
logLoss(c(2, 5), c(0, 5), "poisson", weights = c(0, 1))  # 1.740302
```

For multiclass predictions, name every column or pass `classes` for an
unnamed matrix. Both functions match named columns to labels. Each
probability row for `mlogLoss()` must sum to one within `1e-6`. Labels
must match exactly. For a reporting period that omits a class, keep its
factor level and prediction column. `mauc()` names the class areas and
averages them equally by default. Use `average = "prevalence"` to weight
them by class frequency. Optional case `weights` affect each binary AUC
and the class shares. An undefined class makes either average undefined.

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

## Fitted models and version differences

See `?ModelMetrics::fitted_metrics` for supported metrics, model families and
prediction sources across six fitted model classes. Each retained row counts
once, regardless of the weights used to train the model.
For held-out evaluation, predict on the test rows and pass aligned outcomes
and predictions explicitly.

**Recalculate fitted classification errors from CRAN 1.2.2.2 and earlier
development builds.** Those versions could return an incorrect `ce(fit)`.
The development version uses an event probability strictly above 0.5 for
supported binary `glm`, `glmerMod`, `randomForest`, `gbm` and `rpart` fits.
These are training or out-of-bag estimates. See the [release notes](NEWS.md)
for details and the [worked example](vignettes/articles/pharma.Rmd) for an
independent check.

The [numerical review](tools/mm-49/README.md) records earlier 1.x behavior.
The development build matches named multiclass columns and accepts Poisson
means above one. Binary decisions use one cutoff rule.
Binary Gini and Somers’ D of score given outcome both equal
`2 * auc(renewed, p) - 1`. Recompute earlier Gini estimates if events and
non-events shared scores. Tied pairs now contribute zero net advantage
regardless of row order. Use `weights` for case weights and
`direction = "lower"` when smaller scores favor the event.

## Examples and performance

- [Reproducing the Classics](vignettes/articles/classics.Rmd) uses nine historical datasets included in the development build. Try `data(brier1950)` and `with(brier1950, brier(rain, probability))` to recover the binary score of 0.095.
- [Getting started](vignettes/articles/start.Rmd) walks through a fitted model and held-out predictions.
- [Fraud review](vignettes/articles/fraud.Rmd) compares precision and recall when review capacity is limited.
- [Demand forecasting](vignettes/articles/retail.Rmd) shows how the choice of error measure changes which forecast wins.
- [AUC benchmarks](vignettes/articles/performance.Rmd) compare installed versions with an experimental prototype on one machine. The prototype timings do not describe the public `auc()` function.
- [Site build instructions](tools/site/README.md) explain how to generate the interactive guides and standalone preview locally.

## Report a problem

Search [open and closed issues](https://github.com/JackStat/ModelMetrics/issues)
before filing a report. For a wrong result or crash, include a small example
with invented data, your expected and actual results, the package version
and relevant details from `sessionInfo()`. For classification, identify the
event class, prediction scale and cutoff. Remove personal information, local
paths and credentials from any output you share.

**For sensitive reports**, run `maintainer("ModelMetrics")` in R and email
the maintainer privately with a short description. Ask how to share details
safely. Keep confidential data, customer records and private correspondence
out of public issues.

Maintained by Tyler Hunt. Licensed under GPL version 2 or later.

[![CRAN downloads](https://cranlogs.r-pkg.org/badges/ModelMetrics)](https://cran.r-project.org/package=ModelMetrics)
