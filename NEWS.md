# ModelMetrics (development version)

The article "Moving from 1.x to 2.0" shows the old and the new result for each
change below. New articles cover getting started, choosing a metric, ties in the
AUC, calibration and rare events.

## Results to recalculate

* **Classification error from a fitted model.** `ce(fit)` in CRAN 1.2.2.2 and
  earlier builds of 1.2.3 could compare the outcomes with probabilities or log
  odds, and for classification trees it returned a squared log error. It now
  predicts the second class (or 1) when its probability is above 0.5. Calling
  `ce()` with two vectors still compares them as labels.
* **Gini with tied scores.** When events and non-events had the same score,
  `gini()` used to depend on the order of the rows. Four identical scores with
  labels `c(0, 0, 1, 1)` gave -1, and reversing the rows gave 1. Both now give 0.
* **AUC that changed between runs or relied on rounding.** Only scores that are
  exactly equal now count as ties, even if numeric rounding is turned on in
  data.table. If you want nearby scores to tie, round them first.
* **Multiclass results where the columns were in a different order from the
  labels.** `mauc()` and `mlogLoss()` now match columns by name.
* **Poisson log loss.** Older versions clipped the predicted means. `logLoss()`
  now uses them as they are, including zero and values above one. If the mean is
  zero, a count of zero has no loss and any other count has infinite loss.
* **Other metrics from fitted models.** Recalculate results from boosted models
  that were scored on log odds, from classification trees, and from any fit where
  class columns or rows may have been misaligned. Random forests now use
  out-of-bag predictions, and Poisson counts can't be scored as binary outcomes.

## New functions and data

* `modelMetrics()` and `binaryMetrics()` calculate several metrics in one call and
  check the data only once. Name the metrics you want. You can also ask for the
  confusion matrix, curves, gains, deciles or a table of cutoffs. For multiclass
  predictions, give `modelMetrics()` one column per class to get `mauc`,
  `mlogLoss` and a table of results by class. Use `group_by` to score each group
  separately, and `details = "overall"` to compare the pooled value with the means
  over the groups. Undefined values are `NA`, with the reason in `diagnostics`
  instead of a warning. Reports from a fitted model aren't supported yet.
* `calibration_table()` compares predicted probabilities with the event rate in
  fixed bins. It also returns the expected calibration error and the ratio of
  observed to expected events. In a report, ask for `ece`, `oe` or
  `details = "calibration"`, with or without groups.
* `mauc()` can weight the average by how common each class is, with
  `average = "prevalence"`. The default is still the plain average. The `auc`
  values in the result are now named by class, so use `unname(result$auc)` if you
  compare them with an unnamed vector.
* `ranking_curves()` returns the points of the ROC and precision-recall curves,
  the KS statistic with its sign and threshold, and the partial ROC area for a
  range of false positive rates. Average precision and the trapezoidal
  precision-recall area are reported separately.
* `gains_table()` reports depth, capture, event rate and lift at every score and
  by decile, with optional weights. Tied scores stay together, so the table shows
  both the target depth and the depth you actually get.
* Nine more metrics at a cutoff: `accuracy()`, `balancedAccuracy()`, `fpr()`,
  `fnr()`, `youdenJ()`, `jaccard()`, `lrPlus()`, `lrMinus()` and
  `diagnosticOdds()`. See `?threshold_diagnostics`.
* `somers_d()` gives Somers' D of the score given the outcome. For binary
  outcomes it equals `gini()` and `2 * auc(y, score) - 1`.
* Nine historical datasets, with help pages and checks against the original
  papers. For example, `data(brier1950)` has Brier's rain forecasts and
  `data(hanleyMcNeil1982)` has a set of CT image ratings.

## Cutoffs and undefined results

* All binary metrics that take a cutoff now use the same rule as
  `confusionMatrix()`. A score equal to the cutoff predicts the non-event. Use
  `inclusive = TRUE` for the rule that specificity, MCC and kappa used before, and
  `direction = "lower"` if smaller scores indicate the event.
* `ce()` can apply a cutoff for you. Set `type = "probability"` or
  `type = "score"`.
* A rate with a zero denominator returns `NA_real_` and one warning. Precision is
  undefined if nothing is predicted positive. In that case F1 is zero as long as
  there are some actual positives. F1 is also zero if there are false alarms but no
  actual positives. That was `NaN` before.

## Inputs

* Outcomes and predictions must have the same length. Missing values cause an
  error unless you set `na_rm = TRUE`.
* Matrices with one column, time series and labelled numbers count as vectors, as
  before. Dates, times and `integer64` values are an error. Convert them with
  `as.numeric()` first.
* For a factor with two levels, the second level is the event. Use `event` to
  choose another, or for codes such as 1 and 2. `ce()` compares factors by label.
* Binary metrics ask for `event` if the order of two text labels depends on
  capitals or the locale, as with "Good" and "bad". Otherwise the same code could
  pick a different event on another computer.
* Vector calls accept nonnegative case `weights`. Rows with zero weight are still checked but don't affect the result.
* Vector calls to `auc()` and `gini()` also accept `direction = "lower"`, and
  `sorted = TRUE` to check that the scores are in order. Scores can be ascending or
  descending, and anything else is an error. `sorted` doesn't affect which scores
  favor the event.
* `mauc()` and `mlogLoss()` need `classes`, in column order, if the predictions have
  no column names. Include unused factor levels. Numeric labels must match exactly,
  so use text labels for codes such as "01". If a class is absent, its AUC and the
  average are undefined, and the other AUCs and the log loss are still returned.
* For `mlogLoss()`, the probabilities in each row must sum to one within 1e-6.
  Earlier development builds used 1e-12, which rejected single-precision
  predictions, including in `caret::mnLogLoss()`.

## Fitted models

* `?fitted_metrics` lists the supported models and metrics and explains which
  predictions are used. Fitted methods take only the model. To use weights, a
  different cutoff or new data, pass vectors instead, for example
  `ce(y, as.integer(p > 0.8))`.
* Mixed models use predictions that include the fitted random effects, random
  forests use out-of-bag votes, and boosted models use all the fitted trees on the
  response scale. Classification trees use the probability in the event's named
  column. These rules can give different decisions from a model fitted with unequal
  misclassification costs.
* Gaussian GLMs and regression forests now work with the regression errors that
  have a method for them.
* Linear models and GLMs need to keep their model frame. Linear models, regression
  trees, grouped trials and outcomes with more than two classes give an error in
  `ce(fit)`, as do unsupported model settings.
* Classification forests accept named outcomes with an unnamed predictor matrix.
  If both have row names, the order must agree.
* `auc()` no longer removes the names from a model's fitted values, which a later
  `ce(fit)` needs to check the row order.

## Speed and dependencies

* `auc()`, and each class in `mauc()`, can skip the full sort when the scores are
  already in order, have many repeated values or can be split into ranges. The
  result is the same as with a full sort.
* The median of 42 benchmarked calls is 11 times as fast as in 1.2.2.2 at one
  million rows, and most need less memory. The simplest ones take up to 0.01 ms longer on small data,
  because the inputs are checked first. See the article "Where ModelMetrics saves
  time".
* `logLoss()` uses a more accurate logarithm for small probabilities. Only
  binomial probabilities are clipped, to [1e-15, 1 - 1e-15].
* Every metric now checks and adds up the data in small blocks, which modern
  processors handle quickly. Curves, gains and cutoff tables no longer copy the
  data first, and reports with many cutoffs don't sort it. The last digit of a
  result can change.
* `modelMetrics()` and `binaryMetrics()` have a `threads` argument for reports
  with `group_by` or class columns. It defaults to 1, and the result is the same
  for any number of threads.
* The package no longer imports data.table.

# ModelMetrics 1.2.0

* added kappa statistic
* added s3 methods for `glm`, `lm`, `randomForest`, `merMod`, and `glmerMod`
* sped up `auc` with `data.table::frankv`
* added `gini`

# ModelMetrics 1.1.0

* added Matthews correlation coefficient (`mcc`)
* added multiclass auc (`mauc` )
* lots more tests
* fixed bug when rank ties were present in `auc` (#10)
* added code to handle different classes in functions


# ModelMetrics 1.0.0
* Initializing package with basic metric functions
