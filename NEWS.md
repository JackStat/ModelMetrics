# ModelMetrics (development version)

* `calibration_table()` compares forecasts with observed event rates in fixed
  probability bins. It also returns the expected calibration error and the
  observed-to-expected ratio. `modelMetrics()` and `binaryMetrics()` accept
  `ece`, `oe` and `details = "calibration"`, with or without groups.
* `mlogLoss()` accepts probability rows that sum to one within 1e-6. The
  earlier development limit of 1e-12 rejected single-precision
  predictions, including in `caret::mnLogLoss()`.
* Binary metrics ask for `event` when the order of two text labels depends
  on capitals or the locale, as with "Good" and "bad". The default could
  select a different event on another computer.
* `modelMetrics()` and `binaryMetrics()` return several metrics from one
  validated pass. Ask for scalars by name, and optionally for the confusion
  matrix, curves, gains, deciles or a table of cutoffs. Give
  `modelMetrics()` one column per class for `mauc`, `mlogLoss` and a table
  of class results. Use `group_by` to score each group separately, and
  `details = "overall"` to compare pooled values with group means.
  Undefined values are `NA` with a reason in `diagnostics`. Fitted-model
  reports are not supported yet.
* `mauc()` now names each one-vs-rest AUC by its class. The default
  remains the macro mean. Use `average = "prevalence"` to weight each
  area by its class share and `weights` to give cases different weights.
  Use `unname(result$auc)` for comparisons with unnamed vectors.
* `gains_table()` reports weighted depth, capture, event rates and lift
  at every score and by decile. Every tied group stays together, so the
  table shows both target and realized workload.
* `ranking_curves()` returns ROC and precision-recall points at complete
  score ties, the first maximum KS gap and its sign, and raw partial
  ROC area over a chosen false positive rate interval. Average precision
  and trapezoidal precision-recall area are reported separately.

* Vector `auc()` accepts the named option `sorted = TRUE` to check that
  retained scores are in ascending or descending order. An incorrect
  assertion raises an error. Use `direction` to specify which scores favor
  the event.
* Unweighted `auc()` and each class in `mauc()` can scan ordered scores,
  count repeated values or sort smaller ranges. A full sort handles
  unsuitable inputs and grid collisions. Exact ties receive half credit.
  Adjacent scores stay distinct even if data.table numeric rounding is
  enabled. Recompute rankings that varied across runs or relied on
  rounded scores. Round scores explicitly before evaluation if that
  is the intended rule.
* **Recompute binary Gini when event and non-event scores tie.** Earlier
  versions broke ties by row order. Four identical scores with labels
  `c(0, 0, 1, 1)` gave -1 and reversing the rows gave 1. Both now give 0.
  For binary outcomes, `gini()` and the new vector function `somers_d()`
  equal `2 * auc(y, score) - 1`. Somers' D measures score given outcome.
  Both vector calls accept named `weights`, `direction` and `sorted` options.
  Weighted AUC uses compensated sums over exact ties and rescales each
  class to keep pair products in range.
* The package no longer imports data.table.
* Fitted classification forests now accept named outcomes with an unnamed
  predictor matrix. When both sides have row names, their order must agree.

* Fitted metrics now share the retained outcomes and response-scale predictions
  described in `?fitted_metrics`. Recompute reports that used boosted log odds,
  unnamed class positions, misaligned rows or classification trees. Forests use
  out-of-bag predictions. Poisson counts cannot be scored as binary outcomes.
* Pass aligned vectors for custom evaluation options. Fitted methods reject
  unused arguments. Keep model frames for linear models and GLMs. Regression
  errors now support Gaussian GLMs and out-of-bag regression forests where
  the corresponding method is registered.
* `logLoss()` uses the observed class and a stable logarithm for small
  probabilities. Only binomial probabilities are clipped to
  [1e-15, 1 - 1e-15]. Poisson loss uses the original means, including zero
  and values above one. At a zero mean, a zero count contributes zero
  and a positive count contributes infinity. Recompute older reports that
  used clipped count means.
* Poisson mixed models use their conditional means for log loss. Bernoulli
  and Poisson boosting models use predictions on the response scale.
* Vector log loss accepts named `weights` and ignores zero-weight rows
  after validation. Fitted log-loss methods reject unused arguments.
  Pass aligned vectors for custom evaluation weights.
* Binary counts and rates now use the same strict cutoff as
  `confusionMatrix()`. A tie predicts the non-event. Use `inclusive = TRUE`
  to reproduce the earlier specificity, MCC and kappa decision rule.
  Use `direction = "lower"` for scores where smaller values indicate the event.
* Vector `ce()` still compares labels by default. Use `type = "probability"`
  or `type = "score"` to apply a cutoff. The matrix, binary rates and vector
  classification error accept nonnegative case weights.
* An undefined ratio now returns `NA_real_` with one warning. In particular,
  precision is undefined when there are no predicted positives. F1 is zero
  in this case if actual positives are present.
* In the 2.0 development branch, vector metrics require aligned inputs.
  Missing values now raise an error unless you specify `na_rm = TRUE`.
  Binary factors use their second level by default. Specify `event` for
  other encodings such as 1/2. Direct `ce()` compares factor labels.
* `mauc()` and `mlogLoss()` match labels to named columns. Recompute older
  results if column order differed from label order. For unnamed predictions,
  supply `classes` in column order. Include unused factor levels. Numeric
  labels match exactly. Use character codes to preserve printed distinctions.
  An absent class makes its AUC and the macro mean undefined. Other AUCs
  and the log loss remain available.
* Vector `auc()` and `brier()` now use supplied case weights. Vector `auc()`
  also accepts `direction = "lower"` when smaller scores indicate the event.
* Recalculate classification errors obtained with `ce(fit)` in CRAN
  1.2.2.2 and earlier development builds of 1.2.3.
  Fitted methods could compare outcomes with probabilities or log odds,
  and classification trees returned squared log error. The two-vector
  call still compares the supplied labels literally.
* Binary fits now use the second class (or 1) as the event and require
  an event probability strictly above 0.5. This uses conditional fits for
  mixed models, out-of-bag votes for random forests, all fitted trees for
  Bernoulli boosting and named probabilities for classification trees.
  These choices may differ from a model's cost-sensitive decisions.
* Calling `auc()` on fitted probabilities now preserves their row names so
  a later `ce(fit)` can still verify the alignment of predictions.
* Linear models, regression trees, grouped trials, nonbinary outcomes and
  unsupported model settings now fail explicitly. Pass aligned class labels
  to `ce(actual, predicted)` for other rules. For example, use
  `ce(y, as.integer(p > 0.8))` for binary 0/1 outcomes and response
  probabilities at a custom cutoff. See `?ce` for a runnable example.
* Added nine historical datasets with help pages and paper-based checks.
  Use `data(brier1950)` and `data(hanleyMcNeil1982)` to reproduce the
  rain forecast and CT rating examples in Reproducing the Classics.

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
