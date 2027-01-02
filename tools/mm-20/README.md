# MM-20 · Combined reports

[Function help](../../man/modelMetrics.Rd) · [Binary tests](../../tests/testthat/test-combined.R) ·
[Multiclass tests](../../tests/testthat/test-combined-multiclass.R) ·
[Independent review](verify.R) · [Installed results](evidence.txt) · [Contract](../mm-02/README.md)

**Proposed for statistical and maintainer review.** The maintainer approved the
[input rules](../mm-02/README.md#maintainer-sign-off) used here. Treat the
names, defaults and return shape of these reports as open.

## One call

```r
y <- c(0, 1, 0, 1)
p <- c(.1, .5, .5, .9)
z <- ModelMetrics::modelMetrics(y, p, c("auc", "ce", "brier", "gini"),
                                type = "probability", thresholds = c(.95, .2),
                                details = "confusion")
z$summary                 # AUC 0.875, CE 0.25, Brier 0.13, Gini 0.75
z$details$confusion       # TN 2, FN 1, FP 0, TP 1
z$details$thresholds      # CE 0.5 at 0.95, then 0.25 at 0.2
z$diagnostics$undefined   # no rows
```

Three of the four event and non-event pairs win and one ties, so AUC is
3.5 / 4. Only 0.9 clears a strict 0.5. The squared errors are 0.01, 0.25,
0.25 and 0.01.

## Class columns

`modelMetrics()` reads the shape of `predicted`. A vector gives a binary
report. A matrix or data frame with one column per class gives a multiclass
report.

```r
y <- c("a", "a", "b", "c")
p <- cbind(a = c(.7, .3, .2, .4), b = c(.2, .5, .6, .2), c = c(.1, .2, .2, .4))
z <- ModelMetrics::modelMetrics(y, p, c("mauc", "mlogLoss"), type = "probability",
                                details = "by_class")
z$summary                 # mauc 11/12, mlogLoss 0.747
z$details$by_class        # AUC 3/4 for a, 1 for b and c
```

Class a wins three of its four pairs. The observed-class probabilities are
0.7, 0.3, 0.6 and 0.4, so the loss is −log(0.0504) / 4. With
`average = "prevalence"`, `mauc` is (2 × 3/4 + 1 + 1) / 4 = 0.875.

## Return shape

| Element | Contents |
| --- | --- |
| `summary` | One row with `n_input`, `n_retained`, `weight_sum`, then each scalar in request order under its public name |
| `details` | Only the requested tables, in request order, with `thresholds` last. Each matches the separate function. Multiclass reports have `by_class`, with the label, retained rows, retained weight and AUC of each class. |
| `diagnostics$rows` | Input, retained and dropped rows and retained weight |
| `diagnostics$undefined` | Table, row, metric and reason for each `NA` |

Reports do not warn about undefined values. The separate functions still do.
The reasons are `empty`, `zero_weight`, `one_class` and `zero_denominator`,
in that order of priority.

## Shared work

`binaryMetrics()` plans the request before reading the rows.

1. One scan validates every row, applies the omission mask and, at a single
   cutoff, counts the four cells. `input_rows_()` can now return the mask and
   the cells together. Otherwise a request for recall and Brier score would
   validate the data twice.
2. Decisions and losses stop there. No scores are sorted.
3. AUC, Gini and Somers' D without a curve share one call to the
   [exact AUC routes](../mm-12/README.md), which may order scores internally.
4. Curves, KS, gains, deciles and `thresholds` share one ordering. AUC then
   comes from the same blocks.

A multiclass request also scans the rows once. `mauc` and `by_class` share
one set of class areas, and each class orders only its own score column.
`mlogLoss` reads the observed-class probability and sorts nothing. `mauc()`
and the report call the same helpers.

The package tests count the native calls for both reports, and the sorts
for the binary one.

## Decisions for review

- `metrics` has no default set. An empty request is an error that lists the choices.
- `cutoff` takes one value and fills the summary. `thresholds` fills a separate
  table, so a scalar never has an ambiguous cutoff.
- An option that cannot affect the request is an error, following the contract.
  Code that always passes `cutoff` must drop it for a ranking-only request.
- `brier` and `logLoss` require `type = "probability"`. The default is `"score"`.
- `ce` compares scores with the cutoff. Literal labels stay with `ce()`.
- `confusion` is one matrix. [MM-21](../mm-21/README.md) uses one row per group instead.
- Multiclass requests go through `modelMetrics()` only. The plan names two
  exports, so `classes` and `average` arrive through `...` and have their own
  help section. A third export, such as `multiclassMetrics()`, would put them
  in a signature.
- Two class columns give a multiclass report even for a binary outcome. Supply
  the event column as a vector for the binary metrics.
- `mlogLoss` requires `type = "probability"`. That also checks the row sums for
  `mauc`. Ranking scores use the default `"score"`.
- An absent class makes `mauc` undefined with the reason `one_class`. The
  summary row cannot name the class, so request `by_class` to see it.

All binary metrics use the same outcome, prediction and weight, so joint
omission drops the same rows as the separate calls. The same holds for
`mauc` and `mlogLoss`, which both need every class column. Group keys join
the mask in MM-21.

## Not included

- Regression requests. Use `rmse()` and the other error functions.
- Multiclass decisions, such as accuracy or a confusion matrix from the
  highest score. The contract has no rule for tied scores, and no separate
  function exists to match.
- Fitted models. Use the [individual methods](../../man/fitted_metrics.Rd).
- Calibration (MM-22). [MM-21](../mm-21/README.md) adds groups.
- Timing claims. MM-23 and MM-25 own the measurements.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-20/verify.R
Rscript --vanilla tools/ci/check.R
sh tools/ci/review.sh
make -f tools/ci/Makefile native
```
