# MM-20 · Combined binary reports

[Function help](../../man/modelMetrics.Rd) · [Package tests](../../tests/testthat/test-combined.R) ·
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

## Return shape

| Element | Contents |
| --- | --- |
| `summary` | One row with `n_input`, `n_retained`, `weight_sum`, then each scalar in request order under its public name |
| `details` | Only the requested tables, in request order, with `thresholds` last. Each matches the separate function. |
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

The package tests count the native calls and sorts for each path.

## Decisions for review

- `metrics` has no default set. An empty request is an error that lists the choices.
- `cutoff` takes one value and fills the summary. `thresholds` fills a separate
  table, so a scalar never has an ambiguous cutoff.
- An option that cannot affect the request is an error, following the contract.
  Code that always passes `cutoff` must drop it for a ranking-only request.
- `brier` and `logLoss` require `type = "probability"`. The default is `"score"`.
- `ce` compares scores with the cutoff. Literal labels stay with `ce()`.
- `confusion` is one matrix. MM-21 must choose its shape for several groups.

All binary metrics use the same outcome, prediction and weight, so joint
omission drops the same rows as the separate calls. Group keys in MM-21 can
change that.

## Not included

- Multiclass and regression requests. `modelMetrics()` rejects class columns
  and names `mauc()` and `mlogLoss()`. It forwards its options, so adding
  these families does not change its signature.
- Fitted models. Use the [individual methods](../../man/fitted_metrics.Rd).
- Groups (MM-21) and calibration (MM-22). `group_by` is an error for now.
- Timing claims. MM-23 and MM-25 own the measurements.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-20/verify.R
Rscript --vanilla tools/ci/check.R
sh tools/ci/review.sh
make -f tools/ci/Makefile native
```
