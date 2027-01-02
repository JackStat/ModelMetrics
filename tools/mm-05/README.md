# MM-05 · Shared input validation

This is 2.0 development work based on integration commit
`6a1e99d6d21186b212ebf6961ea1730ea34ffb07`. The checkout still reports
version 1.2.3. These changes are separate from the proposed 1.x fitted
classification error patch. No release or independent review is implied.

## Migrating vector calls

- Supply equal-length vectors in row order. A scalar prediction or weight
  no longer recycles. Missing values raise a field and row error by default.
  Pass `na_rm = TRUE` to omit a row if any required value is NA or NaN.
  A missing field or a zero weight cannot hide invalid values in another field.
- Supply the score for the chosen event. The default is TRUE, 1 or the second
  factor level. Character labels follow R's factor order, and an order that
  depends on capitals or the locale is an error. For reproducibility use `auc(truth, score, event = "yes")`. Other numeric encodings require an
  explicit event, for example `auc(c(1, 2), c(.2, .9), event = 2)`.
  Changing the event never complements a probability. For a score where
  smaller means more likely, use `direction = "lower"` in vector AUC.
- For `ce()`, pass decisions with comparable labels. Factors compare by their
  displayed labels. No cutoff is inferred. Fitted classification methods
  retain the [fitted prediction rules](../mm-49/methods.md).
- Vector AUC and Brier accept `weights` by name. Supply finite nonnegative
  case masses. Zero-weight rows count as retained but contribute no mass.
  One-class ranking returns NA with a warning. A probability loss can still
  be defined. Binomial probabilities must lie in [0, 1]. Poisson counts are
  nonnegative integers and their means can exceed one.
- Name multiclass columns or pass their order explicitly, for example
  `mlogLoss(y, p, classes = c("no", "yes"))` for an unnamed matrix.
  Include unused factor levels. All columns participate in omission.
  For log loss, complete probability rows must sum to one within 1e-6 (1e-12 until the
  [MM-02 sign-off](../mm-02/README.md#maintainer-sign-off)).

## Evidence and checks

Compare the [pinned GitHub results](../mm-02/github.log) and
[CRAN results](../mm-02/cran.log) with the [required regression tests](../../tests/testthat/test-inputs.R).
These tests enforce the corrected values without accepting the legacy values.

| Case | Pinned 1.x result | Independent expectation enforced here |
| --- | --- | --- |
| Factor specificity, scores 0.2 and 0.9 | NaN | The only negative is correctly classified, so specificity is 1. |
| AUC with labels 1 and 2 | 0 | Require the event. For event 2 the positive wins the only pair, so AUC is 1. |
| Identical decisions, reversed factor levels | 1 | Zero mismatches in two rows, so CE is 0. |
| MSE with one missing truth and omission requested | NA | Squared errors 1 and 0 average to 0.5. |
| AUC with weights 2, 3 and 1 | 0.5 | Positive mass 3 beats 2 of 3 negative units, so AUC is 2/3. |
| Reversed named class columns | AUC 0 and loss 1.956012 | Each class wins its pair. Mean loss is −(log(0.8) + log(0.9))/2, about 0.164252. |
| Poisson count and mean of 5 | 5.787492 | The loss is 5 − 5 log(5) + log(120), about 1.740302. |

The [fixture set](../mm-02/fixtures.json) includes `one_class`, `zero_weight`
and `adjacent`. Tests also compare weighted AUC with explicit pair enumeration
and check input preservation, overlapping missing fields and malformed native
arguments. The [compatibility and grouped checks](verify.R) also compare the
installed API with MM-01 and recompute group counts from complete rows.
See [local results](evidence.txt).

[Binary mapping](../../R/binaryChecks.R) happens before grouping. The
[R helpers](../../R/inputs.R) and [read-only native views](../../src/bridge.cpp)
produce a shared keep mask and class masses. The internal
[threshold sweep](../../R/thresholds.R) reports `n_input`, `n_retained`,
`n_dropped` and `weight_sum` per complete key. Keys remain visible when all
their predictions are missing. Rows without a complete key are counted once
in `missing_keys` outside the groups.

From the repository root with the [CI dependencies](../ci/README.md) installed, run

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
Rscript --vanilla tools/mm-05/verify.R
make -f tools/ci/Makefile native
sh tools/ci/failure-proof.sh
sh tools/ci/review.sh
Rscript --vanilla tools/mm-50/randomized.R
COVERAGE_BASE=6a1e99d6d21186b212ebf6961ea1730ea34ffb07 Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/ci/preview.R
Rscript --vanilla tools/mm-47/verify.R
Rscript --vanilla tools/mm-49/blockers.R artifacts/library
```

The last command remains a failing release gate. MM-06 owns scalar cutoff
equality and undefined ratios. MM-07 and MM-08 still need the full loss and
multiclass reference grids and aggregation options. MM-09 owns the fitted
adapter audit. Use explicit aligned vectors for the new options. MM-10
covers native threading. MM-11 through MM-13 cover the shared ranking engine
and tied Gini. Grouped public reports, broader weighting and their migration
guides remain separate work. See the [proposed contract](../mm-02/README.md)
for the full intended API.
