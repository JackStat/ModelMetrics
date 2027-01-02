# MM-06 · Confusion counts and classification error

This 2.0 development change starts from the [MM-05 commit](https://github.com/JackStat/ModelMetrics/commit/4e9461782ecb249afea1b0bd27a196e9d0ffe393).
The local package still identifies as 1.2.3. This review covers fixed
cutoffs and their agreement with the internal sweep. The [1.x review](../mm-49/README.md)
remains separate.

## What to change in existing analyses

For event scores the default decision is `score > cutoff`. A tie predicts
the non-event. To reproduce the earlier positive decisions for specificity,
MCC or kappa, pass `inclusive = TRUE` to every metric and the matrix. This
uses `>=`. For lower scores indicating the event, `direction = "lower"`
uses `<`, or `<=` when inclusive. Probabilities always use the higher direction
and require both values and cutoff in [0, 1]. The third argument of `mcc()`
remains required.

```r
y <- 0:1
x <- c(.5, .9)
confusionMatrix(y, x, use_names = TRUE)  # TN = 1, TP = 1
specificity(y, x)                        # 1
specificity(y, x, inclusive = TRUE)      # 0
ce(y, x)                                 # 1, both supplied labels differ
ce(y, x, type = "probability")           # 0, both decisions are correct
ce(y, x, type = "score", inclusive = TRUE) # 0.5
```

Vector `ce()` compares literal labels by default. Use `type = "label"`
to make this explicit. Cutoff options require a score or probability call.
Fitted methods keep their strict 0.5 rule and their existing
[prediction sources](../mm-49/methods.md). Use explicit aligned vectors to
evaluate a different rule. The [MM-05 input policy](../mm-05/README.md)
applies to optional weights, missing rows and event selection.

## Regression evidence

Compare [before](before.txt) and [after](after.txt) from the same
[observation script](observe.R) with the [package tests](../../tests/testthat/test-decisions.R).
The matrix has predictions in rows and truth in columns, non-event first.

| Input | MM-05 | Independent result required by MM-06 |
| --- | --- | --- |
| Above example, strict | Matrix correct, specificity 0, MCC NaN, kappa 0 | Two correct decisions, both classes present. Specificity, MCC and kappa are 1. |
| Above example, inclusive | Option rejected | Both predictions positive. Specificity and kappa are 0. The predicted-negative margin is zero, so MCC is undefined. |
| Truth 0, 1 with scores 0.1, 0.3 | Precision 0 | No positive predictions. Precision is undefined, recall and F1 are 0, specificity is 1 and error is 1/2. |
| Truth 0, 1 with scores 0.8, 0.9 | NPV 0 | No negative predictions. NPV is undefined. |
| All negatives predicted correctly | F1 NaN | TP, FP and FN are all zero. F1 is undefined. |
| Mixed counts | Cutoff decisions differed across metrics | TP 3, FP 1, FN 1, TN 2 give precision, recall and F1 of 3/4, specificity and NPV of 2/3, MCC and kappa of 5/12. |

An undefined scalar gives `NA_real_` with one warning. Zero numerators with
positive denominators still give zero. Empty or zero-mass matrices contain
four zeros. In reports, undefined metrics retain their per-group reasons.

The [native scan](../../src/bridge.cpp) adds each validated row to one cell
using the [common decision rule](../../src/core/counts.hpp). A fixed cutoff
needs no sort or vector of predicted decisions. The [ordered sweep](../../src/thresholds.cpp)
uses the same comparison. [Scalar and grouped rates](../../R/decisions.R)
share the cell formulas. F-beta is computed directly from counts, including
when precision or recall is undefined.

## Reproduction

With the [CI dependencies](../ci/README.md) installed, run from the root

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
sh tools/ci/failure-proof.sh
sh tools/ci/review.sh
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/mm-50/randomized.R
Rscript --vanilla tools/mm-06/observe.R artifacts/library
COVERAGE_BASE=4e9461782ecb249afea1b0bd27a196e9d0ffe393 Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/ci/preview.R
Rscript --vanilla tools/mm-47/verify.R
Rscript --vanilla tools/mm-49/blockers.R artifacts/library
```

The review script runs the [fixture and exhaustive checks](verify.R).
For each combination of zero through three units in the four cells, the
checks exercise both directions and both equality rules. Independent
[reference formulas](../../tests/testthat/helper-thresholds.R) provide the
expected rates, including every alias and the expected number of warnings.
See [local evidence](evidence.txt). To reproduce the earlier observations,
pass the path of a separately installed MM-05 library to `observe.R`.

The final release gate still exits with status 1 for the two tied Gini
examples. MM-13 owns that repair. MM-09 still needs the full fitted-adapter
audit and method documentation. Public combined reports and their guides
remain future work. This is local validation, with independent review pending.
