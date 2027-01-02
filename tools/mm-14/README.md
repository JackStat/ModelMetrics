# MM-14 · ROC and precision-recall curves

[Installed results](evidence.txt) · [User guide](../../man/ranking_curves.Rd) ·
[Package tests](../../tests/testthat/test-ranking-curves.R) ·
[Fixture review](verify.R) · [Large and independent comparisons](compare.R)

## Reading the result

```r
z <- ranking_curves(c(1, 0, 1), c(.9, .5, .1), fpr_range = c(.25, .75))
z$points
z$average_precision
z$pr_auc_trapezoid
```

[The vector API](../../R/ranking_curves.R) returns both curves in one
table. Plot `fpr` against `tpr` for ROC and `recall` against `precision`
for PR, using the first variable on the horizontal axis. Read rows in
sweep order. Each finite threshold includes every case at that score.
The first row accepts no cases. Its threshold is positive infinity for
higher-is-better scores and negative infinity when `direction = "lower"`.
At finite cutoffs, use `inclusive = TRUE` to reproduce the counts with
`confusionMatrix()`. The default strict cutoff in other metrics is unchanged.

The selected event has to occur with positive weight and so does its
complement. Otherwise the function warns once and returns empty points,
missing estimates and a reason. Joint omission happens before the sweep.
Zero-weight observations count as retained rows but contribute no points.
Weights are case masses. Multiplying all of them by a positive constant
scales counts while preserving rates and areas, subject to numeric range.

## Hand checks

For the [precision_recall fixture](../mm-02/fixtures.json) the points are

| Threshold | TP | FP | FPR | Recall or TPR | Precision |
| ---: | ---: | ---: | ---: | ---: | ---: |
| Inf | 0 | 0 | 0 | 0 | 1 |
| 0.9 | 1 | 0 | 0 | 1/2 | 1 |
| 0.5 | 1 | 1 | 1 | 1/2 | 1/2 |
| 0.1 | 2 | 1 | 1 | 1 | 2/3 |

- Average precision uses precision after each gain in recall. The two
  nonzero contributions are 1/2 and 1/3, giving **5/6**.
- Trapezoidal area joins consecutive PR points starting at (0, 1).
  The contributions are 1/2 and (1/2 + 2/3) / 4, giving **19/24**.
- The signed gap reaches +1/2 at 0.9 and −1/2 at 0.5. The first maximum
  in absolute value wins, so the KS threshold is 0.9.

For `partial`, the ROC path is (0, 0), (0, 1/2), (1/2, 1/2),
(1/2, 1), (1, 1). Between FPR 1/4 and 3/4 the area is
(1/4 × 1/2) + (1/4 × 1) = **3/8**. The full area is 3/4.
The vertical jump contributes no area. For a single tied score, the
diagonal segment clipped to [0.2, 0.6] gives (0.6² − 0.2²)/2 = **0.16**.
KS is zero at every point, so its threshold is the initial sentinel.
For `inverse`, KS is 1, the signed gap is −1 and AUC is zero.

## Implementation and compatibility

The [threshold sweep](../../src/thresholds.cpp) accepts a blocks-only
request. It sorts the positive-mass rows once and combines exact ties
using compensated class sums. The [curve kernel](../../src/core/curves.hpp)
walks these blocks in linear time. It clips individual ROC segments at
the requested FPR boundaries. KS compares scaled cross-products so equal
gaps retain the first threshold. Correcting the product rounding prevents
a spurious gap at the final point on fractional weights.

`.curve_summary()` can consume one group's existing ordered blocks from
[MM-50](../mm-50/README.md) without a new sort. The public API takes
vectors and adds one export. Existing scalar calls and fitted methods are
unchanged. Use `auc()` if points are unnecessary. The area is raw, without
standardization or a population false-positive guarantee. Gains and lift
belong to MM-15, grouped reports to MM-20 and inference to MM-44.

## Reproduce

From the root with the [CI dependencies](../ci/README.md) installed, run

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize
sh tools/ci/review.sh
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/ci/preview.R
COVERAGE_BASE=1810d10d471fbcb7894a43e65beed16b0ec0f748 Rscript --vanilla tools/ci/coverage.R
sh tools/mm-10/openmp.sh
```

The review writes `artifacts/review/ranking-curves.txt`. It reclassifies
rows independently at each cutoff, integrates by midpoint height between
successive FPR boundaries and checks full areas against literal pair credit.
For the optional fixed-direction comparison, install pROC and run
`Rscript --vanilla tools/mm-14/compare.R`. This script also runs all 15
MM-11 distributions with and without weights at 101,003 rows.
