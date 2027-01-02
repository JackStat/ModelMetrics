# MM-08 · Bind multiclass predictions to labels

This 2.0 development change starts at [MM-07](https://github.com/JackStat/ModelMetrics/commit/554dd5155fcd3fe4a92e5eb605c8bb020302dd3d).
The package still reports 1.2.3. The [local verification record](evidence.txt)
identifies the tested archive by SHA-256.

## Migration

Recompute 1.x results from the original predictions if class order and column
order could differ. Keep the original labels when importing data. For example,
use `check.names = FALSE` to preserve numeric column names in a data frame.

```r
y <- c("a", "b", "c")
p <- cbind(b = c(.1, .7, .1), a = c(.8, .2, .2), c = c(.1, .1, .7))
mauc(y, p)                              # mean 1, class AUCs 1, 1, 1
mlogLoss(y, as.data.frame(p))           # 0.3121645
mlogLoss(y, p[, c("c", "b", "a")])      # 0.3121645
mauc(y, unname(p), classes = c("b", "a", "c"))
```

- For named predictions, the [shared mapping](../../R/inputs.R) matches
  columns by label. With unnamed predictions, pass `classes` in physical
  column order. Supply the complete set once, before omitting any rows.
  Duplicate, empty, partially named, missing and extra columns are errors.
- The AUC vector follows `classes`, otherwise factor levels or sorted
  observed labels. Factor codes and numeric values never index the matrix
  directly. Numeric labels must match exactly. For literal codes like
  `"01"`, use character outcomes and matching names. If converting numbers
  to text loses precision, use distinct character identifiers throughout.
- Keep unused factor levels and their columns. For other outcomes, pass
  `classes` to declare classes missing from the sample. A class with no
  positives or no negatives gets NA and a warning identifying the label.
  The macro mean is NA. Other class AUCs and the loss remain available.
- Use finite scores for [mauc](../../man/mauc.Rd) and probabilities for
  [mlogLoss](../../man/mlogLoss.Rd). Each probability must be in [0, 1]
  and each complete row must sum to one within 1e-6 (1e-12 until the
  [MM-02 sign-off](../mm-02/README.md#maintainer-sign-off)). With `na_rm = TRUE`,
  a missing value in any class column removes the whole row. An unknown
  label still raises an error even if a prediction is missing.

## Regression evidence

The [fixture](../mm-02/fixtures.json) called `named_classes` has physical
columns b, a, c. Both pinned versions selected the diagonal 0.1, 0.2, 0.7.
Matching labels selects 0.8, 0.7, 0.7. The expected loss is
−log(0.8 × 0.7 × 0.7) / 3. In each class the positive beats both negatives.

| Case | Pinned 1.x | MM-07 | MM-08 and independent expectation |
| --- | --- | --- | --- |
| Macro AUC, shuffled fixture | 0.5 | 1 | 1 |
| Log loss, shuffled fixture | 1.422899316456 | 0.312164479731 | 0.312164479731 |
| AUCs with c absent | 0, 0 | 1, 1, NA | 1, 1, NA with c identified |
| Loss with c absent | 1.956011502714 | 0.289909247626 | −log(0.8 × 0.7) / 2 |
| Label 1 + machine epsilon when class 1 is declared | Not run | Scored as 1 | Unknown class error |

[MM-05](../mm-05/README.md) already corrected basic column alignment.
MM-08 closes a remaining rounding error. Distinct doubles can both print
as "1". The new code matches numeric outcomes to numeric keys before
scoring. [Package tests](../../tests/testthat/test-multiclass.R) check
both metrics, malformed indices, unused levels and input preservation.
The [CI comparison](verify.R) checks all six permutations in both formats
and compares shuffled samples to direct pair counts and a small indicator
matrix independent of the package implementation.

The same [observation script](observe.R) ran against [CRAN 1.2.2.2](cran.txt),
[pinned GitHub 1.2.3](github.txt), [MM-07](mm-07.txt) and [MM-08](after.txt).
The legacy runs avoid sending invalid numeric indices into old native code.

## Reproduce

With the [CI dependencies](../ci/README.md) available, run from the repository root.

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
sh tools/ci/failure-proof.sh
sh tools/ci/review.sh
Rscript --vanilla tools/mm-08/observe.R artifacts/library
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/mm-50/randomized.R
COVERAGE_BASE=554dd5155fcd3fe4a92e5eb605c8bb020302dd3d Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/ci/preview.R
Rscript --vanilla tools/mm-47/verify.R
Rscript --vanilla tools/mm-49/blockers.R artifacts/library
```

The final command still exits with status 1 for the two tied Gini cases
tracked under MM-13. The [contract](../mm-02/README.md) retains the
`mauc`, `auc` list structure. MM-16 covers named per-class output and
prevalence weighting. MM-17 covers clipping only selected probabilities
and measuring memory use. Independent review and release approval remain open.
