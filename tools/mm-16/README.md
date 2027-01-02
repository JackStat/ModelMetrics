# MM-16 · Multiclass AUC

[Installed results](evidence.txt) · [Function help](../../man/mauc.Rd) ·
[Package tests](../../tests/testthat/test-mauc.R) · [Weighted pair review](verify.R) ·
[Class worker comparison](compare.R) · [Ticket routing](../../vignettes/articles/routing.Rmd)

## Choosing an average

```r
library(ModelMetrics)
y <- c("a", "a", "b", "c")
scores <- cbind(c = 3:0, b = 1, a = 3:0)
z <- mauc(y, scores)
z$auc
z$mauc
mauc(y, scores, average = "prevalence")$mauc
```

The two members of class `a` outrank both nonmembers. Every `b` comparison ties
and `c` loses all three comparisons. The areas in label order are therefore
**a = 1, b = 0.5, c = 0**. The default macro mean gives every class an
equal vote, yielding 0.5. The prevalence average gives `a` twice as much
weight as `b` or `c`, yielding (2 × 1 + 1 × 0.5 + 1 × 0) / 4 = **0.625**.

With `weights`, a positive-negative pair contributes the product of its
case weights, with half credit for a tied score. The prevalence average
then weights each area by total case weight in its true class. Changing
only `average` leaves `auc` unchanged. Both means require every class
to have a defined area.

## Compatibility

- The two list fields remain `mauc` and `auc`. The latter gains names.
  Index by label with `z$auc[["a"]]`. Use `unname(z$auc)` when a caller
  compares attributes against a legacy unnamed vector.
- Predictions can be a matrix or numeric data frame. The
  [MM-08 mapping](../mm-08/README.md) matches names before dropping
  incomplete rows. Output follows explicit `classes`, factor levels,
  or sorted observed labels. Supply `classes` in physical order for an
  unnamed matrix. Preserve unused factor levels and their score columns.
- `na_rm = TRUE` removes a row from every comparison if any required
  score, outcome or weight is missing. Zero weights contribute no mass.
  If a class has no members or no nonmembers of positive weight, the
  function warns once and returns NA for that area and the aggregate.
  Areas for other defined classes remain available. Empty and zero-total
  inputs have separate diagnostics.

## Implementation and review

The [input helper](../../R/inputs.R) keeps one row mask and the physical
column indices. [mauc()](../../R/ModelMetrics.R) reads one column at a
time and reuses the [binary](../mm-12/README.md) and
[weighted](../mm-13/README.md) AUC engines. Equal positive weights cancel.
There is no one-hot response matrix or second reordered score matrix.
Checking the input still visits all scores. Production execution is serial.

[The independent check](verify.R) enumerates positive-negative pairs in
the original class coordinates. It tests the supplied `named_classes`
example, shuffled labels and columns, repeated scores, integer replication,
common weight scaling and undefined classes. [The worker check](compare.R)
runs public binary calls serially and on two separate R processes. The
comparison tests agreement only. It makes no throughput claim.

MM-17 covers true-class log loss. MM-20 will integrate class details
into reports. MM-23 owns allocation measurements, and MM-26 will
consolidate the migration guidance.

## Reproduce

Run from the checkout root with [CI dependencies](../ci/README.md) installed.

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
sh tools/ci/review.sh
Rscript --vanilla tools/mm-16/compare.R
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/mm-50/randomized.R
Rscript --vanilla tools/ci/preview.R
COVERAGE_BASE=54bd28e2196ca45387131dc657c4d56b1bcb776d Rscript --vanilla tools/ci/coverage.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize
sh tools/mm-10/openmp.sh
```

The review saves `artifacts/review/multiclass-auc.txt`. For just the
weighted pair checks, run `Rscript --vanilla tools/mm-16/verify.R`
after building. To compare defaults with the previous build, point
`MM15_LIB` at its installed library and run the following in two separate
R sessions from the current checkout.

```sh
Rscript --vanilla tools/mm-16/defaults.R "$MM15_LIB" baseline
Rscript --vanilla tools/mm-16/defaults.R artifacts/library current
```
