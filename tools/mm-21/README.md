# MM-21 · Grouped reports

[Function help](../../man/modelMetrics.Rd) · [Package tests](../../tests/testthat/test-combined-groups.R) ·
[Independent review](verify.R) · [Installed results](evidence.txt) · [Contract](../mm-02/README.md)

**Proposed for statistical and maintainer review.** The maintainer approved the
[input rules](../mm-02/README.md#maintainer-sign-off) used here. Treat the
names and the return shape of grouped reports as open.

## One call

```r
loans <- data.frame(default = c(0, 1, 0, 1), score = c(.1, .2, .8, .9),
                    vintage = c("A", "A", "B", "B"))
z <- ModelMetrics::modelMetrics(loans$default, loans$score, "auc",
                                group_by = loans["vintage"], details = "overall")
z$summary           # AUC 1 in each vintage
z$details$overall   # pooled 0.75, macro 1, weighted 1
```

Each vintage ranks its one pair correctly. Pooling adds two pairs across
vintages, and the event at 0.2 loses to the non-event at 0.8. Three of the
four pairs win.

## What changes with groups

| Element | With `group_by` |
| --- | --- |
| `summary` | Key columns first, then one row per observed combination of keys in first-seen order |
| `details` | The same tables with key columns first. `confusion` becomes one row of `tp`, `fp`, `fn` and `tn` per group. |
| `details$overall` | On request, `pooled`, `macro` and `weighted` rows for each scalar |
| `diagnostics$rows` | Counts and weight per group, including groups with no retained row |
| `diagnostics$undefined` | Key columns first. Rows about `overall` have missing keys. |
| `diagnostics$missing_keys` | Input rows without a complete key. They belong to no group. |

Reports without `group_by` keep their shape and values. Binary and
multiclass reports both accept groups.

The omission mask now includes the keys, as the contract requires. With
`na_rm = TRUE`, a row with a missing key drops from the pooled value too, so
it can differ from an ungrouped call on the same data.

## Three summaries

- `pooled` scores all retained rows together. For AUC it includes pairs from
  different groups.
- `macro` averages the group values equally.
- `weighted` averages them by retained weight and ignores groups without any.

Each mean is `NA` if a group it counts is undefined, as `mauc()` does for an
absent class. Use `mean(z$summary$auc, na.rm = TRUE)` to skip such groups
on purpose. The weighted mean of a loss or of accuracy equals the pooled
value. That does not hold for AUC or precision.

## Shared work

One scan validates the rows, applies the mask and, at one cutoff, counts the
cells of every group. Each group then has one row index. Curves, gains and
`thresholds` order each group once. `overall` reuses the scan and the cells.
It needs one more ordering only for pooled ranking metrics. The package
tests count these calls. No native code changed.

An ungrouped report is the case of one group and runs the same code.

## Decisions for review

- `group_by` takes a data frame, never a bare vector, so every key has a name.
- A key column with the name of a report column, such as `auc`, is an error.
- Grouped `confusion` is a data frame, while the ungrouped one is a matrix.
- `overall` is opt-in and applies to every requested scalar. A mean of
  `ks_threshold` is rarely useful.
- An undefined mean takes the first applicable reason from its groups, in the
  order `empty`, `zero_weight`, `one_class`, `zero_denominator`.

## Not included

- Vintage maturity and drift (MM-34 and MM-35). [MM-22](../mm-22/README.md)
  adds calibration.
- Regression requests and fitted models.
- Parallel execution and timing claims. MM-23 to MM-25 own them.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-21/verify.R
Rscript --vanilla tools/ci/check.R
sh tools/ci/review.sh
```
