# MM-22 · Calibration basics

[Function help](../../man/calibration_table.Rd) · [Package tests](../../tests/testthat/test-calibration.R) ·
[Independent review](verify.R) · [Installed results](evidence.txt) · [Contract](../mm-02/README.md)

**Proposed for statistical and maintainer review.** The maintainer approved the
[input rules](../mm-02/README.md#maintainer-sign-off) used here. Calibration
itself is still open, including the names and the return shape.

## Two bins

```r
y <- c(0, 1, 0, 1)
p <- c(.1, .3, .8, 1)
z <- ModelMetrics::calibration_table(y, p, bins = c(0, .5, 1))
z$bins   # mean forecasts 0.2 and 0.9, event rate 0.5 in both
z$ece    # (0.3 + 0.4) / 2 = 0.35
z$oe     # 2 / 2.2 = 10/11
```

The same numbers in a report, with any other metric and by group:

```r
ModelMetrics::modelMetrics(y, p, c("auc", "ece", "oe"), type = "probability",
                           bins = c(0, .5, 1), details = "calibration")
```

## Definitions

| Result | Rule |
| --- | --- |
| Bins | Increasing edges from 0 to 1, fixed before looking at the data. A bin includes its lower edge and excludes its upper edge. The last bin also includes 1. |
| `n`, `events` | Rows with positive weight, and the events among them |
| `weight`, `share` | Retained weight in the bin, and its fraction of all retained weight |
| `mean_predicted`, `event_rate`, `gap` | Weighted means, then event rate minus mean forecast |
| `ece` | Sum of `share` × \|`gap`\| |
| `oe` | Weighted events divided by weighted forecasts, over all rows |

Every bin has a row, even without cases. An empty bin has zero weight and
missing means. Forecasts are not clipped.

| Input | Result |
| --- | --- |
| No retained row, or only zero weight | `NA` scalars, empty bins and the reason `empty` or `zero_weight` |
| Every forecast is zero | `oe` is `NA` with `zero_denominator`. `ece` and the bins are defined. |
| One outcome class | Everything is defined. Calibration compares no pairs. |

`calibration_table()` warns once for an undefined result. Reports list the
reason in `diagnostics$undefined` without a warning. They do not list empty
bins, because `n` already explains them.

## Exact edges

Edges are compared as stored. `seq(0, 1, .1)[4]` is 0.30000000000000004, so a
forecast of 0.3 falls below it. The default `0:10 / 10` gives the double that
0.3 prints as, and a forecast of 0.3 opens its bin. The help page says so.

## Implementation

[One native pass](../../src/core/calibration.hpp) per group finds each bin by
binary search and keeps compensated sums, in O(n log k) time for k bins. It
never sorts the forecasts. A bin holding only events has a rate of exactly 1,
and O/E is divided before either total is rounded. Reports reuse the row scan
and the group index from [MM-21](../mm-21/README.md), and skip the table if only
the scalars are requested.

Each scalar in a report now carries its own reason. Before, a group shared one
reason for all metrics, which would have blamed an undefined O/E on a missing
class. Reasons for the existing metrics are unchanged.

## Decisions for review

- The names `calibration_table`, `ece` and `oe`. The contract fixture uses the
  last two.
- Ten equal bins by default. ECE depends on the edges, so compare models with
  the same ones.
- `bins` takes edges, never a count. Quantile bins change with the data and are
  not offered.
- The plan asks for the effective sample. The table gives rows and weight per
  bin, and the result gives both totals. It does not report Kish's effective
  sample size.
- `overall` also averages `oe` across groups on request. The pooled ratio is
  usually the one to read.

## Not included

- Calibration intercept, slope and the Brier decomposition (MM-33).
- Plots, confidence intervals, and multiclass or fitted-model calibration.
- Timing claims. MM-23 to MM-25 own them.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-22/verify.R
make -f tools/ci/Makefile native
Rscript --vanilla tools/ci/check.R
sh tools/ci/review.sh
```
