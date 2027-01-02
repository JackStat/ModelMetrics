# MM-15 · Gains, lift and capture

[Installed results](evidence.txt) · [Function help](../../man/gains_table.Rd) ·
[Package tests](../../tests/testthat/test-gains-table.R) ·
[Independent review](verify.R) · [Credit example](../../vignettes/articles/credit.Rmd)

## How many cases enter the queue?

```r
y <- c(0, 0, 0, 1, 1, 1, 1)
x <- c(.2, .5, .9, .3, .7, .8, .9)
z <- ModelMetrics::gains_table(y, x)
z$points
z$deciles[, c("target_depth", "depth", "n", "capture", "lift", "band_n", "band_lift")]
```

In [mixed_counts](../mm-02/fixtures.json) two cases tie at 0.9.
Both enter the first decile, giving a realized depth of 2/7 (28.6%),
capture of 1/4 and lift of 7/8. The second target already has enough
cases. Its cumulative row stays the same and its band is empty.
At 0.7, four cases include three events. Capture is 3/4 and lift is
(3/4) / (4/7) = **1.3125**. The newly added case at this score is an
event, so its band lift is 1 / (4/7) = **1.75**.

In `all_tied`, the first target takes all four cases. Each of the ten
rows has depth, capture and lift of one. All nine empty bands have zero
added weight and capture, with missing event rate and lift.

## Weights and boundaries

Read the score rows from highest risk to lowest. The default includes
scores at or above each threshold. Use `direction = "lower"` for scores
that fall as risk increases. Equal scores enter together. For each target,
take the first complete group that reaches its share of total weight.
Below 100%, the comparison allows four machine epsilons of relative
rounding error for rescaled weights. The last row always includes every
positive-weight case, even when earlier depth has already rounded to one.

Counts refer to original positive-weight rows. Zero-weight cases still
contribute to `n_retained`. Integer replication preserves the weighted
results and changes the row counts. Multiplying all weights by the same
positive factor preserves the shares and rates. For any nonempty band,
divide its event rate by the overall event rate to obtain band lift.
Band depth and capture each sum to one. The function warns and returns
empty tables with a reason code when either class has no positive mass.

## Implementation and follow-up

[The API](../../R/gains_table.R) shares input handling and score ordering
with [ranking curves](../mm-14/README.md). The [threshold sweep](../../src/thresholds.cpp)
can retain case and event counts beside each pair of class weights.
The [native traversal](../../src/core/gains.hpp) sums band weights directly
to preserve small bands after large ones. Sorting costs O(n log n) time,
followed by a linear scan, with O(n) space.

This adds one vector export. Existing scalar and fitted calls retain their
interfaces. Use predictions from fitted models as score inputs.
For MM-20, a grouped sweep with `keep_blocks = TRUE, keep_counts = TRUE`
can supply both `.curve_summary()` and `.gains_summary()` without sorting
again. MM-35 will address fixed reference bands for monitoring over time.
Recomputing deciles in each cohort can change the thresholds.

## Reproduce

From the repository root with [CI dependencies](../ci/README.md) installed, run

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize
sh tools/ci/review.sh
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/mm-50/randomized.R
Rscript --vanilla tools/ci/preview.R
COVERAGE_BASE=1e1091893c6a9e0e14dfc0e3c2089495cb10f939 Rscript --vanilla tools/ci/coverage.R
sh tools/mm-10/openmp.sh
```

The review writes `artifacts/review/gains.txt`. Run
`Rscript --vanilla tools/mm-15/verify.R` after building for the gains
checks alone. They filter original rows independently at every candidate
threshold, compare newly selected sets across targets and cross-check
the full score table against weighted curve points.

For the optional [exhaustive review](stress.R), run
`Rscript --vanilla tools/mm-15/stress.R`. It checks every five-row outcome
pattern containing both classes against every assignment of three possible
scores. It also tests fractional weights after shuffling and rescaling.
