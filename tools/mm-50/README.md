# MM-50 · Grouped threshold counts

**Local development evidence · 1 January 2027.** The [internal R entry point](../../R/thresholds.R)
and [native sweep](../../src/thresholds.cpp) are based on integration commit
`73134a4`. The 1.x maintenance package and exported functions are unchanged.

## How to use the internal component

The caller encodes the event once as 1 or TRUE and supplies aligned, finite
scores. A group frame can include both a resample ID and tuning parameters.
The component preserves complete keys in first-seen order and cutoffs in
caller order, including duplicates. Run the following after installing the package.

```r
sweep <- getFromNamespace(".threshold_sweep", "ModelMetrics")
result <- sweep(0:1, c(.5, .9), c(.5, .9, .5))
result$thresholds[, c("cutoff", "tp", "fp", "fn", "tn")]
```

At 0.5, strict comparison gives TP = TN = 1 and FP = FN = 0.
With `inclusive = TRUE` the tied negative becomes a false positive and
specificity falls from 1 to 0. The final 0.5 repeats the first answer.
Lower-is-riskier scores use `<` and `<=` respectively. The comparison uses
exact doubles. [Tests](../../tests/testthat/test-thresholds.R) include
adjacent doubles, signed zero, reversed direction and fractional masses.
For MCC the implementation takes the square root of each scaled margin
before multiplying. With weights 1 and 1e-200, perfect and reversed decisions
still yield 1 and −1 respectively. A zero margin still gives NA.

Each threshold row carries a one-based `group_id` into `keys` and `groups`.
The latter records input and retained rows, weight totals and observed
score sorts. `missing_keys` counts rows without complete grouping keys.
By default missing values raise an error. With `na_rm = TRUE`, a joint
mask excludes missing outcomes, failed scores, weights and keys. Observed
groups can remain empty. Zero weights still count as retained observations.
Undefined metrics are NA. The diagnostic row index refers to the threshold
table, so duplicate cutoffs remain distinguishable.

## Work and storage

Order the cutoff indices once, from most to least restrictive. Per group,
sort positive-mass observations at most once, combine equal scores, then
place each block in its first passing bin. A prefix and suffix sum over the
bins recover the four cells without subtracting small residuals from large
totals. Write each answer to the caller's original position. One cutoff
streams directly unless ordered blocks are explicitly requested.

For group sizes n and k cutoffs, the native work is O(k log k) once plus
O(n log n + k) per group. Inputs and group indices are linear in observations.
The result has one row per group and cutoff. The native scratch space holds
one group's scores and k + 1 bins. There is no observation-by-cutoff table.
Optional `keep_blocks = TRUE` exposes ordered score, non-event mass and
event mass. [MM-14](../mm-14/README.md) consumes these blocks directly
and can request only the ordering when no fixed cutoffs are needed.

## Verification

The [base R reference](../../tests/testthat/helper-thresholds.R) evaluates
each cutoff directly and computes all 17 statistics separately from the four
cells. The [installed-package comparison](run.R) checked both operators at
tolerance 1e-12 for every fold and cutoff. The grouped unit tests also permute
rows, vary tuning parameters, include zero weights and keep empty and
single-class groups distinct. A [randomized check](randomized.R) with
200 trials verified [9,118 additional rows](evidence/randomized.txt) with
fractional weights. All 295 package assertions passed with no
skips or warnings. [Coverage](evidence/coverage.txt) excludes generated
Rcpp bindings. [Check notes](evidence/check.txt) record local limitations. A separate Apple clang build with
`-fsanitize=undefined -fno-sanitize-recover=undefined` ran the same
[suite](evidence/ubsan.txt) without a sanitizer finding.

The [caret workload](https://github.com/topepo/caret/issues/1538) uses
`twoClassSim(500)`, seed 1538 and a binomial GLM. One tuning configuration
and ten held-out folds give 990 fold-cutoff pairs. [Saved scores](evidence/predictions.tsv)
use Class1 as the event and Class2 as the non-event. The [99 cutoffs](evidence/cutoffs.txt)
run from 0.01 to 0.99. Reporting uses strict `>`, with unweighted fold means
and undefined entries removed per metric. Neither continuous benchmark
sample had an exact cutoff tie. The boundary controls above distinguish
the operators. See the [comparison log](evidence/results.txt).

## Local measurements

The [five observations per route](evidence/measurements.tsv) include
allocation counts, bytes and peak resident memory. [Fitting time](evidence/fit.txt)
is separate. The larger cases reuse group sizes and labels 200 times with
100,000 new uniform scores from seed 5050. The single-cutoff case uses 0.5.

| Median reporting time | 500 × 99 | 100,000 × 99 | 100,000 × 1 |
| --- | ---: | ---: | ---: |
| Grouped sweep or single-cutoff stream | 1.85 ms | 16 ms | 10 ms |
| Direct base R counts | 5.55 ms | 292 ms | 7 ms |
| Repeated ModelMetrics counts | 6.70 ms | 577 ms | 11 ms |
| caret | 862 ms | — | — |
| yardstick | 475 ms | — | — |

At 100,000 rows, increasing the cutoff count from 1 to 99 increased R
allocations for the grouped implementation from 19.2 MB to 20.3 MB.
The 99-cutoff direct reference allocated 720.2 MB and repeated package
counts allocated 85.5 MB. For the single cutoff, direct counting was faster
and allocated less. Dashes indicate unmeasured combinations.

The direct and repeated package routes count separately for each cutoff
and use the same vectorized derivation. The repeated route calls the
existing `confusionMatrix()`. The caret route uses `thresholder()` and
yardstick uses eight vector functions per fold and cutoff. All routes
agreed on sensitivity, specificity, precision, accuracy, F1, kappa, balanced
accuracy and Youden's J after aggregation. The packages do different
amounts of work. These are local workflow timings and do not establish a
general speedup over either library.

The benchmark runs each route in its own R process. It warms up once, then
times five repetitions. The three fast 500-row routes use batches of 20
and report per-call times. Rprofmem profiles a separate call and excludes
native heap allocations. Peak RSS covers the whole process including
libraries, input data and profiling. These measurements used R 4.6.2,
caret 7.0-1, yardstick 1.5.0, Rcpp 1.1.1-1.1 and data.table 1.18.2.1 on
arm64 macOS 26.5.2, Apple clang 17.0.0, SDK 15.5, GNU C++20, -O2 and default
thread settings.

## Integration decision

Keep the multi-cutoff implementation available internally. Group preparation
and diagnostics have a cost for single cutoffs. Keep the existing standalone
path in place and measure reuse of precomputed indices before routing public
calls through it. MM-14, MM-19 and MM-21 remain open on this branch. Connect
the shared curve blocks, canonical diagnostics and grouping layer when those
interfaces land. The combined evaluator still needs its public help page
and end-to-end compatibility tests. The caller owns event encoding and
probability-domain validation. This component accepts arbitrary finite scores.

## Reproduce

From the repository root with the package dependencies, testthat, caret,
yardstick, rcmdcheck, covr, R memory profiling and Python 3.9+ on macOS or
Linux, run the following. The benchmark reads the installed source build.
Its inputs and outputs remain under the ignored `artifacts/mm-50` directory.

```sh
mkdir -p artifacts/mm-50
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
Rscript --vanilla tools/mm-50/randomized.R
COVERAGE_BASE=73134a4a733228b45e8225b8ae60a077992f958a Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/mm-50/fit.R
python3 tools/mm-50/benchmark.py
```
