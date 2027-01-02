# MM-17 · Observed-class log loss

[Public help](../../man/mlogLoss.Rd) · [Validation](../../R/inputs.R) ·
[Column scan](../../src/logLoss_.cpp) · [Regression tests](../../tests/testthat/test-observed-loss.R)

The previous kernel already logged one probability per row. Its caller
reordered, filtered and clipped entire matrices. The new scan reads numeric
matrices and data frame columns in place, including integer columns. It
checks every value and uses compensated row sums before scoring. An NA in
any column marks the row missing. Class matching still precedes omission.

The scoring input is the observed probability for each row, with the shared
retention mask and optional named case weights. The existing binary loss
kernel treats the observed class as the event, applying the same 1e-15
clipping rule and compensated weighted mean. Zero-weight rows still undergo
validation. The internal scoring call can reuse these inputs in MM-20.
The public report and changes to multiclass AUC remain separate work.

## Reproduce

Run `Rscript tools/ci/build.R` and then `Rscript tools/mm-17/verify.R` with
memory profiling enabled. The [named class tests](../../tests/testthat/test-multiclass.R)
and dense reference cover column permutations, absent classes, exact zero
and one, omissions, invalid probabilities and fractional weights.

On macOS arm64 with R 4.6.2, 50,000 weighted rows produced these observations.
Times are medians of five batches of five calls after warmup.

| Classes | One dense double matrix | Validation and selection | Scoring | Total R allocation during validation |
| --- | ---: | ---: | ---: | ---: |
| 10 | 4 MB | 6.4 ms | 0.6 ms | 5,000,984 bytes |
| 100 | 40 MB | 42.4 ms | 0.8 ms | 5,016,040 bytes |

The largest recorded allocation was 400,048 bytes at both widths.
Scoring recorded no R heap allocations. The native scan uses three row
vectors and no dense indicator, log or clipping matrix. Rprofmem excludes
native stack space and input construction. Timings are local observations,
not release benchmarks.
