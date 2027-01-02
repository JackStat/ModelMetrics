# MM-10 · Serial ranking and repeatability

Based on [integration 9f21afb](https://github.com/JackStat/ModelMetrics/commit/9f21afb899c49002eabcba40feffd03d0705909f).
[Local evidence](evidence.txt) · [Package regressions](../../tests/testthat/test-serial-ranking.R) ·
[Native tests](../ci/native.cpp) · [Migration notes](../../NEWS.md)

This record describes the MM-10 build. [MM-12](../mm-12/README.md)
retains its serial sort as the fallback and adds checked AUC fast paths
and a named vector option, `sorted`.

## What changed

The released 1.2.2.2 wrapper tested `length(actual > 10000)`, which is
true for any nonempty vector. By MM-05 the branch was gone, but all
unweighted calls still used `frankv()` and a shared rank sum. MM-10 used the
same serial algorithm at every size. The regression suite tests 9,999,
10,000 and 10,001 rows, exact ties and adjacent doubles.

- [MM-10 AUC](https://github.com/JackStat/ModelMetrics/blob/7ff100edae9a9fe824a98dac1194043ca10db72b/src/core/ranking.hpp) sorts an index vector and visits each
  group of exactly equal scores once. For each event, two units count a win
  and one counts a tie. The largest possible total for the supported
  32-bit row limit fits in a signed 64-bit integer. Only the final ratio
  requires floating point. This replaces the variable-step tie loop,
  nested rank writes and both parallel additions to a shared sum.
- [Binary AUC](../../R/auc.R) with equal retained weights and each
  [one-vs-rest AUC](../../R/ModelMetrics.R) use that same path. Unequal
  weights still use the serial class-mass calculation.
- [Gini](../../R/gini.R) uses the signed contribution of each event
  position after a stable descending sort. Summing these contributions
  gives the normalized gain without reading a previous iteration's result.
  Its historical tie rule remains in force.
- [Classification error](../../src/bridge.cpp) already accumulates literal
  mismatches and decision counts serially. The [threshold sweep](../../src/thresholds.cpp)
  also stays serial. No OpenMP directives or worker calls remain in `src/`.
  The only parallel region in this review is a [test probe](team.cpp)
  that counts workers without accessing R objects inside the region.

## Compatibility

Public signatures are unchanged. The private Rcpp helpers `avg_rank`,
`auc2_` and `auc3_` were retired. Use the exported functions. The
package no longer needs data.table. If coarse ties were intentional,
round scores explicitly before calling `auc()` or `mauc()`.

[Issue #29](https://github.com/JackStat/ModelMetrics/issues/29) reported
negative, changing AUC values on Intel macOS and R-devel. Those values
are recorded in the regression test. Neither the [MM-03 runs](../mm-03/README.md)
nor this review reproduced them. These changes remove races that were
possible when OpenMP was enabled. The original cause remains unconfirmed.

[Issue #23](https://github.com/JackStat/ModelMetrics/issues/23) did not
recur in either [caret replay](../mm-01/issue23.R) on Apple Silicon.
Current caret uses pROC in its stock summary, so the direct run separately
exercised ModelMetrics 11 times. Intel Sierra, R 3.4.3 and ModelMetrics
1.1.0 remain unverified. Retain this limitation for MM-28.

The [MM-02 tie](../mm-02/examples.md) returns AUC 0.75 and ordered Gini
2/3. Tie-neutral Gini would be 0.5. Both constant-score orders in the
[MM-49 probe](../mm-49/blockers.R) remain open for MM-13. MM-11 expands
the independent ranking references. MM-24 must validate any future
parallel implementation. The [MM-03 timings](../mm-03/README.md) predate
this change and do not measure the new kernel.

## Reproduce

Run from the repository root with the [CI prerequisites](../ci/README.md).
The default package needs no OpenMP flags. The diagnostic install uses
the same archive with GCC and OpenMP on Linux or Apple Clang and libomp
on macOS. Set `LIBOMP_PREFIX` if libomp is outside Homebrew.

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize CXX=clang++
sh tools/ci/review.sh
sh tools/mm-10/openmp.sh
```

[verify.R](verify.R) compares 100 repetitions per input to base R average
ranks, cumulative gain and literal mismatches. It checks variation,
bounds and absolute errors below 1e-12. [openmp.sh](openmp.sh) checks
compiler flags, verifies the active team size in each fresh R process
and compares all result summaries with the default build. See
`artifacts/review/serial-ranking.txt` and `artifacts/mm-10/openmp-*.txt`.

For the historical rounding comparison, run
`Rscript --vanilla tools/mm-10/compare.R LIBRARY` separately with each
installed library and data.table available. For the macOS replay, install
caret and ranger and run the following from `tools/mm-01`.

```sh
mkdir -p ../../artifacts/mm-10/caret
for mode in direct caret; do
  Rscript --vanilla observe.R ../../artifacts/library 1.2.3 ../../artifacts/mm-10/caret "$mode"
done
```
