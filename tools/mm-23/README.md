# MM-23 · Vectorization and memory

[Before and after](evidence/calls.tsv) · [Peak memory](evidence/memory.tsv) ·
[Kernels on arm64](evidence/kernels-arm64.txt) · [Kernels on x86-64](evidence/kernels-x86.txt) ·
[Independent review](verify.R) · [Checks](evidence.txt)

Same functions, arguments and results. Every metric takes less time, and
curves, gains and grouped reports take less memory. A sum can differ from
earlier development builds in its last digit, because it is now added up in
sixteen parts.

| Call | Before | Now | Times faster |
| --- | ---: | ---: | ---: |
| `auc()` | 45.8 | 8.1 | 5.6 |
| `auc()`, scores on a 0.0001 grid | 20.2 | 3.3 | 6.1 |
| `auc()`, very uneven scores | 104.0 | 31.4 | 3.3 |
| `auc()` with weights | 123.4 | 37.6 | 3.3 |
| `brier()` | 24.4 | 1.4 | 17.1 |
| `brier()` with weights | 25.0 | 3.6 | 6.9 |
| `logLoss()` | 32.1 | 10.7 | 3.0 |
| `logLoss()`, Poisson | 76.6 | 55.8 | 1.4 |
| `rmsle()` | 32.2 | 9.0 | 3.6 |
| `recall()` | 18.1 | 0.9 | 20.1 |
| `calibration_table()` | 55.0 | 8.1 | 6.8 |
| `ranking_curves()` | 119.8 | 43.8 | 2.7 |
| `gains_table()` | 155.0 | 47.2 | 3.3 |
| `mauc()`, 100,000 rows by 10 classes | 42.0 | 15.4 | 2.7 |
| `mlogLoss()`, 100,000 rows by 10 classes | 12.1 | 9.7 | 1.2 |
| `modelMetrics()` with `auc`, `brier`, `recall` and `ece` | 91.5 | 17.2 | 5.3 |
| The same in 100 groups | 156.2 | 66.6 | 2.3 |

Median milliseconds for one call on one million scores, on an Apple M1 Max with
the default R compiler flags. "Before" is integration at 64ad2a5. All 23 calls
were also timed at 1,000 and 100,000 rows. None needed a review under the rule
in [Measurements](#measurements).

## What changed

| Step | Before | Now | Fallback, with the same result |
| --- | --- | --- | --- |
| Check the rows and add up weights and cells | One row at a time | [Blocks of 512 rows](../../src/core/scan.hpp) in loops without branches | Any block with a missing, invalid or ungrouped row goes through the earlier row loop, which also words the error |
| Sum losses and squared errors | Rescale every term by a power of two | [Sixteen compensated sums](../../src/core/blocks.hpp) side by side | Any block with a term or weight outside 2^-300 to 2^300 uses the earlier [scaled sum](../../src/core/residuals.hpp) |
| AUC on continuous scores | Sort row numbers within ranges | [Copy each class into ranges](../../src/core/auc.hpp), then compare the few pairs in a range directly | Sort both classes in full if the ranges are uneven |
| Weighted AUC, curves and gains | Sort row numbers, or 24-byte records | [Deal 16-byte records into ranges](../../src/core/ordering.hpp) and sort each range | One full sort |
| Tables of fixed cutoffs | Sort the scores | Find each row's place among the cutoffs | None needed |
| Calibration | Six scaled sums per row | Counts and two plain compensated sums | The scaled sum, as above |
| Curve points | Always built | Built only for `ranking_curves()` and `details = "curves"` | None needed |
| Row mask and group keys | One vector per step | No mask if every row is kept, one integer code per key column | None needed |

Dropped rows cannot move a bit of a loss. Blocks are refilled from the rows
that survive, so `mse(y, x, na_rm = TRUE)` has the same bits as `mse()` on the
complete rows.

## Portable code or processor instructions

[kernels.cpp](kernels.cpp) times the three hottest kernels as a row loop, as
the portable blocks above, and with NEON or AVX2 instructions.

Milliseconds per million rows at `-O2`, without processor flags:

| Kernel | Form | Apple M1 Max, clang 17 | AMD EPYC 7763, GCC 15 | AMD EPYC 7763, clang 21 |
| --- | --- | ---: | ---: | ---: |
| Check rows | Row loop | 1.26 | 2.17 | 3.54 |
| | Blocks | 0.49 | 0.32 | 0.50 |
| | NEON or AVX2 | 0.42 | 0.30 | 0.30 |
| Sum squared errors | Row loop | 7.24 | 8.74 | 14.7 |
| | Blocks | 0.80 | 0.90 | 1.03 |
| | NEON or AVX2 | 0.50 | 0.47 | 0.46 |
| Compare pairs for AUC | Row loop | 18.0 | 22.2 | 21.8 |
| | Blocks | 1.22 | 2.31 | 1.33 |
| | NEON or AVX2 | 1.09 | 0.82 | 0.99 |

**Rule.** Use processor instructions only if they take at least a quarter off
the median time of a public call at one million rows, on both arm64 and x86-64
measured natively, with the same bits. Each one needs a second implementation,
its own tests and, on x86-64, a check of the processor at run time.

**Result.** The package keeps the portable blocks. On arm64 the best case is
`brier()`, where NEON would save 0.3 of 1.4 ms, or 21%. AVX2 would save up to
1.5 ms of an AUC on x86-64, and that gap stays open. Revisit it if x86-64 calls
become the bottleneck in MM-25.

GCC needed one more step. At `-O2` it vectorizes a loop only if it knows the
length, so a full block of 512 rows has its own loop. Before that, GCC 13 and 15
took longer to check a block (3.4 ms) than to loop over its rows.

Nothing here sets a compiler flag. The package has no `Makevars`, no
`-march=native` and no fast-math. [kernels.sh](kernels.sh) lists the loops each
compiler vectorizes at `-O2`. Results do not depend on that choice, because the
sixteen parts are fixed in the code.

## Measurements

[trace.sh](trace.sh) installs nothing. It runs each library in fresh R sessions,
in alternating order, with three sessions of three batches for each call. Inputs
are [seeded](workloads.R). Bytes are R allocations from `Rprofmem()`, and leave
out C++ working memory. Peak memory is the whole R process, inputs included, so
compare it with the `none` row, which only builds the inputs.

A change needs a review if all three sessions show it: more than 10% and 0.1 ms
slower, or 15% more peak memory. The first version of this work failed that
rule. `gains_table()` took 0.56 ms instead of 0.39 ms on 1,000 rows, because R
converts data frame columns one at a time. It now takes 0.09 ms.

## Limits

- Poisson log loss still calls R's `dpois()` for every row, and log loss calls
  the system logarithm. They gain the least.
- AUC and curves on very uneven scores still need a full sort.
- Grouped reports still copy each group once. MM-24 works on groups.
- `auc()` with weights uses 16 bytes of C++ working memory per row, and the
  partition uses 8.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-23/verify.R
sh tools/mm-23/kernels.sh artifacts/kernels
mkdir -p artifacts/before/src artifacts/before/library
git archive 64ad2a5 | tar -xf - -C artifacts/before/src
R CMD INSTALL --library=artifacts/before/library artifacts/before/src
sh tools/mm-23/trace.sh artifacts/before/library artifacts/library artifacts/trace
```

The trace takes about two minutes.
