# MM-23 · Vectorization and memory

[Before and after](evidence/calls.tsv) · [Peak memory](evidence/memory.tsv) ·
[Kernels on arm64](evidence/kernels-arm64.txt) · [Kernels on x86-64](evidence/kernels-x86.txt) ·
[Independent review](verify.R) · [Checks](evidence.txt)

Same functions, arguments and results. Every metric takes less time, and
curves, gains and grouped reports take less memory. A sum can differ from
earlier development builds in its last digit, because it is now added up in
sixteen parts.

@@TABLE@@

Median milliseconds for one call on one million rows, on an Apple M1 Max with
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

@@KERNELS@@

**Rule.** Use processor instructions only if they take at least a quarter off
the median time of a public call at one million rows, on both arm64 and x86-64
measured natively, with the same bits. Each one needs a second implementation,
its own tests and, on x86-64, a check of the processor at run time.

@@VERDICT@@

Nothing here sets a compiler flag. The package has no `Makevars`, no
`-march=native` and no fast-math. [kernels.sh](kernels.sh) lists the loops each
compiler vectorizes at `-O2`. Results do not depend on that choice, because the
lanes are part of the algorithm.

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
