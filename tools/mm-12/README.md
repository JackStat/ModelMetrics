# MM-12 · Exact AUC fast paths

[Native implementation](../../src/core/auc.hpp) · [API](../../R/auc.R) ·
[Route tests](../../tools/ci/native.cpp) · [Package tests](../../tests/testthat/test-auc-routes.R) ·
[Checks](evidence.txt) · [Paired timings](evidence/timings.tsv) · [Peak RSS](evidence/peak.tsv)

## What changes for callers

`auc(y, x, sorted = TRUE)` requires scores to run in either direction after
omission and removal of zero mass. A change of direction is an error,
including on a one-class input. The default accepts any order. Use
`direction = "lower"` to favor smaller scores. Existing positional arguments
and fitted methods are unchanged. The new option is named and vector-only.

The serial kernel also evaluates each column of `mauc()`. Equal positive
weights cancel. Unequal weights still use class-normalized block masses
and can skip ordering when the caller supplies a valid hint. These routines
produce a scalar. They do not build ranks, ROC points or ordered cutoffs for
other consumers. Gini tie handling remains with MM-13.

## Exactness and dispatch

Every route counts twice the winning pairs. Each tie block contributes
`events * (2 * lower_non_events + tied_non_events)`. Integer counts stay
within the input length. The multiplication widens to 64 bits before the
product, whose total is at most half the square of the length. The public
and native entry points reject lengths above `INT_MAX` before conversion.
The native bridge reads logical, integer and double storage directly.

| Candidate | Selection and limits |
| --- | --- |
| Ordered | Scan monotone scores forward or backward, keeping complete ties. Constant extra space in the kernel. |
| Full sort | Sort row indices by original scores. Used for unordered inputs below 2,048 rows and on failed qualification. |
| Bounded | Count only verified integers from 0 to 1,000, including integer-valued doubles. |
| Grid | From 16,384 rows, try 10,001 slots for apparent four-decimal scores in [0, 1]. Each slot stores its first original value. Any different value in that slot discards the table and forces a full sort. |
| Sparse | If 128 sampled rows contain at most 124 distinct scores, count exact keys and sort them. Restart with the full sort on key 1,025. |
| Partition | Use at most 16,384 monotone ranges and one row-index array. Sort each range by original scores, then scan in range order. Fall back on an unusable span or scale or if a range exceeds a quarter of the input. No recursion or quadratic pair loop. |

Only the first 128 rows suggest a table. A near-grid value can suggest
a trial but never establishes equality. Full validation decides whether
to use the counts. The tests assert route selection as well as results,
including a last-row collision, sparse overflow, subnormal spacing, signed
zero, large spans, ties and the maximum representable pair count.

## Reproduce

From the repository root, build a separate MM-11 library at
[5585a27](https://github.com/JackStat/ModelMetrics/commit/5585a272914187e7ea5336aec885ab35bce35406).
Use an empty destination for each run. The installed comparisons need
Rcpp, digest, a C++17 compiler, memory profiling and the original team
ZIP. The [MM-03 hashes](../mm-03/evidence/sources.tsv) pin the two files.
Normal package checks and the installed review do not need this ZIP.

```sh
mkdir -p artifacts/base/src artifacts/base/library artifacts/prototype
git archive 5585a272914187e7ea5336aec885ab35bce35406 | tar -xf - -C artifacts/base/src
R CMD INSTALL --library=artifacts/base/library artifacts/base/src
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize
sh tools/ci/review.sh
for f in candidate.cpp auc_core.hpp; do
  unzip -p "$TEAM_ZIP" "*/prototype/$f" > "artifacts/prototype/$f"
done
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1
shapes=ordered,reversed,tied,integer,grid,sparse,uniform,skew,collision,cap,extreme
Rscript --vanilla tools/mm-12/benchmark.R artifacts/base/library artifacts/paired \
  1000,10000,100000,1000000,5000000 "$shapes"
sh tools/mm-12/peak.sh artifacts/base/library artifacts/memory
Rscript --vanilla tools/mm-12/summarize.R artifacts/paired artifacts/memory artifacts/results
```

[Inputs](inputs.R) use seed 9917, uniform `z` and event probability
`0.02 + 0.5 * z^2`. The two installed packages run in separate R sessions
on identical recipes. The [driver](benchmark.R) warms each method, checks
all three results against [independent average ranks](../mm-11/README.md)
and reverses execution order on alternate batches. Each batch times at least
300,000 rows, excluding input generation, interprocess communication,
explicit garbage collection and the [route probe](route.cpp). The unit is
milliseconds per call. Nine batches support median and IQR reporting.
The prototype skips the public R validation and dispatch. It provides a
diagnostic comparison for the narrower binary task.

The timings file reports the MM-12 route and maximum absolute difference
from average ranks across the three methods for each input. Bytes are
Rprofmem allocations for a warmed call and exclude C++ scratch storage.
[Peak RSS](peak.sh) includes R startup, input construction and one complete
call per fresh process. Review any median increase over both 10% and 0.1 ms
or any peak increase over 15% on three runs before enabling the route.
The larger multi-platform and competitor comparisons belong to MM-23.
