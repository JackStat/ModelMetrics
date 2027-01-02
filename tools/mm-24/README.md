# MM-24 · Threads for groups and classes

[Schedulers on arm64](evidence/backends-arm64.txt) · [Schedulers on x86-64](evidence/backends-x86_64.txt) ·
[Public calls by thread count](evidence/threads.tsv) · [Before and after on one thread](evidence/calls.tsv) ·
[Independent review](verify.R) · [Checks](evidence.txt)

`modelMetrics()` and `binaryMetrics()` accept `threads`. It shares out the
groups of `group_by` and the classes of a multiclass report. The default is one
thread, and the result has the same bits for any number.

```r
modelMetrics(y, p, c("auc", "ks"), group_by = loans["vintage"], threads = 4)
```

| One million scores, ms | 1 thread | 2 | 4 | 8 |
|---|---:|---:|---:|---:|
| AUC, Brier and log loss in 100 groups | 29.2 | 21.6 | 17.2 | 15.3 |
| AUC and KS in 100 groups | 46.9 | 30.3 | 21.9 | 17.6 |
| ECE and O/E in 100 groups | 19.7 | 16.3 | 14.6 | 13.7 |
| AUC and KS, half of the rows in one group | 49.9 | 33.4 | 33.3 | 33.0 |
| AUC and Brier in 50,000 groups | 30.8 | 30.1 | 26.8 | 26.6 |
| AUC and log loss for ten classes | 9.0 | 6.4 | 5.1 | 4.6 |

One thread is faster too, because of the new row order described below. These
are the calls that gained most.

| One million scores, one thread, ms | Before | After |
|---|---:|---:|
| Report by group | 70.3 | 26.9 |
| Report by group with KS | 79.4 | 47.7 |
| `mauc()` | 15.4 | 7.3 |
| `mlogLoss()` | 9.7 | 2.5 |

Medians on an Apple M1 Max. No call in the trace became slower by more than
the review threshold, and a report by group peaks at 186 MB instead of 219 MB.

## Choice of scheduler

[backends.cpp](backends.cpp) gives the same groups and the same kernel to four
schedulers: a serial loop, C++ standard threads, OpenMP, and oneTBB from
RcppParallel.

**Rule.** Written before this comparison, after a first look at public calls.

1. Each scheduler has to return the bits of the serial loop.
2. Take the one with the fewest dependencies among those within 10% of the
   fastest at two and four workers on one million rows.
3. Add it to the package only if four workers take at least 30% off a grouped
   public call on one million rows, and one worker costs less than 5%.

| One million rows in 100 groups, ms | 1 worker | 2 | 4 | 8 |
|---|---:|---:|---:|---:|
| arm64, standard threads | 18.5 | 9.7 | 5.1 | 2.7 |
| arm64, OpenMP | 18.6 | 9.6 | 5.0 | 2.6 |
| arm64, oneTBB | 18.7 | 9.6 | 5.0 | 2.7 |
| x86-64, standard threads | 19.7 | 10.1 | 6.9 | 7.2 |
| x86-64, OpenMP | 19.8 | 10.3 | 7.1 | 7.1 |

The serial loop takes 18.5 ms on arm64 and 19.7 ms on x86-64. The x86-64
machine is a hosted runner with four virtual processors and no RcppParallel.
Every scheduler returned the serial bits.

**Result.** The package uses C++ standard threads. They need no other package,
no OpenMP runtime, which Apple's compiler does not include, and no global
thread pool that could outlive a call or a fork. Four workers take 53% off the
AUC and KS report, and one worker costs nothing measurable. OpenMP and oneTBB
start their workers faster, by up to 0.06 ms per call. That only matters
below the crossover.

**Crossover.** Two workers add about 0.04 ms to a call, four 0.06 ms and eight
0.10 ms. At 10,000 rows per worker each doubling still takes 31% to 38% off
the time on arm64, so that is the minimum: two workers from 20,000 rows, four
from 40,000. Smaller requests run on one thread, whatever `threads` says. On
the x86-64 runner the step to two workers saves 48% at that size, but the step
to four saves 13% and eight workers gain nothing. More threads than physical
cores are of little use.

## How it works

One pass puts the kept rows of each group [next to each other](../../src/groups.cpp).
Every grouped kernel then reads one stretch of memory. This replaced a row index
per group and a copy per metric, and it is the faster serial path that one
thread uses.

[run_tasks()](../../src/core/workers.hpp) hands out the groups, largest first.

- Each group is scored by the same serial code and writes to its own slot.
  There is nothing to merge, so the number of workers cannot change a sum.
- Workers never call R. The calling thread takes groups like the others. Only
  it checks for interrupts and allocates R memory.
- The first error stops all workers. R sees it after every thread has ended.
- If the system refuses a thread, the workers that did start finish the work.
- `_R_CHECK_LIMIT_CORES_` caps the threads at two, as CRAN requires.

These changes also made the serial steps around the kernels faster: class
probabilities are checked in blocks, whole-number group keys are numbered
through a table, and detail tables are stacked by column.

## Limits

- Threads work on groups and classes. One group, or a binary report without
  `group_by`, uses one thread. So does a report with one very large group, once
  the others are done.
- Reading the keys, checking the rows and building the R tables stay serial.
  They set the floor in the first table. With 50,000 small groups they are most
  of the call, and eight threads save only 13%.
- Curve points and gains tables are built in R, one group at a time.
- `mauc()`, `auc()` and the other separate functions have no `threads` argument.
- [src/Makevars](../../src/Makevars) is new. It holds `-pthread`, which old
  versions of glibc need, and no other flag.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/mm-24/verify.R
sh tools/mm-24/backends.sh artifacts/backends
Rscript --vanilla tools/mm-24/threads.R artifacts/library artifacts/threads.tsv
make -f tools/ci/Makefile threads CXX=clang++
```

[trace.sh](../mm-23/trace.sh) from MM-23 compares the build before this change
with this one on one thread.
