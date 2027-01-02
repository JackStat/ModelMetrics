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

@@TABLE@@

Milliseconds for one call on one million scores, on an Apple M1 Max. Most of
the gain comes on one thread, from the new row order described below.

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

@@BACKENDS@@

**Result.** The package uses C++ standard threads. They need no other package,
no OpenMP runtime, which Apple's compiler does not include, and no global
thread pool that could outlive a call or a fork. OpenMP and oneTBB start
their workers a little faster, by about 0.02 ms each. That only matters below
the crossover.

**Crossover.** Starting a worker takes about 0.02 ms. Each doubling of the
workers still takes a quarter off the time at 10,000 rows per worker, so that
is the minimum: two workers from 20,000 rows, four from 40,000. Smaller
requests run on one thread, whatever `threads` says.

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
  They set the floor in the table above.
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
