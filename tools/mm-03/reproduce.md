# Repeating the MM-03 AUC comparison

Run from the repository root on macOS or Linux with Python 3.9+, Git,
R with memory profiling enabled, Rcpp, data.table, digest, a C++17 toolchain
and the headers required by the [baseline installs](../mm-01/README.md).
Use the team ZIP from the project handoff and the cached CRAN tarball.
The Git object for [3da8b84](https://github.com/JackStat/ModelMetrics/commit/3da8b8452deef2b0775348318b6f035ebf71765a)
must be present. A new destination prevents mixing runs. Allow space for
roughly 390 MB of uncompressed synthetic inputs plus the libraries, build
cache and logs. Run without other heavy workloads.

```sh
python3 -B tools/mm-03/run.py /path/to/ModelMetrics-2.0-Team.zip \
  tools/mm-01/.local/ModelMetrics_1.2.2.2.tar.gz artifacts/mm-03/replay
python3 -B tools/mm-03/test_review.py
```

[run.py](run.py) checks the [pinned hashes](evidence/sources.tsv) of the
CRAN archive and three prototype files. It builds the development tarball
from the full commit and installs each package in its own library.
[setup.R](setup.R) checks both the package location and loaded native
library, the expected version and zero data.table numeric rounding.
Only a disposable copy of the supplied driver is instrumented.

For each build the runner starts a fresh R session in the extracted
prototype directory with the following command.

```sh
Rscript --vanilla compare.R 100000 1000000 5000000
```

For a separate cross-check, extract a clean copy of the team's prototype
directory, change into it and run the same command twice. Set
`R_LIBS_USER` to the absolute path of the replay's `cran` library for the
first call and its `github` library for the second. Confirm the printed
versions and compare the CSV's AUC column with the saved references.
The original script collapses the two settings when the default is one.

The original candidate code, smoke tests, rank reference and input generator
are unchanged. [measure.R](measure.R) extends the paired loop to save
individual answers and times. It runs both thread settings even when they
coincide. Each size restarts the random sequence at seed 9917. For a
uniform draw `z`, the event probability is `0.02 + 0.5 * z^2`. The four
double score vectors are `z`, `z^4`, `round(z * 10000) / 10000` and
`round(z * 1000)`. Preserve the R version and generator when comparing
hashes. The input key uses `digest::digest(list(y, x), algo = "sha256",
serializeVersion = 2)`. The script checks it again after timing.

Trial zero warms both functions. Each of nine timed pairs alternates
the order, starting with the installed package in odd pairs. The time
is the elapsed milliseconds per call within a batch. At 100,000 rows
each batch has three calls and the raw field holds three comma-separated
answers. Larger batches have one call. Generation, compilation, explicit
garbage collection, validation of answers and writing logs are outside
timing. The R dispatch, allocations, automatic garbage collection and input
checks inside the functions are included.

[memory.R](memory.R) profiles a separate process per build, setting,
input and method. Both routes load the cached prototype and identical
saved inputs. After two warmups, Rprofmem records one call. It excludes
native heap allocations. The parent records whole-process peak resident
memory via wait4, converting Linux KiB to bytes. This includes R, libraries,
inputs and warmups. It cannot isolate a function's incremental working set.

## Investigate a failed check

[review.py](review.py) validates the matrix, input identity and measured
answers before writing ratios. To repeat only this step, copy the evidence
directory to a scratch location and run the following.

```sh
python3 -B tools/mm-03/review.py artifacts/mm-03/replay/evidence
```

Missing or duplicate observations, mismatched inputs and malformed timings
invalidate the summary. An unstable or incorrect answer excludes that pair
from the summary and returns a nonzero status. A failed issue 29 probe
excludes its entire build and setting. Retain the logs, inputs, versions,
settings and raw results. Repeat the same seed and case before investigating
compiler flags, parallel reductions, tie handling or validation. Do not use
quarantined data for performance comparisons.

The [negative controls](test_review.py) operate on temporary copies of
the recorded data. They also check that a clean review rebuilds the full
summary byte for byte.
