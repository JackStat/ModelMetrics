# MM-03 · Installed R AUC baseline

**1 January 2027.** On this Apple M1 Max, the prototype agreed exactly
with the average-rank reference and both installed packages across all
48 comparisons. None required quarantine. The stock implementation also
returned the same answer in all 400 calls using [issue #29](https://github.com/JackStat/ModelMetrics/issues/29).
Separate runs of the original team script reproduced all 12 reference
values per build within 1e-12. Only the instrumented run supplied the
timings below.
These are measurements of an experimental function on one machine.
The package and its exported methods are unchanged.

## One million rows

Median milliseconds per R call at the installed data.table default.
Each pair uses the same scores, outcomes and independent expected AUC.
The two prototype columns come from separate R sessions.

| Scores | CRAN 1.2.2.2 | Prototype | GitHub 1.2.3 | Prototype |
| --- | ---: | ---: | ---: | ---: |
| Continuous | 84.32 | 7.35 | 84.01 | 7.23 |
| Skewed | 81.78 | 8.85 | 79.62 | 8.50 |
| Four decimals | 55.89 | 1.76 | 56.55 | 1.83 |
| Whole numbers 0–1000 | 57.43 | 1.60 | 55.04 | 1.62 |

The [full results](evidence/summary.tsv) include 100,000 and 5,000,000
rows, both settings, interquartile ranges and the ratio of package
median to prototype median. At one million continuous scores the CRAN
median was 11.47 times the prototype median. The difference was larger
for repeated scores, where the prototype uses a counting table.
Nine pairs per case support medians and quartiles. More trials are
needed to characterize the tail.

[Peak process RSS](evidence/memory.tsv) across the five-million-row cases
ranged from 321 to 385 MB for the package and 174 to 221 MB for the
prototype, in decimal units. Rprofmem recorded 167–207 MB per profiled
package call and zero R allocation bytes for the warmed prototype. Its
C++ buffers are outside Rprofmem's scope. Treat peak RSS as whole-process
evidence, including the inputs, runtime and warmup.

## Repeatability and interpretation

The [reported case](https://github.com/JackStat/ModelMetrics/issues/29)
uses seed 52, 100,000 independent uniform draws thresholded at 0.5 for
the labels, then 100,000 uniform scores. Each installed build returned
**0.50307777185083868** for all 100 calls per setting, matching base R
average ranks. The original Intel macOS and R-devel environment was
different. The reported variability remains unresolved.

This host has 10 cores and 64 GiB RAM. Both fresh installs used Apple
clang 17.0.0, SDK 15.5, GNU C++20 and -O2. The prototype used C++17 and
-O2 via Rcpp. R 4.6.2 ran on arm64 macOS 26.5.2. data.table 1.18.2.1 was
built without OpenMP. Its default and explicit one-thread setting each
used one thread with numeric rounding zero. These runs provide no
evidence about parallel scaling or the safety of threaded reductions.

The prototype accepts finite unweighted binary inputs with both classes
present. These measurements cover double vectors, class 1 as the event
and higher scores for the event. Model adapters, missing data, weights,
one-class behavior and end-to-end reports require separate review.
Keep the public API unchanged pending the MM-05 input contract, MM-10
threading checks, MM-11 references and MM-12 integration tests. MM-25
should repeat the comparison across platforms and document any regressions
before publishing performance claims.

## Evidence

[Reproduction and failure handling](reproduce.md) · [MM-01 source pins](../mm-01/evidence/sources.json)
· [Benchmark source hashes](evidence/sources.tsv)

| Installed build | Environment | Seeded inputs and references | Warmup and individual trials | Issue 29 |
| --- | --- | --- | --- | --- |
| CRAN 1.2.2.2 | [Session](evidence/cran-versions.txt) | [Inputs](evidence/cran-inputs.tsv) | [Times and AUCs](evidence/cran-trials.tsv) | [200 calls](evidence/cran-repeat.tsv) |
| [GitHub 1.2.3](https://github.com/JackStat/ModelMetrics/commit/3da8b8452deef2b0775348318b6f035ebf71765a) | [Session](evidence/github-versions.txt) | [Inputs](evidence/github-inputs.tsv) | [Times and AUCs](evidence/github-trials.tsv) | [200 calls](evidence/github-repeat.tsv) |
