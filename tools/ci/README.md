# MM-04 · Package checks and documentation preview

[Workflow](../../.github/workflows/checks.yaml) · [Local check results](evidence/checks.txt) ·
[Coverage by file](evidence/coverage.txt) · [Known discrepancies](evidence/review.txt)

## Reproduce locally

Run from the repository root with R, its package build tools, Pandoc, Git,
make, curl, shasum and a C++17 compiler. Install Rcpp, testthat
and rcmdcheck. The review also uses jsonlite, randomForest, gbm, lme4 and
rpart. Coverage and rendering require covr, pkgdown and xml2. Allow network
access for the initial Catch2 download and pkgdown release metadata.

```sh
Rscript --vanilla tools/ci/build.R
sh tools/ci/failure-proof.sh
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize CXX=clang++
sh tools/ci/review.sh
sh tools/mm-10/openmp.sh  # Separate diagnostic install with OpenMP support
COVERAGE_BASE=$(git rev-parse f4ebfa3) Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/ci/preview.R
```

Build again after changing package sources. The build checks the archive
manifest, installs into `artifacts/library` and runs the [CE example](../../R/ce.R).
The failure demonstration substitutes 0.75 for 0.25 in a disposable copy
of the archived test. It requires a failing assertion showing both values,
then runs the original test. Run `Rscript --vanilla tools/ci/label-test.R --wrong`
by itself to observe the nonzero exit.

The package check runs with `--as-cran --no-manual`. Errors, warnings and
incomplete runs fail. Notes need review. Set `_R_CHECK_CRAN_INCOMING_REMOTE_=true`
for the remote submission checks at release time. Large benchmarks, generator
scripts, the prototype, team handoff, CI tools and generated files stay outside
the source package. The native target checks the SHA-256 of Catch2 v2.13.10
before compiling the same serial label comparison that R calls.

## Review the results

The check matrix covers Linux (release, oldrel-1 and devel) and Windows
and macOS (release). The local run covers Apple Silicon only. Each matrix
job retains its archive, manifest, session and logs. The Linux review job
also retains `metric-review`, `coverage` and `pkgdown-preview`. Open
`docs/index.html` locally or `index.html` in the extracted preview. The
render check looks for 0.25 in the CE reference output. Publishing and a
canonical URL remain pending.

The [MM-11 ranking review](../mm-11/README.md) checks the installed
archive against three independent AUC references. The review job saves
`ranking.txt` and, on numerical disagreement, `ranking-failure.rds`
in the `metric-review` artifact.

The [MM-14 curve review](../mm-14/README.md) checks both PR conventions,
full and partial ROC area, and signed KS against direct threshold counts.
The job saves `ranking-curves.txt` in the review artifact.
The [MM-15 gains review](../mm-15/README.md) compares weighted selections
with direct row filters and curve points. Its results are in `gains.txt`.
The [MM-16 multiclass review](../mm-16/README.md) compares both means
and named class areas with direct weighted pair counts. The review
artifact includes `multiclass-auc.txt`.
The [MM-20 combined review](../mm-20/README.md) compares mixed binary and
multiclass requests with the contract fixtures and direct calculations.
Its results are in `combined.txt`.
The [MM-21 grouped review](../mm-21/README.md) checks each group, the pooled
value and both group means against direct calculations. Its results are in
`grouped.txt`.
The [MM-22 calibration review](../mm-22/README.md) checks every bin, ECE and
the observed-to-expected ratio against direct sums, alone and by group. Its
results are in `calibration.txt`.
The [MM-23 performance review](../mm-23/README.md) compares both paths of
every block kernel with direct sums and average ranks. Its results are in
`block-kernels.txt`. The native job also times three kernels on the hosted
processor and lists the loops the compiler vectorized, in `kernels-x86`.
The [MM-24 thread review](../mm-24/README.md) checks grouped and multiclass
values on 1, 2, 4 and 8 threads against direct calculations. Its results are in
`threads.txt`. The native job runs the worker tests with the thread sanitizer
and times the scheduler next to OpenMP, also in `kernels-x86`.
The review also checks that the tables in the [MM-25 benchmark](../mm-25/README.md)
and its article match the recorded results. A [separate workflow](../../.github/workflows/benchmarks.yaml)
measures them again when the benchmark scripts change.
The [MM-26 documentation review](../mm-26/README.md) runs every help example and
compares the results with the comments beside them, in `help-pages.txt`. After the
preview, the job renders the themed site and checks links, headings, labels and
equations on every page. Download it as `themed-site`.
The [MM-27 guide review](../mm-27/README.md) runs the code of the five guides,
checks the table of metrics against the functions, and compares the probability
demo with R on 1,002 cases. Its results are in `guides.txt`.
The [MM-28 workflow](../../.github/workflows/downstream.yaml) builds one archive and
compares it with both 1.x builds and in the packages that use ModelMetrics. It takes
about 40 minutes and runs when its scripts change, or by hand from the Actions tab.

The [MM-02 examples](../mm-02/migration.md) and [MM-46 models](../mm-46/README.md)
run against the private installation. See `artifacts/review/` for the full
transcript, predictions, independent counts and versions. The [weighted ranking review](../mm-13/README.md)
compares the installed package with signed pairs and literal replication.
All six [numerical checks](../mm-49/blockers.R) must pass, including both
orders of tied binary Gini. Results are saved in `weighted-ranking.txt`
and `numerical-checks.txt` in the review artifact.
The targets include proposed 2.0 options. For linear models, regression trees
and Poisson or Gaussian GLMs, the target is a model-specific rejection.
The numeric cutoffs in MM-46 for regression fits are diagnostics only.
Fitted classification error must match the independent counts for supported
models. Legacy fitted results fail this check. The historical evidence files
record the original MM-04 run before this repair.

## Coverage review

Aim for full line coverage. The proposed review threshold is **95% of changed
instrumented lines in each language**. Review every miss and add a regression
test for each defect and critical branch even above that threshold. The
threshold is advisory. The base defaults to HEAD for local edits. CI uses
the PR base, the previous push SHA or the merge base with master.

The reports in `artifacts/coverage/` include raw covr data, separate R and
native TSV files with hit counts and change flags, and a summary of misses.
They measure the package tests on the unpacked archive, excluding generated
Rcpp wrappers. Standalone Catch2 and optional model probes run separately.

- All nine changed native lines ran, including the length guard and both
  comparison outcomes. The R edits changed documentation only.
- The remaining native misses are in the alternate ranking and AUC routines.
  The legacy `length(actual > 10000)` branch selects `auc3_` for every
  nonempty input. Review dispatch, ties and missing ranks before retaining
  or retiring the other paths.
- The R misses include fitted adapters, unsupported families and input
  handling in the files listed in the [coverage report](evidence/coverage.txt).
  Add required model and validation tests with the corresponding repairs.
  The separate model review does not increase the package coverage numbers.
