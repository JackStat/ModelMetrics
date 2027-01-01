# MM-01 · ModelMetrics baselines

Captured 1 January 2027 on macOS 26.5.2, Apple Silicon, R 4.6.2 and Apple clang 17.
Both source installs and all six observation processes exited successfully.
A second clean build of each source produced byte-identical API snapshots.
These observations describe existing behavior. Agreement between releases alone
does not establish statistical correctness.

## Evidence

| Build | Installed interface and observations | Environment | Installation |
| --- | --- | --- | --- |
| [CRAN 1.2.2.2](https://cran.r-project.org/package=ModelMetrics) | [Snapshot](evidence/cran-1.2.2.2/api.json) | [R session](evidence/cran-1.2.2.2/api-sessionInfo.txt) · [Description](evidence/cran-1.2.2.2/packageDescription.txt) | [Build log](evidence/cran-1.2.2.2/install.log) |
| [GitHub 1.2.3](https://github.com/JackStat/ModelMetrics/commit/3da8b8452deef2b0775348318b6f035ebf71765a) | [Snapshot](evidence/github-1.2.3/api.json) | [R session](evidence/github-1.2.3/api-sessionInfo.txt) · [Description](evidence/github-1.2.3/packageDescription.txt) | [Build log](evidence/github-1.2.3/install.log) |

[Source pins and checksums](evidence/sources.json) identify the CRAN tarball and
the full Git commit. CRAN's index checksum matched the downloaded archive.
The GitHub installation emitted a warning about skipping the Git archive's
global pax metadata header. Compilation and loading completed. Both builds used
the Homebrew libomp 22.1.1 header with no OpenMP compiler flag.

[Machine-readable comparison](evidence/comparison.json) covers 25 exports,
57 registered S3 methods and 79 observations per build. The two builds agree on
all registrations and 78 observations. The only signature change is
`confusionMatrix(..., use_names = FALSE)` on GitHub. Both default to an unnamed
2 × 2 double matrix. With `use_names = TRUE`, GitHub labels rows as predictions
and columns as actuals. CRAN rejects that argument. Matrix values in the
snapshots follow R's column-major order.

## Findings for review

- **Classification error (MM-46).** The eight-row binomial GLM has one error
  in each group of four at a strict 0.5 cutoff. Both builds returned 0.25 for
  `ce(y, labels)` and 1 for `ce(fit)`. See `inputs.glm`, `inputs.fitted`,
  `observations.glm_labels` and `observations["ce.glm"]`. The fixture is synthetic.
  Review event coding, scale and row alignment for each model before a repair.
- **Cutoff equality (MM-02).** For the separate vector fixture in `inputs`,
  two of four negatives score at or below 0.5. The matrix counts two true
  negatives, but `specificity()` and `tnr()` return 0.25. Review
  [open PR #33](https://github.com/JackStat/ModelMetrics/pull/33) before changing
  this rule. Document the boundary behavior and the naming option for migration.
- **Coverage.** [Fixture definitions](api.R) exercise the aliases, defaults,
  deliberately invalid calls and fitted methods across six model classes.
  The rpart sweep uses a regression tree for one prediction per row, plus a
  separate classification-tree call for `ce()`. The fitted values are observations,
  with full adapter validation and downstream package checks still outstanding.
- **Downstream inventory.** The [index snapshot](evidence/inventory.json)
  records versions and the only open pull request. Dyn4cast, RaSEn, TSPred,
  interflex and Bioconductor's preciseTAD import ModelMetrics. NHSRdatasets,
  bigstatsr, sGMRFmix and swag suggest it. The scan covers direct dependencies
  in the CRAN and Bioconductor software release indexes.

## Historical macOS crash

[Issue #23](https://github.com/JackStat/ModelMetrics/issues/23) reported a
segfault with Intel Sierra, R 3.4.3 and ModelMetrics 1.1.0. The crash did not
recur on this host. The original environment remains unverified.

[The reproduction](issue23.R) uses mtcars, seed 1234, five folds, ranger and
the original tuning grid with serial resampling. Installed caret 7.0-1 uses
pROC in its stock summary. A second process substitutes the reported
`ModelMetrics::auc()` call, logging each invocation. Both builds completed
11 direct calls including caret's preliminary evaluation.

| Build | Stock caret | Direct ModelMetrics |
| --- | --- | --- |
| CRAN | [Log](evidence/cran-1.2.2.2/caret.log) | [Log](evidence/cran-1.2.2.2/direct.log) |
| GitHub | [Log](evidence/github-1.2.3/caret.log) | [Log](evidence/github-1.2.3/direct.log) |

## Reproduce

From the repository root, use a POSIX shell with Git, curl, shasum, Python 3,
R and a working R C++ toolchain with `omp.h`. The recorded session files
list dependency versions. The two ModelMetrics installations are isolated
and share the same dependencies. Rcpp, data.table, jsonlite, randomForest,
lme4, rpart, gbm, caret, pROC and ranger must be available. For missing
packages, install into `.local/extras` as shown below.

```sh
cd tools/mm-01
mkdir -p .local/extras
# On the capture host only ranger and gbm were missing.
Rscript --vanilla -e 'install.packages(c("ranger","gbm"), lib=".local/extras", repos="https://cloud.r-project.org")'
sh run.sh
```

[run.sh](run.sh) verifies the CRAN SHA-256 on every run and caches the verified
archive at `.local/ModelMetrics_1.2.2.2.tar.gz` for the inventory check.
It archives the pinned Git tree
and prints a fresh run directory. Each run has its own `cran/`, `github/`
and `evidence/` folders. [observe.R](observe.R) checks the version, namespace
and loaded native library before each capture. Compare the new `api.json`
files with the archived snapshots for drift. [compare.py](compare.py) compares
the two builds within a run. A recorded error in a deliberate probe is data.
Process failures have separate exit codes. Local archives and installed
libraries are ignored by Git, and this directory is excluded from R builds.

After running the baseline, refresh the live inventory from this directory with GitHub CLI.
These commands write a new local report and preserve the original snapshot.

```sh
curl -fsSL https://cran.r-project.org/src/contrib/PACKAGES.gz -o .local/PACKAGES.gz
curl -fsSL https://bioconductor.org/packages/release/bioc/src/contrib/PACKAGES.gz -o .local/bioc.gz
gh api --paginate 'repos/JackStat/ModelMetrics/pulls?state=open&per_page=100' --jq '.[] | {number,title,html_url,base:.base.ref,head_sha:.head.sha,updated_at,draft}' > .local/pulls.jsonl
Rscript --vanilla inventory.R .local/inventory.json
```
