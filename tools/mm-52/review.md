# Maintenance review · 1 January 2027

Owner Tyler Hunt. Next review 8 January 2027, tentative. All dates here use
the maintainer's local calendar. CRAN supplies its own update timestamp.

## CRAN

[CRAN](https://cran.r-project.org/package=ModelMetrics) lists 1.2.2.2.
The [check table](https://cran.r-project.org/web/checks/check_results_ModelMetrics.html)
updated 2 January 2027 at 00:55:03 CET, or 1 January at 16:55:03 in Boise.
The [13 platform rows](evidence/cran.tsv) contain 11 OK results and two
[registration notes](evidence/details.txt) on R-devel Fedora with clang
and GCC. No check reports a warning or error.

Review the string-based [Rcpp calls](../../R/RcppExports.R) together with
the [native registration](../../src/RcppExports.cpp). Rebuild and exercise
all entry points before enabling forced symbol lookup. Track this separately
from the old DESCRIPTION date in development builds and from the numerical
review. Inspect the [clang log](https://www.r-project.org/nosvn/R.check/r-devel-linux-x86_64-fedora-clang/ModelMetrics-00check.html)
and [GCC log](https://www.r-project.org/nosvn/R.check/r-devel-linux-x86_64-fedora-gcc/ModelMetrics-00check.html)
again at the next review. Recheck URL and BugReports on CRAN after publication.

## Public queue and compatibility

The [issue queue](https://github.com/JackStat/ModelMetrics/issues) had 13 open
issues, all covered by the [MM-47 dispositions](../mm-47/triage.md).
There were five open pull requests at the initial check. No public issue
or PR was changed by this review.

- [#33](https://github.com/JackStat/ModelMetrics/pull/33) addresses cutoff
  equality. Verify the confusion matrix, specificity, MCC and kappa together.
- [#43](https://github.com/JackStat/ModelMetrics/pull/43) is the integration
  draft. [#44](https://github.com/JackStat/ModelMetrics/pull/44) and
  [#45](https://github.com/JackStat/ModelMetrics/pull/45) cover the fitted
  correction and maintenance evidence. Keep development and maintenance
  archive identities separate when reviewing these changes.
- [#46](https://github.com/JackStat/ModelMetrics/pull/46) includes an
  [MCC underflow correction](https://github.com/JackStat/ModelMetrics/commit/5aca4bd3420811d2f88c2748edd568545e2dc148)
  after the [benchmark and audit input](../mm-51/evidence/identity.txt).
  Retest weights 1 and 1e-200 with perfect, reversed and genuinely undefined
  predictions on the selected build. Refresh numerical, timing and memory
  evidence before attributing results to a newer revision.

## Development build verification

All seven [MM-51 jobs](https://github.com/JackStat/ModelMetrics/actions/runs/53219514750)
passed on `abca0cf`. Each of the [five platform checks](evidence/actions.txt)
passed 295 assertions with no skips. All flagged the old DESCRIPTION date.
R-devel also flagged native registration. The 57 package files matched
the commit after allowing R-generated metadata, field folding and Windows
line endings. The hosted review still recognizes 25 known differences.

The Ubuntu release archive was installed locally and tested with the
[MM-51 procedure](../mm-51/reproduce.md) in rehearsal mode. The audit
returned 1. The six result files matched the [previous rehearsal](../mm-51/evidence/summary.txt)
byte for byte. Of 112 cases, 38 still require review. The package remains
on hold. This check covers development 1.2.3 only.

## Remaining release work

- For [1.2.2.3](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/README.md),
  the five fitted binary examples passed. Resolve the six remaining
  comparisons covering specificity at equality, both Gini tie orders,
  Poisson loss and reversed multiclass columns for AUC and log loss.
  Recheck Dyn4cast and document how to recompute affected decisions.
- For 2.0, finish beta compatibility (MM-28), reverse dependency and
  portability checks (MM-29), and help, NEWS and migration examples
  (MM-30). Include unsupported model classes, missing rows, event selection,
  weights and cutoff ties in the [migration table](../mm-02/migration.md).
  Exercise the public combined evaluator and its diagnostics when available.
  Have an independent reviewer [repeat the audit](../mm-51/reproduce.md)
  on the exact candidate before MM-31 approval.

## Check CRAN again

From the repository root with R and xml2 installed, run the following.

```sh
Rscript --vanilla tools/mm-52/test-cran.R
Rscript --vanilla tools/mm-52/cran.R
```

The [monitor](cran.R) reads only the public check page. Supply a local HTML
file as the sole argument to replay a saved report offline. Compare the
displayed update timestamp with the last review. If the page is stale,
unavailable or incomplete, log an unknown status and retry. The script
ignores timing fluctuations. It compares versions, flavors, status, flags
and details, including changes to the text of an existing note.

Exit 0 means the reviewed snapshot still matches, including known notes.
Exit 2 means review the differences. Other failures require checking the
download or table format. Open the affected CRAN logs, record versions and
toolchains, reproduce new failures, then assign a disposition and follow-up
date. Update the saved rows and details only after review. The monitor
does not overwrite its baseline, post results or run on a schedule.
The [offline tests](test-cran.R) cover changes, new or missing platforms,
warnings, errors and malformed input.

## Next review

Append one entry per review with the following information.

- Date, owner, backup availability and next review date.
- CRAN timestamp, version, affected platform and log link, change since
  prior review, severity, mitigation, retest and disposition.
- New, reopened or overdue issues and pull requests. Link the public
  disposition and latest verified build for each numerical change.
- Candidate digest and release decision, dependency or documentation gaps,
  follow-up state by version and next packet refresh. Keep private references
  in the restricted record only.
