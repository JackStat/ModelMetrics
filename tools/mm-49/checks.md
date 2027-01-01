# Build and dependency review

[Decision](README.md) · [Repeat the checks](reproduce.md) · [Hosted results](evidence/platforms.txt)

## Archive and platform checks

The archive job built one source package. The five job logs each record the
same SHA-256. R release ran on Windows, macOS and Ubuntu. Ubuntu also ran
oldrel-1 and R-devel. Each reported 135 passes, no failures or warnings,
and the existing empty test at `test_logloss.R:109` skipped. All five fitted
results, label controls and rejection messages matched the [local run](evidence/review.txt).
Two local runs produced identical output.

Every hosted run lacked Pandoc for the top-level Markdown check. That step
passed locally. R-devel also requested `forceSymbols = TRUE`. The [generated
wrappers](../../R/RcppExports.R) call native routines by name. Update wrappers
and registration together, then retest all native calls before enabling symbol
enforcement. The maintenance patch leaves native code unchanged.

The [local installation and check](evidence/check.txt) used R 4.6.2 on arm64
macOS 26.5.2, Apple clang 17.0.0 (clang-1700.0.13.5), SDK 15.5 and
`-std=gnu++20 -fPIC -Wall -g -O2` without OpenMP. See the
[probe session](evidence/probe-candidate.txt), [model packages](evidence/review.txt)
and [305 recorded packages and licenses](evidence/licenses.txt).
The inventory includes test and downstream dependencies. It does not establish
license clearance. Local and hosted runs used `--as-cran --no-manual` with
remote CRAN incoming checks disabled. Repeat with a PDF toolchain and remote
checks available before submission.

## Instrumentation

covr 4.1.0 with package tests covered [189 of 301 R lines](evidence/R-lines.txt)
and [134 of 177 native lines](evidence/native-lines.txt), excluding generated
RcppExports wrappers. [CE coverage](evidence/coverage.txt) was 77/80 (96.25%).
Lines 125, 160 and 163 handle missing lme4, missing rpart and malformed tree
probability columns. The packages were present and the tree returned valid
columns. The changed ranking line in R/auc.R was exercised. A separate
[Apple clang UBSan build](evidence/ubsan.txt) ran the model probes and suite
with no sanitizer findings on those paths. The empty test still skipped.

## Reverse dependencies

The CRAN and Bioconductor package indexes yielded [nine direct consumers](evidence/dependencies.txt).
The [source inventory](evidence/source-hashes.txt) records byte sizes and SHA-256.
All nine namespaces loaded in separate [baseline](evidence/downstream-baseline.txt)
and [candidate](evidence/downstream-candidate.txt) sessions. These were targeted
checks. Full package checks and tests of every downstream path remain open.

| Consumer | Scope and disposition |
| --- | --- |
| Dyn4cast 11.11.28-3 | `MLMetrics` on the eight-row GLM now reports 0.25 instead of 1. Row names survive ranking. Two list-conversion warnings occurred on both builds. Recalculate prior fitted reports. |
| RaSEn 3.0.0 | Imported AUC returned 0.75 on both builds. |
| TSPred 5.1.1 | RMSE matched the direct square-root calculation on both. |
| interflex 1.4.1 | Imported log loss agreed with the direct calculation. |
| preciseTAD 1.24.0 | Imported MCC was 0.5 on both. |
| NHSRdatasets 1.0.0 | Two fitted AUC calls matched independent rank sums. |
| bigstatsr 1.6.2 | Inverted scores gave AUC 0.25 on both. |
| sGMRFmix 0.3.0 | Vignette-style AUC control returned 0.75 on both. |
| swag 0.1.0 | Namespace and control export only. No direct call found in scanned source. |

The direct CE calls found in the source scan were in Dyn4cast
`R/MLMetrics.R`, lines 198–199. Its AUC calculation could strip row names
from the fitted values. That caused an [alignment error](evidence/dyn-first.txt)
in the first archive. The revision ranks unnamed scores and retains the
caller's names. The [regression test](../../tests/testthat/test-fitted-ce.R)
also checks that genuinely misaligned rows still fail.

[Selected upstream tests](evidence/selected-tests.txt) passed for Dyn4cast,
interflex and bigstatsr on both builds. The separate caret/ranger control made
11 direct AUC calls per build and returned the same results.
