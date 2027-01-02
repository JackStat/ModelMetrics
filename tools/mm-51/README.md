# MM-51 · ModelMetrics 2.0 evidence index

**HOLD · 1 January 2027.** The maintainer confirmed that no 2.0 candidate exists yet.
[MM-28](../mm-28/README.md) has since compared a beta archive, 1.99.0, with 1.x. It
isn't the release candidate.
The independent reviewer, backup and technical sign-off remain pending.
Tyler Hunt owns release review. The next review is tentatively 8 January 2027.

## 2.0 release decision

There is no 2.0 source digest, tag, CRAN release, platform matrix or approval to
record. MM-28 (beta compatibility), MM-29 (downstream and portability review)
and MM-30 (release documentation) remain open. The [MM-49 maintenance
review](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/README.md)
is on hold on a separate 1.x branch. Its archive and decisions cannot qualify
2.0. Keep MM-31 blocked.

This index covers public scalar metrics, fitted methods, classification
decisions and planned combined reports. Users should review affected model
comparisons, rankings and acceptance decisions. Retain original predictions,
row alignment, event coding, weights and cutoffs. For affected fitted CE
reports, use [explicit decisions](../mm-46/README.md) and recalculate from
the original rows before reuse. See the [migration table](../mm-02/migration.md)
for the other known input and result changes.

| Check | Evidence available and remaining 2.0 work |
| --- | --- |
| OV-01 Support | [Reporting route](../mm-47/README.md) and [dated triage](../mm-47/triage.md) record the monitored mailbox and tested tracker. Confirm backup, response policy and reporting links on the released page. |
| OV-02 Reference | The [synthetic hand calculation](inputs.md) gives two errors in eight. Recheck the exact candidate against independent answers. Atorus inputs, original version, environment and reuse permission are unknown. |
| OV-03 Adapters | [Integration results](evidence/integration-6a1e99d/interfaces.tsv) and [boundary cases](evidence/integration-6a1e99d/boundaries.tsv) exercise the development build. Resolve every differing result and document intended rejections. Obtain method-by-method review on the candidate. |
| OV-04 Documentation | [Input and example map](inputs.md) links current helpers, help topics and limits. Map every new input and changed default, test the release site and confirm the change table and benchmark links. |
| OV-05 Build | [Archive identity](evidence/identity.txt), [dependencies and licenses](evidence/dependencies.tsv) and [build checks](evidence/checks.txt) cover a rehearsal. Repeat for 2.0 with full manual, incoming, license and downstream review. |
| OV-06 Quality | [MM-50 evidence](../mm-50/README.md) covers the internal sweep. Review coverage by file, sanitizer output, serial and parallel repeatability, all platforms and any exclusions on one frozen 2.0 build. |
| OV-07 Change control | No approval. Have a second person [repeat the audit](reproduce.md) in a clean library, compare the digest and source, and sign each result. Any replacement archive requires fresh evidence. |
| OV-08 External status | See [external status](#external-status). Record an authorized request, receipt, assessment and published inclusion as separate events. |

## Current development fixtures

After MM-09, the [tree cases](inputs.md#tree-fixtures-after-mm-09) use
classification probabilities for binary metrics and add four checks that
regression trees are rejected. MM-19 adds [nine threshold diagnostics](inputs.md#threshold-diagnostics-after-mm-19)
to the 116-case rehearsal. The [ranking fixtures](inputs.md#ranking-fixtures)
bring the audit to 128 cases. MM-16 adds [three multiclass checks](inputs.md#multiclass-fixtures-after-mm-16)
and compares class names. MM-20 adds [combined reports](inputs.md#combined-reports-after-mm-20),
MM-21 adds [two grouped checks](inputs.md#grouped-reports-after-mm-21) and
MM-22 adds [three calibration checks](inputs.md#calibration-after-mm-22),
for a current total of 142. Follow the
[reproduction instructions](reproduce.md) to repeat either earlier
112-case rehearsal with its original fixtures.

The CI review job runs the installed-package audit with `--check-cases`.
Missing examples or help topics, numerical differences, unexpected warnings
and unexpected errors fail the job. Signature changes still appear in
`HOLD` for independent review. A passing development check does not
approve a release.

## Integration rehearsal on 1 January 2027

The [integration archive](https://github.com/JackStat/ModelMetrics/actions/runs/53221784196/artifacts/18433309122)
at [6a1e99d](https://github.com/JackStat/ModelMetrics/commit/6a1e99d6d21186b212ebf6961ea1730ea34ffb07)
is development 1.2.3. All 58 files passed the [source comparison](evidence/integration-6a1e99d/identity.txt).
The hosted Ubuntu release suite passed 365 assertions without warnings or skips.
A clean local installation of the same archive passed the package suite.
The [112-case audit](evidence/integration-6a1e99d/summary.txt) then exited 1 as expected.

| Development archive | Matches | Expected rejections | Cases requiring review |
| --- | ---: | ---: | ---: |
| Original MM-50 build, `c975d02` | 71 | 3 | 38 |
| Integration, `6a1e99d` | 76 | 6 | 30 |

The same 112 IDs were compared. Five [fitted CE methods](evidence/integration-6a1e99d/interfaces.tsv)
now match independent decisions for GLM, mixed model, boosting, forest and tree fits.
The example GLM returns 0.25. A linear model and the [regression tree and Poisson cases](evidence/integration-6a1e99d/boundaries.tsv)
now raise the expected errors. No other case changed status.

The [30 remaining cases](evidence/integration-6a1e99d/HOLD) include 26 numerical differences,
two unexpected errors and two missing or incorrect rejections. Some test proposed
behavior. These counts do not measure distinct defects. The [signatures](evidence/integration-6a1e99d/signatures.tsv)
are unchanged and all help aliases are present. See the [dependency inventory](evidence/integration-6a1e99d/dependencies.tsv)
and [reproduction steps](reproduce.md). Independent sign-off and a 2.0 candidate remain pending.

## Original rehearsal on the development archive

The [MM-50 Linux release artifact](https://github.com/JackStat/ModelMetrics/actions/runs/53218653233/artifacts/18431684470)
contains **ModelMetrics 1.2.3**, built at [c975d02](https://github.com/JackStat/ModelMetrics/commit/c975d025cda65541aa8d63d0f5b9b44505d8c07a).
SHA-256 of the source tarball is
`d3d9bfb44e5ae24aa3e9056be7c6188b9021bb4dfd494c782ba4eba460710e0c`.
The [source comparison](verify.py) matched 57 files, allowing R to fold
DESCRIPTION fields and add packaging metadata. [Negative controls](evidence/guards.txt)
rejected a wrong digest, a different commit and 1.x input in release mode.

Three separate local installations of those bytes produced identical
[results](evidence/summary.txt), signatures, dependency inventory and
[review queue](evidence/HOLD). They were automated runs by the same operator.
All 25 exports and 57 registered S3 methods have a help alias and one
executable comparison each. The [signatures](evidence/signatures.tsv)
are unchanged from the MM-01 development baseline.

All five hosted builds and the local check of the Linux archive passed
295 assertions each. The hosted jobs built separate archives. Windows
used CRLF line endings in 47 additional text files. No other payload
differences were found after accounting for generated DESCRIPTION metadata.
All builds flagged the old DESCRIPTION date. R-devel also requested native
symbol enforcement. Review the generated wrappers and registration together
before changing that setting. The checks omitted manual generation and
remote incoming checks.

| Local comparisons | Matched | Expected errors observed | Require review |
| --- | ---: | ---: | ---: |
| Exports and methods | 66 | 0 | 16 |
| Additional input and boundary cases | 5 | 3 | 22 |
| Total | 71 | 3 | 38 |

Of 112 cases, 31 produced a different number, two raised an unexpected
error and five failed the expected rejection check. These are case counts.
Several exercise the same underlying behavior, and some target proposed
2.0 options. They do not establish 38 distinct defects.

[GitHub Actions](https://github.com/JackStat/ModelMetrics/actions/runs/53218653233)
ran the existing package tests and [known-discrepancy review](evidence/hosted-review.txt).
The new 112 comparisons ran locally. The hosted check recognizes 25 known
differences and fails on unexpected changes. Passing that check does not
resolve the differences. The local numerical audit exits nonzero on this archive.

Tyler should retain the exact source and review logs privately before
Actions artifacts expire. Exclude private correspondence and customer data
from shared evidence. If a regression reaches users, suspend distribution,
restore the last reviewed compatible build, publish affected versions and
recalculation guidance, and repeat the audit. Record the final tag, CRAN
source URL and digest, tracked differences and links to public evidence
after release.

## External status

As of 1 January 2027, [CRAN](https://cran.r-project.org/package=ModelMetrics)
lists 1.2.2.2. The [Atorus case study](https://www.atorusresearch.com/real-package-validation-beyond-cran/)
describes a fitted CE problem and support gaps. The [future package
list](https://www.atorusresearch.com/openval/openval-packages/) lists
ModelMetrics for OpenVal2027.03.00. Package version, snapshot, supported
systems, runtime, reassessment and inclusion remain unconfirmed. No verified
contact date, receipt or new correspondence is recorded. Keep the
[maintenance draft](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/atorus-draft.md)
separate from any 2.0 request.
