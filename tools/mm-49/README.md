# MM-49 · Maintenance release review

**HOLD · 1 January 2027** · Owner and archive custodian Tyler Hunt · Next review **8 January 2027, tentative**. Backup, second reviewer and approval are pending.

The fitted classification error correction passed on all five platforms.
Six comparisons outside the fitted methods still disagree with the proposed
numerical contract. The same discrepancies occur in the released package.
Keep the release on hold until they are resolved and an independent reviewer
has inspected the exact archive and signed off on each method.

## Which build was reviewed?

| Source | Identification and disposition |
| --- | --- |
| [CRAN](https://cran.r-project.org/package=ModelMetrics) | [Released 1.2.2.2](https://cran.r-project.org/src/contrib/ModelMetrics_1.2.2.2.tar.gz) · SHA-256 `5e06f1926aebca5654e1329c66ef19b04058376b2277ebb16e3bf8c208d73457` |
| [First run](https://github.com/JackStat/ModelMetrics/actions/runs/53215340738) | 1.2.2.3 at `64f2607` · Superseded after a [Dyn4cast failure](evidence/dyn-first.txt). Do not distribute. |
| [Review source](https://github.com/JackStat/ModelMetrics/actions/runs/53215859968/artifacts/18430719071) | 1.2.2.3 at [ee258be](https://github.com/JackStat/ModelMetrics/commit/ee258bea1f50d0fa46113a665f2c98773d4176a8) · SHA-256 `2bd3db46cf375a523bc691ede8f147507aa92026bd2a73cb6cca88b91cb86394` |

No release tag, submission or CRAN artifact exists for this candidate.
[GitHub Actions](https://github.com/JackStat/ModelMetrics/actions/runs/53215859968)
retains artifacts for a limited time and may require authentication.
Both archives and their manifests are cached locally under the run IDs.
Retain the bytes privately before expiry. The [automated comparison](evidence/archive.txt)
verified 52 files. Only MD5 and the generated Packaged, Author and Maintainer
fields differed from Git. The revision changed AUC input handling, NEWS and
the regression test. Independent archive comparison remains open.

## Why the release is on hold

The [release checks](blockers.R) compare the [baseline](evidence/blockers-base.txt)
and [candidate](evidence/blockers-candidate.txt) with the
[MM-02 definitions](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-02/README.md)
using absolute tolerance 1e-12. These checks are separate from the hosted suite.

| Condition | Both builds | Reference |
| --- | ---: | ---: |
| Specificity with the negative at exactly 0.5 | 0 | 1 under the strict event rule |
| Gini with every score tied, in either row order | −1 or 1 | 0 in both orders |
| Poisson loss for count and mean 5 | 5.787492 | 1.740302 from `-dpois(5, 5, log = TRUE)` |
| AUC with class columns named in reverse order | 0 | 1 after matching names |
| Log loss on those same columns | 1.956012 | 0.164252 from probabilities 0.8 and 0.9 |

Tyler owns triage of these results and the [other observed edge cases](evidence/known-results.txt).
Resolve the input conventions, implement and test the corrections, and rerun the
checks on any replacement archive. Review affected reports against explicit
reference calculations before relying on them. The 1.x patch leaves the
existing vector interface in place. Validate lengths, order and encoding
before use.

## Who should recalculate?

[MM-46](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-46/README.md)
confirmed affected fitted calls on CRAN 1.2.2.2 and development 1.2.3
(`3da8b84`). Earlier versions remain unverified. Recompute fitted CE and any
dependent model rankings, acceptance decisions or reports. Include callers
such as Dyn4cast. Recheck any use of the superseded candidate after ranking.

Keep the original evaluation rows, event, cutoff and prediction source.
Align the truth and predictions, then compare numeric decisions to the truth
with `mean(y != as.integer(p > 0.5))` for the default binary rule.
Use explicit decisions for other cutoffs, cost rules and unsupported models.
The two-vector call still compares labels literally. Correctly encoded label
calls need no change for this repair. See the [method table](methods.md) and
[migration notes](../../NEWS.md).

## Evidence and open actions

| ID | Result on 1 January and remaining work |
| --- | --- |
| OV-01 Support | [MM-47](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-47/README.md) records the monitored private route and [issue review](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-47/triage.md). [DESCRIPTION](../../DESCRIPTION) contains URL and BugReports. Confirm backup, policy and reporting guidance in the maintenance README. |
| OV-02 Reference | [Eight synthetic rows](evidence/probe-base.txt) gave fitted CE 1 against two mistakes out of eight. The [candidate](evidence/probe-candidate.txt) gives 0.25 for both calls. Original Atorus inputs, version, environment and reuse permission remain unknown. |
| OV-03 Adapters | [Matrix](METHODS.csv) and [controls](methods.md) cover five supported fits, explicit rejections and label decisions. Every human sign-off remains open. |
| OV-04 Documentation | [Interface inventory](evidence/api.txt) matches all 25 exports and 57 registered S3 signatures and help aliases across builds. [CE help](../../man/ce.Rd) has worked examples. Mapping every other method to numerical cases and documented assumptions remains open. |
| OV-05 Build | [Local check](evidence/check.txt) returned OK. [Dependency and build review](checks.md) lists toolchain, licenses, targeted downstream checks and limits. Complete manual generation, incoming checks and broader downstream testing before submission. |
| OV-06 Quality | [Five hosted checks](evidence/platforms.txt) passed with notes. [Coverage](evidence/coverage.txt) and [UBSan](evidence/ubsan.txt) supplement the numerical tests. Resolve the R-devel registration note, rerun with Pandoc and address the skipped empty test. |
| OV-07 Change control | Hold. Tyler should retain the prior source, obtain independent review, resolve each blocker and [repeat the checks](reproduce.md) on the final bytes. Any change reopens sign-off. |
| OV-08 External status | [Atorus case study](https://www.atorusresearch.com/real-package-validation-beyond-cran/) and [future list](https://www.atorusresearch.com/openval/openval-packages/) indicate a planned listing for OpenVal2027.03.00. Reassessment, eligible snapshot, runtime, systems and inclusion are unconfirmed. [Follow-up draft](atorus-draft.md) is unsent. No verified contact date or receipt. Revisit at the tentative review. |

If a regression appears, stop distribution, restore the pinned baseline where
needed and use independently calculated labels for CE. Preserve both outputs,
notify affected users through the approved route and recalculate before reuse.
At release, confirm the [public tracker](https://github.com/JackStat/ModelMetrics/issues),
append the tag, exact CRAN version, source URL, digest and differences from
the reviewed archive. Record any external request, receipt, decision and
published scope separately. Keep private logs and correspondence out of public evidence.
