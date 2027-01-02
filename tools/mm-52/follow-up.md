# Version follow-up · 1 January 2027

Tyler Hunt owns this record. **Next review and evidence refresh on 8 January
2027, tentative**, even with no reply. Also refresh on a changed build,
new finding, response, release or change to the published schedule.

## Demand and contact history

One independent assessment inquiry raised two fitted classification error
problems and asked about maintenance. It supports prioritizing the correction
and publishing clear reporting instructions. The examples in [MM-46](../mm-46/README.md)
are synthetic. The original inputs, versions and environment remain unknown.

No verified direct Atorus thread, OpenVal customer request or priority
ranking was available for this review. Keep the assessment reply separate.
The [Atorus article](https://www.atorusresearch.com/real-package-validation-beyond-cran/)
describes an earlier exclusion. The [future list](https://www.atorusresearch.com/openval/openval-packages/)
names ModelMetrics for OpenVal2027.03.00 without an exact package version.
Neither source establishes the current review outcome. The
[MM-45 status record](../mm-45/README.md) covers the released tables,
the pending contact decision and how to check the listing again.

Before contacting Atorus, check the monitored mailbox for an existing thread
and verify the recipient. Otherwise use the [public contact form](https://www.atorusresearch.com/contact/)
to reach OpenVal. Confirm whether customer sponsorship is needed. Interested
customers can rank their own requests through [Customer Success](https://www.atorusresearch.com/frequently-asked-questions-about-openval/).
Log only aggregate demand, requested version and confirmed priority here.

## OpenVal record

| Scope and evidence | Draft | Sent | Acknowledged | Exact version listed | Next action |
| --- | --- | --- | --- | --- | --- |
| [CRAN 1.2.2.2](../mm-46/README.md) | [Technical inquiry](drafts.md#technical-inquiry) | No | Unconfirmed | Unconfirmed | Ask which build and decision rule were assessed. |
| [1.2.2.3 maintenance candidate](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/README.md) | [MM-49 draft](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/atorus-draft.md) | No | Unconfirmed | Unconfirmed | Combine any initial questions into one inquiry. Resolve the release hold before sending a correction packet. |
| [Development 1.2.3](review.md) | None | No | Unconfirmed | Unconfirmed | Retain as an internal rehearsal only. |
| 2.0, no candidate | [Template only](drafts.md#after-publication) | No | Unconfirmed | Unconfirmed | Await a reviewed archive, then open a separate record. |

For each actual release, append a row for the exact version and source
digest. Record send date and channel only after transmission, receipt date
only with evidence, and the released list URL, OpenVal edition and verified
package version only after checking the entry. Track review scope, deferral,
findings and resolution separately. Acknowledgement alone establishes receipt.
Keep earlier entries when a snapshot changes. Keep private proof outside Git.

## Published windows to confirm

| OpenVal edition | Request cutoff | Release | Follow-up |
| --- | --- | --- | --- |
| 2027.03.00 | 30 Oct 2026 | 12 Mar 2027 | Cutoff passed. Ask if the planned entry is active and what version it covers. |
| 2027.03.01 | 26 Feb 2027 | 11 Jun 2027 | Same March snapshot. Ask whether a correction can qualify before relying on this window. |
| 2027.09.00 | 14 May 2027 | 10 Sep 2027 | Next fresh snapshot. Assess feasibility on 1 April for a reviewed 1.x release by mid-April. |
| 2027.09.01 | 27 Aug 2027 | 10 Dec 2027 | Same September snapshot. If the correction missed May, ask for the next eligible snapshot. |

Recheck the [published dates and list](https://www.atorusresearch.com/openval/openval-packages/)
at each refresh. These dates guide planning. They do not guarantee eligibility
or override a release hold.

## Evidence to refresh for each version

- Record the source URL, SHA-256, tag and commit, installation commands,
  dependencies, supported R versions and platforms. Link the public issue,
  reporting instructions and support policy.
- Show the original and corrected results with executable synthetic cases.
  Include model class, prediction source, event, cutoff, ties, row alignment,
  missing values, unsupported inputs, and which analyses need recalculation.
- Include independent review, platform checks, downstream compatibility,
  known exceptions, coverage, NEWS and recovery steps. For 2.0 include
  migration examples, full numerical and performance review and the 1.x
  support window. Obtain fresh sign-off for every changed archive.
- Ask for a disposition on that specific version. Reproduce any feedback,
  document remaining limitations, retest and record the next date even
  without a decision. Recheck the released package list at publication.
  A maintenance assessment cannot establish 2.0 coverage.
