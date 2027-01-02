# MM-52 · Ongoing support and release follow-up

**Planning only · 1 January 2027**. Tyler Hunt owns numerical triage,
release decisions, the evidence archive and follow-up. The backup role is
open pending consent and a tested handoff. Independent technical review is
also pending. Neither role has been assigned to an outside reporter.

**Next review and packet refresh · 8 January 2027, tentative**. Review the
queue even if no one has replied. This plan creates no calendar events,
standing alerts or public response commitments.

## Release status

MM-31 remains open. There is no 2.0 candidate. The [MM-51 integration rehearsal](../mm-51/README.md#integration-rehearsal-on-1-january-2027)
on development 1.2.3 at `6a1e99d` has 30 cases requiring review, down from
38 on the [earlier build](review.md#development-build-verification). The separate
[MM-49 maintenance decision](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/README.md)
holds 1.2.2.3. Keep MM-32 pending. Before submission, obtain sign-off on the
exact archive, all reference cases, downstream results, documentation,
performance exceptions, recovery and compatibility.

An Atorus response, an OpenVal listing and a change in caret dependencies
are outside the release criteria. Keep the [version record](follow-up.md)
current independently of the internal release decision.

## Initial review and proposed cadence

| When | Work for Tyler | Record |
| --- | --- | --- |
| 1 January 2027 | Reviewed the [public queue and CRAN results](review.md), assessment interest, prior draft and version status. | Initial review complete. No messages sent. |
| 8 January 2027, tentative | Review all open numerical reports, confirm backup availability, inspect CRAN and identify any outstanding replies. Check the latest branch heads before using old evidence. | Update the queue and each version's evidence links, owner, next action and date. Retain a dated entry even if unchanged. |
| Weekly thereafter, proposed Fridays | Check the monitored mailbox, [issues](https://github.com/JackStat/ModelMetrics/issues), [pull requests](https://github.com/JackStat/ModelMetrics/pulls) and [CRAN checks](https://cran.r-project.org/web/checks/check_results_ModelMetrics.html). | Append a review entry using the [checklist](review.md#next-review). Separate missing data from clean results. |
| 1 April 2027, proposed quarterly review | Reassess release readiness, unresolved numerical findings, coverage, dependency versions, platform support, reporting links and backup coverage. | Refresh the candidate index, decisions, documentation and support window. |
| New candidate, changed bytes or material report | Reproduce immediately, preserve evidence and review the release hold. Keep a separate record for each source digest. | Record exact trigger, versions, method, reference, mitigation, retest and owner. Do not wait for the weekly review. |
| After publication | Verify CRAN, tag, tracker, NEWS and source digest. Recheck the queue and downstream impact after one day, one week and one month. | Record corrections, advisory links, user recalculation guidance and any version-specific reassessment. |

## Intake and absence coverage

Apply the [proposed MM-47 policy](../mm-47/support-policy.md) when approved.
Proposed acknowledgement targets are two business days for wrong results,
crashes and unsafe inputs, five for other reports, and a disposition or
dated update within ten business days of receipt. Escalate material errors
immediately. Reassess older items at the next review without claiming past
response targets were met.

Request only a minimal synthetic example, package and R versions, event,
decision rule, affected rows, expected result and observed output. Use the
monitored maintainer address for private intake and the public tracker for
sanitized reproductions. Keep identities, email headers, correspondence,
credentials and private records outside version control.

Before relying on backup coverage, record consent, coverage dates, access to
the issue queue and a private escalation route. Test a handoff with a
synthetic case and record the result. Until then Tyler retains responsibility.
If unavailable, defer discretionary releases and outreach. A backup assignment
does not grant technical approval or authority to publish.

Maintain the latest supported 1.x correction during migration. Announce any
end of support with a date, affected versions and migration path. Document
changed results and new rejections in NEWS. For a confirmed error, identify
affected versions, verify the workaround, prioritize a patch and explain
which reports require recalculation. Preserve the previous compatible archive
and repeat downstream checks before distributing a correction.
