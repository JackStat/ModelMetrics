# ModelMetrics support and release policy

**Draft for maintainer approval.** These are proposed response goals. No service commitments have been published.

## Intake and ownership

Tyler Hunt owns numerical triage and release decisions. Review the [queue](triage.md)
and CRAN checks weekly. Record the owner, affected versions, reproduction,
status and next review date for every numerical report. Confirm a backup
and their availability before relying on absence coverage.

Direct public reports to [GitHub Issues](https://github.com/JackStat/ModelMetrics/issues).
For sensitive reports use the monitored package maintainer address returned
by `maintainer("ModelMetrics")` in R. Start with a short description and
arrange safe handling before sharing details. Keep private correspondence,
identities, credentials and customer records out of the tracker.

## Response goals

| Report or event | Action |
| --- | --- |
| Suspected wrong answer, crash or unsafe input handling | Acknowledge within two business days. Escalate material errors immediately. Reproduce on synthetic data and identify affected versions. |
| Other report | Acknowledge within five business days. Classify as a defect, question, documentation gap or feature request. |
| Open investigation | Give a disposition or a dated update within ten business days of receipt. Keep the next review date visible. |
| Confirmed wrong answer | Prepare an advisory covering affected versions, triggering inputs, a verified workaround if available, and recalculation steps. Prioritize a patch. |

## Releasing a correction

Pin the previous source and the failing example. Have a second reviewer
verify the expected result independently. Record the reviewer, date and
scope. Test the fix across supported systems and rerun downstream checks.
Hold release for a failed check or unresolved wrong result in the affected
path. Record the decision, update NEWS and retain a rollback archive.

After publication, verify the CRAN version and reporting links, then update
the public advisory with the corrected version and recalculation example.
Review feedback after one day, one week and one month. Review dependencies,
coverage and release readiness quarterly. Maintain the latest 1.x correction
during the 2.0 migration and announce any end of support in advance.
