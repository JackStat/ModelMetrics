# MM-47 · Maintenance and reporting

[Queue review](triage.md) · [Draft response and release policy](support-policy.md) ·
[Public report template](../../.github/ISSUE_TEMPLATE/wrong-result.md) ·
[Routing checks](verify.R)

## Ownership and open decisions

On 1 January 2027 Tyler Hunt confirmed numerical triage ownership and that
the existing maintainer mailbox is monitored for private first contact.
**8 January 2027 remains tentative.** A backup is pending. The response goals
and release policy require approval before publication. No issue, message,
reminder or public policy was posted.

## Routing evidence

| Route | Observed on 1 January 2027 |
| --- | --- |
| [Repository](https://github.com/JackStat/ModelMetrics) and [issue tracker](https://github.com/JackStat/ModelMetrics/issues) | Both returned HTTP 200 without credentials. GitHub reports issues enabled. All 13 open issues and one open pull request have a local disposition. |
| [New issue](https://github.com/JackStat/ModelMetrics/issues/new) | A signed-out request reached GitHub sign-in with the new issue URL as the return target. The template is local until merged into the default branch. |
| Private contact | GitHub private vulnerability reporting was disabled. The installed package returned the confirmed contact via `maintainer("ModelMetrics")`. No test email was sent. |
| [CRAN](https://cran.r-project.org/package=ModelMetrics) | The package page returned HTTP 200 for 1.2.2.2 with the expected maintainer and no URL or BugReports fields. Recheck both fields on the public listing after release. |
| Local development build | Installed 1.2.3 exposed the repository and issue URLs. The [README](../../README.md) and [preview source](../../pkgdown/index.md) include installation and reporting guidance. The rendered home page passed the link and private contact checks. |

## Reproduce

Start at the repository root with the [MM-04 dependencies](../ci/README.md).
The [hosted MM-04 run](https://github.com/JackStat/ModelMetrics/actions/runs/53212197325)
passed all seven jobs on `130cccb`. The added reporting step was tested locally.

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
Rscript --vanilla tools/ci/preview.R
Rscript --vanilla tools/mm-47/verify.R
```

On macOS 26.5.2 with R 4.6.2 the installed example returned 0.25.
All 86 assertions passed with no skips, warnings or errors. The single
package check note concerned the existing DESCRIPTION date. The source
archive excluded the triage records and GitHub template. Its SHA-256 was
`5da4f917cd7457e965d6a7aff63e9dbb110a59f2e57822e80b56632917dde8f9`.

To refresh the public review, open the four links above while signed out.
Check the sign-in return target without submitting a report. Refresh the
open item numbers with the following read-only command and compare them
with the [triage record](triage.md).

```sh
gh api --paginate 'repos/JackStat/ModelMetrics/issues?state=open&per_page=100' \
  --jq '.[] | [.number, (if .pull_request then "PR" else "issue" end), .updated_at] | @tsv'
```
