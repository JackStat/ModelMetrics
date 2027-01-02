# MM-45 · OpenVal review status

**Planned for OpenVal2027.03.00. Reassessment and inclusion unconfirmed.**

| Decision record | 1 January 2027 |
| --- | --- |
| Owner | Tyler Hunt |
| Outreach | [Technical inquiry](../mm-52/drafts.md#technical-inquiry) prepared. Hold for maintainer approval. Nothing sent or acknowledged as part of this review. |
| Next review | 8 January 2027, tentative. Recheck the mailbox and public list even if there is no reply. |
| Engineering | Continue the fitted classification error repair and numerical review independently of any external decision. |

## What the sources establish

The [17 November 2026 case study](https://www.atorusresearch.com/real-package-validation-beyond-cran/)
reports a prior exclusion. Atorus observed incorrect classification error for
fitted objects and described gaps in documentation, issue reporting and
response to outreach. The article does not identify a tested package version,
model class, original input or contact route. [MM-46](../mm-46/README.md)
reproduced the symptom independently. [MM-47](../mm-47/README.md) verified
the current reporting routes. Neither check confirms that Atorus has
retested a correction.

The [public package page](https://www.atorusresearch.com/openval/openval-packages/)
contained **no exact ModelMetrics match in 7,386 rows across 16 released
editions**, from OpenVal2023.09.00 through OpenVal2026.09.01. The future
table contained one matching row among 89 entries. It named OpenVal2027.03.00
without a ModelMetrics version. See the [per-edition counts](evidence/listings.tsv).

The calendar gives 12 March 2027 as the planned release date. Its approximate
snapshot date of 30 October 2026 precedes the article. A future entry alone
cannot tell us whether the assessment is active, deferred or unchanged.
June shares that snapshot. Ask which version can qualify before relying
on either window. Track later dates in the [version record](../mm-52/follow-up.md).

## Next decision

1. Check for a verified earlier Atorus thread and any intervening reply.
   No direct thread was established in this review. Keep separate assessment
   inquiries private. If Tyler approves outreach and no thread is found, use
   the [Atorus contact form](https://www.atorusresearch.com/contact/) once.
2. After sending, keep the channel, receipt and correspondence in the private
   record. If there is no response, follow up once after ten business days
   as an internal target. That interval starts on actual transmission.
3. If review is active, confirm the build, environment, findings and evidence
   deadline. If deferred, ask for remaining tests and the next eligible
   snapshot. If inclusion is reported, verify the released version and
   scope. Record each event separately in the version record.
4. Reproduce any new findings on the named build. Keep the [1.x review](https://github.com/JackStat/ModelMetrics/blob/671459de09b759497407ef09d035be7721bd466d/tools/mm-49/README.md)
   on hold for outstanding discrepancies and independent review. Verify
   downstream users, method limitations, recalculation guidance and the
   published reporting links before sharing a correction. Repeat the
   [2.0 audit](../mm-51/README.md) on its own candidate.

## Repeat the public check

Run from the repository root with R and xml2 installed.

```sh
Rscript --vanilla tools/mm-45/test-review.R
Rscript --vanilla tools/mm-45/review.R
```

The [reader](review.R) can also take a saved HTML file as its only argument.
It reads all rows, including those beyond the first displayed page.
A released row's blank version means there was no exact package match.
A future row records the planned edition only. An asterisk marks a shared
snapshot cutoff on the source calendar.

Exit 0 means the recorded fields still match. Exit 2 requests review of
a changed listing, row count or tracked date. A failed download or parse
leaves the status unknown. Inspect the source, calendar footnotes and
case study manually at each review. Keep prior observations dated and
update the snapshot only after review. The script never submits a form.
