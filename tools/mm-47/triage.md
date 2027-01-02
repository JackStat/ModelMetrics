# MM-47 · Issue review

Reviewed 1 January 2027 against the [public queue](https://github.com/JackStat/ModelMetrics/issues)
and [open pull requests](https://github.com/JackStat/ModelMetrics/pulls).
All 13 issues and one pull request were open. This is a local triage record.
No assignments, comments or status changes were made on GitHub.

**Tyler Hunt** owns triage for every row below, including the unfiled findings.
The proposed next review for all rows is **8 January 2027**. The owner is
confirmed. The date and a backup are pending confirmation. At review, record
the affected builds, evidence, next action and date, or link the public
resolution. Keep private correspondence and reporter details out of this log.

## Numerical results and crashes

| Report | Evidence and scope | Next action |
| --- | --- | --- |
| Fitted classification error, no matching open issue | [MM-46](../mm-46/README.md) reproduced differences on CRAN 1.2.2.2 and GitHub 1.2.3. The eight-row GLM returned 1 instead of 0.25. | Prioritize MM-48. Use explicit class decisions in the meantime. Verify supported adapters, document rejections and prepare recalculation guidance. |
| [#29 · AUC varies across runs](https://github.com/JackStat/ModelMetrics/issues/29) | Reported on R-devel. Follow-up could not reproduce it. The cause remains open. | [MM-10](../mm-10/README.md) matched seed 52 in scalar and OpenMP-enabled builds. [MM-11](../mm-11/README.md) matched independent rank and ROC references. Keep MM-28 platform checks open. |
| [#23 · macOS crash](https://github.com/JackStat/ModelMetrics/issues/23) | Reported with 1.1.0 on Intel Sierra. [MM-01](../mm-01/README.md#historical-macos-crash) did not reproduce it on Apple Silicon. | [MM-10](../mm-10/README.md) repeated both caret paths on Apple Silicon. Keep the original Intel environment limitation visible for MM-28. |
| [#32 · Factor specificity](https://github.com/JackStat/ModelMetrics/issues/32) | The [two pinned builds](../mm-02/migration.md) returned NaN on a minimal factor case. | MM-05 and MM-06. Check the reported factor levels against explicit event coding and separate undefined denominators from mapping errors. |
| [PR #33 · Equality at the cutoff](https://github.com/JackStat/ModelMetrics/pull/33) | The matrix and specificity disagree at equality in both pinned builds. | MM-06. Review the change alongside MCC and kappa and test values just below, at and above the cutoff. |
| [#20 · Poisson log loss](https://github.com/JackStat/ModelMetrics/issues/20) | The original request was for a metric now present. Both pinned builds clip means above one in the separate [MM-02 probe](../mm-02/migration.md). | MM-07. Compare to negative log probability for means above one and at zero. |
| [#9 · Multiclass input formats](https://github.com/JackStat/ModelMetrics/issues/9) | Original report concerns matrix and data frame support. Both pinned builds also misread permuted named columns. | MM-08. Test both containers with reordered labels, unknown classes and invalid probabilities. |
| [#12 · Missing values](https://github.com/JackStat/ModelMetrics/issues/12) | The omission option in the MM-02 MSE probe is ignored on both builds. | MM-05. Specify joint row omission and test grouped and all-missing inputs. |
| [#19 · Continuous Gini](https://github.com/JackStat/ModelMetrics/issues/19) | Continuous outcomes were rejected. Separately, tied binary scores depend on row order on both builds. | MM-13 and MM-43. Resolve binary ties first and review a separate concentration measure. |

## Features and documentation

| Request | Disposition for review |
| --- | --- |
| [#36 · Accuracy](https://github.com/JackStat/ModelMetrics/issues/36) | MM-06 and MM-19. Derive accuracy from the same counts as classification error. |
| [#16 · General vignette](https://github.com/JackStat/ModelMetrics/issues/16) | MM-26 and MM-27. Begin with held-out predictions and explain metric choice. |
| [#11 · Precision–recall area](https://github.com/JackStat/ModelMetrics/issues/11) | MM-14. Distinguish average precision from trapezoidal integration with a worked example. |
| [#28 · R-squared](https://github.com/JackStat/ModelMetrics/issues/28) | MM-37. Define the reference forecast and behavior for constant targets. |
| [#37 · MAPE and sMAPE](https://github.com/JackStat/ModelMetrics/issues/37) | MM-37. Specify scale and zero denominators before adding either measure. |
| [#7 · Neyman–Pearson ROC](https://github.com/JackStat/ModelMetrics/issues/7) | MM-44. Clarify the requested sampling guarantee and distinguish it from partial AUC. |
