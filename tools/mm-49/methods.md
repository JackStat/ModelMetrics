# Method review for 1.2.2.3

[Decision and archive identity](README.md) · [Measured output](evidence/review.txt) · [Test cases](../../tests/testthat/test-fitted-ce.R) · [R help](../../man/ce.Rd)

**Independent sign-off is pending for every row.** Tyler Hunt owns the internal review. The next review date is tentatively 8 January 2027. Automated agreement on an independently calculated value is distinct from a second person's inspection.

## Test basis

The [maintenance reproduction](https://github.com/JackStat/ModelMetrics/blob/ee258bea1f50d0fa46113a665f2c98773d4176a8/tools/mm-48/review.R) generates the same rows and seed as
[MM-46](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-46/reproduce.R).
Use the second level for factors and 1 for numeric outcomes. Calculate
`sum(truth != as.integer(p > 0.5)) / length(truth)` on the retained rows.
For each supported fit, compare this result to the two-vector call and the
fitted call. The reference examples below use unweighted counts. Agreement
was exact at the reported precision. The shipped review script uses R's
`all.equal` default tolerance. The eight-row hand probe uses 1e-12 for CE.

| ID and adapter | Independent prediction or rejection | CRAN 1.2.2.2 | Candidate and control | Reviewer |
| --- | --- | ---: | --- | --- |
| CE-01 · glm | Binomial response from `predict` | 1 | 2/8 = 0.25. Reversed levels, omitted rows, probit and cutoff ties tested. Grouped trials, fractional outcomes, invalid probabilities, unsupported families and misaligned rows rejected. | Pending |
| CE-02 · glmerMod | Binomial response with fitted random effects, `re.form = NULL` | 1 | 18/96 = 0.1875. Poisson model rejected. | Pending |
| CE-03 · randomForest | Named event column of normalized out-of-bag votes without new data | 0.989583 | 42/96 = 0.4375. Reversed classes, raw counts, reordered columns and ties tested. Absent votes, zero totals and multiclass fits rejected. | Pending |
| CE-04 · gbm | Bernoulli response predicted at all 20 trees | 1 | 42/96 = 0.4375. Missing training data, other distributions, split training, offsets and inconsistent tree counts rejected. | Pending |
| CE-05 · rpart | Named event probability for a binary classification tree | 0.286311 | 42/96 = 0.4375. Reversed classes tested. Regression trees (previously 0.121606), multiclass trees and unavailable outcomes rejected. Supply explicit labels for a cost-sensitive rule. | Pending |
| CE-06 · lm | Continuous predictions have no implicit binary rule | 1 | Explicit error verified. Evaluate the caller's domain-specific decisions directly. | Pending |
| CE-07 · default | Supplied numeric labels compared literally | 0.25 | 0.25. Direct probabilities remain literal inputs. Cutoff 0.8 applied externally gives 4/8 = 0.5. | Pending |
| CE-08 · AUC then CE | Rank the same predictions before evaluating the fit | AUC 0.75, CE 1 | AUC 0.75, CE 0.25. The first candidate lost row names and raised an alignment error. The final archive preserves them. | Pending |

## Hand calculation

The two groups have one and three events in four observations, so the
estimated probabilities are 0.25 and 0.75. With the strict cutoff the
first four decisions are zero and the last four are one. Only observations
4 and 5 are wrong. See the [original](evidence/probe-base.txt) and
[candidate](evidence/probe-candidate.txt) runs. The tied six-row fixture
has two events at exactly 0.5. All six decisions are negative, giving 2/6.

## Independent review record

For each ID, the second reviewer should record their name, date, inspected
SHA-256, platform, independently calculated answer, any difference and the
decision to accept, reject or retest. Verify the [source comparison](evidence/archive.txt)
and re-run on the retained archive. Record every deviation before approval.
A changed archive requires fresh review.
