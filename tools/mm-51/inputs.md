# How to read the development audit

This page describes the original MM-50 archive. The [integration rehearsal](README.md#integration-rehearsal-on-1-january-2027) uses the same cases and records the corrected fitted CE results separately.

Use the IDs in [interfaces.tsv](evidence/interfaces.tsv) and
[boundaries.tsv](evidence/boundaries.tsv) to reproduce an observation.
The [runner](audit.R) calls each export, invokes each registered default
directly and dispatches each fitted method through its generic. The
[original examples and independent formulas](https://github.com/JackStat/ModelMetrics/blob/9f21afb899c49002eabcba40feffd03d0705909f/tools/mm-51/cases.R) provide the inputs for every
row. The topic field names a file under [man](../../man). All rows refer to
the same [archive](evidence/identity.txt) and [Linux release check](https://github.com/JackStat/ModelMetrics/actions/runs/53218653233/job/164803842544).
That job ran package tests. The [review job](https://github.com/JackStat/ModelMetrics/actions/runs/53218653233/job/164803842004)
also ran a subset of related checks. The full local audit has no hosted
job yet. Record a dedicated job for the actual 2.0 candidate.

## Tree fixtures after MM-09

The current [audit inputs](cases.R) use the named class `1` probability
from the classification tree for AUC, Brier, CE, Gini and log loss. The
Gini reference still awards half credit for ties. MAE, MSLE and RMSLE
use the regression tree's numeric predictions.

The `edge-*.tree` checks require all five binary calls to reject the
regression tree even though its training outcomes are zero and one.
Four new checks join the original `edge-ce.tree` case. This brings the
development audit to 116 cases with the then-current 25 exports and 57 methods.
The earlier rehearsals below used 112 cases and their original tree rules.

## Threshold diagnostics after MM-19

The [vector cases](cases.R) use two true positives, two false positives,
one false negative and two true negatives at a strict cutoff of 0.5.
Sensitivity is 2/3 and specificity is 1/2. These counts give accuracy 4/7,
balanced accuracy 7/12, FPR 1/2, FNR 1/3, Youden's J 1/6, Jaccard 2/5,
positive and negative likelihood ratios 4/3 and 2/3, and diagnostic odds 2.
At MM-19, these nine functions brought the audit to 34 exports, 57
registered methods and 34 extra cases. Historical evidence uses its original fixtures.

## Ranking fixtures

For `somers_d()`, the event of weight 3 outranks a non-event of weight 2
and loses to one of weight 1. The signed pair difference is (6 − 3) / 9.

For `ranking_curves()`, descending labels 1, 0, 1 give ROC area 1/2
and raw partial area 1/4 over false positive rates 0.25 to 0.75. The first
maximum absolute gap occurs at 0.9. The two recall jumps give average
precision 5/6 and trapezoidal PR area 19/24. Compare the complete points,
summaries, direction, counts and missing reason. Run
`Rscript tools/mm-51/test-compare.R` to check the comparator's handling of
structure, exact metadata, missing values, infinities and numeric tolerance.

For `gains_table()`, tied scores keep the three blocks of mass 2, 3
and 5 intact. Four of ten weight units are events. Targets 1, 3 and 6
add rows, with band lifts 5/2, 5/3 and 0. The other seven bands have
zero additional mass and undefined event rates and lift. Audit all three
score points, ten requested depths and input diagnostics.

## Multiclass fixtures after MM-16

The comparator now checks vector names and matrix dimnames. Earlier
rehearsals compared only the values of `mauc()$auc`, so a result with two
class names swapped would have matched. The two existing `mauc` cases now
expect named areas.

Three new checks use rows a, a, b, c with case weights 2, 1, 1, 4 and
shuffled columns. For class a, the heavier member beats mass 5 and the
lighter one beats mass 4, giving (2 × 5 + 1 × 4) / (3 × 5) = 14/15.
Class b ties mass 2, beats mass 1 and loses to mass 4, giving
(1 + 1) / 7 = 2/7. Class c wins every pair.

- `edge-mauc.weights` averages the three areas equally, (14/15 + 2/7 + 1) / 3.
- `edge-mauc.prevalence` weights them by class mass 3, 1 and 4, (3 × 14/15 + 2/7 + 4) / 8.
- `edge-mauc.average` requires an error for an unsupported average.

Without case weights the first two areas are 3/4 and 1/2, so ignoring the
weights fails both checks. This brought the audit to 131 cases.

## Combined reports after MM-20

The `modelMetrics()` example asks for a ranking, two decisions and a
probability loss on truth 0, 1, 0, 1 and probabilities 0.1, 0.5, 0.5, 0.9.
AUC is 3.5/4 and the Brier score is 0.52/4. The cutoff table keeps 0.95
before 0.2. Nothing clears 0.95, so precision is undefined there, with
one `zero_denominator` entry.

The `binaryMetrics()` example reuses the weights 2, 1, 2, 5 from the gains
fixture and adds one row with missing truth. AUC is 23/24, KS is 5/6 and
F1 is 2/3. Compare the curve and both row counts.

`edge-modelMetrics.undefined` keeps a defined specificity beside an
undefined AUC without a warning. `edge-modelMetrics.scale` rejects a
Brier score on ranking scores.

`edge-modelMetrics.classes` sends the weighted queue scores above through
a multiclass report. Expect the prevalence average, the class table with
masses 3, 1 and 4, and no undefined values. `edge-modelMetrics.family`
rejects a binary cutoff for class columns.

## Grouped reports after MM-21

`edge-modelMetrics.groups` uses the `two_vintages` contract fixture. Each
vintage has AUC 1, the pooled AUC is 3/4 and both group means are 1. Compare
the key columns, counts and empty `undefined` table. `edge-modelMetrics.key`
requires an error for a missing key. This brought the audit to 139 cases.

## Calibration after MM-22

For `calibration_table()`, masses 2, 3, 1 and 4 sit at forecasts 0.2, 0.4,
0.5 and 1 with edges 0, 0.42, 0.5 and 1. The forecast 0.5 opens the last bin
and the middle bin is empty. Forecast masses are 1.6 and 4.5 and event masses
3 and 4, so ECE is (1.4 + 0.5) / 10 and O/E is 7 / 6.1. A fifth row without a
forecast is omitted.

`edge-calibration_table.edges` rejects bins that stop at 0.5.
`edge-modelMetrics.calibration` scores two groups in two bins. Group A has
forecasts of zero, so its ratio is undefined with the reason
`zero_denominator` while its ECE is 0.5. The audit now has 40 exports and
142 cases.

## Historical inputs and decision rules

| Row IDs | Executable inputs and independent expectations |
| --- | --- |
| `export-*` and `method-*.default` | `vector_case()` selects numeric truth and probabilities, literal labels, nonnegative regression pairs or a three-class matrix. Direct counts use two true positives, two true negatives, two false positives and one false negative. F-beta uses beta 2. The confusion matrix has predictions in rows and truth in columns. |
| `method-*.glm` | Eight binomial observations. There are one and three events in two groups of four. Response probabilities are 0.25 and 0.75. At strict 0.5, observations 4 and 5 are wrong. The label result is 2/8, the fitted call returns 1 and the proposed fitted result is 0.25. At cutoff 0.8, all decisions are negative and 4/8 are wrong. |
| `method-*.lm` | Linear predictions for regression loss. Require a clear error for automatic classification. |
| `method-*.glmerMod` | Conditional binomial predictions including fitted random effects, compared on 96 training rows. |
| `method-*.randomForest` | Out-of-bag probability of class 1, selected by name. Predictor seed 1234 and 100 trees. |
| `method-*.gbm` | Bernoulli response at tree 20 on all 96 rows. The package uses the fitted link scale for several metrics. Check probability extraction before interpreting Brier, log loss and residual errors. |
| `method-*.rpart` | CE uses the named event column from a binary classification tree. Other probes use a numeric tree on binary outcomes to obtain one score per row. These are diagnostics. Classification tree matrices in the other adapters still need review. |
| `edge-*` | Named inputs in `edges` test ties, adjacent doubles, explicit labels, probabilities, event choice, weights, missing values, model families, score direction, reordered class columns, domain errors and Poisson endpoints. |

For each model, `reference()` uses independently extracted predictions.
Pairwise concordance gives half credit to equal scores. Gini is twice that
value minus one. Residual losses use observed minus predicted on the raw
or log1p scale. Binary log loss clips valid probabilities at 1e-15 and
1 − 1e-15. Multiclass comparisons use the observed class probability and
the mean of one-vs-rest AUCs. The runner compares values with R's
`all.equal` using scale 1 and tolerance 1e-12, checks dimensions and list
names, and matches required error messages to case-specific patterns.
Warnings are retained. A numeric match covers only the stated example.

## Defaults and unresolved behavior

Use [MM-02](../mm-02/README.md) and the [migration examples](../mm-02/migration.md)
as proposed targets. The [development signatures](evidence/signatures.tsv)
still match the old API. Verify behavior even where signatures match.

- Resolve the event before splitting. Check factors by displayed label, explicit
  event selection, 0/1 encoding, character collation and score direction.
  Strict comparison is the proposed default. Inclusive ties require opt-in.
- Keep supplied class labels literal. Threshold probabilities once when
  requested. Reject ambiguous fitted decisions. Current direct label checks
  reject unequal lengths and missing labels. The Gaussian CE probe also
  rejects the fit as expected. The linear model, regression tree and Poisson
  classification probes still return numbers.
- Reject negative regression inputs for log-scale loss and out-of-range
  probabilities for Brier. Validate Poisson means before loss computation.
  Check missing-row policy, case weights, class-column alignment and
  denominator-zero reasons separately. The case ledger preserves failures.

## Explicit exclusions

No 2.0 build, independent reviewer, beta disposition or final site exists.
This rehearsal samples the available interfaces. It does not cover all
input combinations, thread counts, compilers, optional-package failures,
factor vocabularies, malformed object internals, or arbitrary mismatched
native input lengths. No customer inputs were used.

The [threshold sweep](../mm-50/README.md) is internal. Combined report
dispatch, grouped and weighted public options, curves, calibration, new
diagnostics and new adapter policies need their own candidate tests.
Before sign-off, record every additional supported shape, default,
unsupported input, warning, alias and model assumption. Link the runnable
example, numerical expectation, observed value and candidate job. Resolve
or explicitly reject every critical untested path. Treat the new 2.0
archive as a fresh review even if all current comparisons pass.
