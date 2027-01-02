# MM-02 · ModelMetrics input and output contract

**The maintainer approved eight rules on 1 January 2027, two of them with
changes.** [The sign-off](#maintainer-sign-off) lists them. Independent
statistical review is still pending, and so is approval of the combined
report, groups and calibration.

[MM-01](../mm-01/README.md) and [MM-46](../mm-46/README.md) record how the
package behaved before this work.

Start with the [migration table](migration.md) for the effects on existing
calls. Use the [worked answers](examples.md) alongside the [22 original cases](fixtures.json)
to review the definitions. The names in the JSON identify quantities. New R
arguments and report fields below are proposed spellings.

## Scope by release

For **1.x**, restrict the repair to the fitted `ce()` methods below. Keep
`ce(actual, predicted)` as a comparison of supplied decisions. Do not infer
probability mode from numeric values. Recalculate affected fitted-model reports
using explicit decisions until the fix is reviewed.

For **2.0**, keep the 25 exports, S3 dispatch, aliases, existing positional
arguments and result shapes recorded in [the interface inventory](../mm-01/evidence/github-1.2.3/api.json).
Add options by name after existing arguments. Reject unknown or inapplicable
options, including ones silently ignored by earlier methods. Preserve the
required positional cutoff in `mcc()`. Other existing threshold defaults remain
0.5. The definitions below apply equally to single calls and combined reports.

## Interpret the inputs once

1. Match rows by position. Require one prediction, weight and group key per
   observation when supplied. For matrices and data frames count rows. Reject
   mismatched lengths, implicit recycling, duplicate class columns and invalid
   argument shapes before native indexing. Preserve inputs and their ordering.
   A one-column matrix, a time series or a labelled number holds one value per
   row and counts as a vector (added in [MM-28](../mm-28/README.md)). Dates, times
   and `integer64` don't.
2. Resolve the class vocabulary once for the whole call, before splitting into
   groups. Use declared levels where available. Validate nonmissing values even
   in zero-weight rows. Reject infinities, invalid labels, negative weights and
   out-of-domain values even if another field on the row is missing.
3. Treat NA and NaN as missing. Default `na_rm = FALSE` raises an error naming
   the field and row. With `na_rm = TRUE`, omit the union of missing truth,
   prediction (any required column), weight and group keys. Use this same mask
   for every metric in the request. Never convert a failed prediction to zero.
4. Evaluate only positive-weight contributions. Retain zero-weight rows in
   the row count. Skip them before logs, score blocks and pair formation.
   Weights are finite nonnegative case masses, default one. Divide means by
   retained mass. Scaling all weights by a positive constant scales counts
   and total mass while preserving rates, means and AUC.

### Labels, event and direction

| Input | Rule |
| --- | --- |
| Binary logical or numeric 0/1 | TRUE or 1 is the default event. The complementary value is the non-event. |
| Two-level factor | The second declared level is the default event, including when a group contains only one level. Match by label. |
| Character | Use the second level of `factor(actual)`. Require an explicit `event` if byte order, the active collation and case-insensitive order disagree, so that the default never depends on the computer. A singleton character vocabulary requires an explicit event. |
| Other binary numeric encodings | Require explicit `event`, for example 2 for 1/2. Reject more than two distinct classes. A declared event may be absent from a single-class sample. Reject an event outside a known two-class vocabulary. |
| Direct `ce()` labels | Compare observed and predicted labels literally, including multiclass labels. Match factors by displayed labels. Allow comparable numeric pairs or character/factor pairs. No ranking, event selection or threshold is needed. |
| Ranking and decision scores | Finite real scores, higher means more likely to be the event. With `direction = "lower"`, reverse the comparison and ranking. Never infer direction from achieved AUC. |
| Event probabilities | A value in [0,1] is the probability of the selected event. The caller supplies that column or complements the opposite probability explicitly. Reject lower-is-riskier direction for probabilities. |

Use `type = "probability"` to threshold probabilities in vector `ce()`.
Use `type = "score"` for arbitrary rankings and score thresholds. Reject a
request for probability loss on scores. A combined request must specify a
compatible scale for all metrics. Binary probability cutoffs lie in [0,1].
Score cutoffs can be any finite number. Label mode rejects cutoff options.

### Fitted classification error

Use retained training outcomes aligned to their predictions. Decode the event
before comparison. Require one verified decision per retained row. For the
1.x patch use the model's event and a strict 0.5 probability cutoff. Preserve
the fitted or out-of-bag basis below. Do not silently substitute a different
prediction source, tree count, family or class. Return an informative error
when required outcomes, predictions, levels or row alignment are unavailable.
Model fitting weights do not automatically become evaluation weights.

| Method | Proposed 1.x treatment and 2.0 default |
| --- | --- |
| `ce.glm` | Bernoulli outcomes only. Use binomial response probabilities, with the second level as event for a factor. Reject aggregated trials, Poisson counts and other families. |
| `ce.glmerMod` | Same binary restrictions. Use conditional response probabilities including fitted random effects. |
| `ce.randomForest` | Binary classification only. Use normalized out-of-bag votes for the named event. Missing votes require an error in 1.x or the explicit joint omission policy in 2.0. |
| `ce.gbm` | Bernoulli only. Use aligned training response probabilities at all fitted trees. Apply the inverse link once if starting from link scores. Reject unavailable training truth. |
| `ce.rpart` | Binary classification only. Use the named event probability and the common cutoff. For cost-sensitive tree decisions pass explicit class predictions instead. Reject regression trees. |
| `ce.lm` | Reject automatic classification. Callers with a domain-specific decision rule pass their resulting labels directly. |

## Counts and undefined results

For higher scores use `score > cutoff`, or `>=` with `inclusive = TRUE`.
For lower scores use `<` or `<=` respectively. Make one decision per row
and cutoff. Preserve caller order and duplicates in a threshold sweep.
Equality uses the original values. Return a 2 × 2 double matrix, predictions
in rows and truth in columns, non-event first. By default omit dimnames.
With `use_names = TRUE` use rows `predicted_0`, `predicted_1` and columns
`actual_0`, `actual_1` after event encoding.

| Prediction | Actual 0 | Actual 1 |
| --- | ---: | ---: |
| 0 | TN | FN |
| 1 | FP | TP |

Let a = TP, b = FP, c = FN, d = TN and W = a+b+c+d, all measured in case
mass. Compute each ratio directly. A denominator of zero makes that ratio
undefined. A zero numerator with a positive denominator gives zero.

| Quantity | Definition |
| --- | --- |
| Precision / PPV, NPV | a/(a+b), d/(c+d) |
| Recall / sensitivity / TPR, specificity / TNR | R = a/(a+c), S = d/(b+d) |
| FPR, FNR | 1−S, 1−R |
| Accuracy, binary CE | (a+d)/W, (b+c)/W. Direct label CE is mismatch mass divided by W. |
| F-beta, F1 | (1+β²)a / ((1+β²)a + β²c + b). Require finite β > 0. F1 uses β = 1. |
| Balanced accuracy, Youden J, Jaccard | (R+S)/2, R+S−1, a/(a+b+c) |
| LR+, LR−, diagnostic odds | R/(1−S), (1−R)/S, ad/(bc) |
| MCC | (ad−bc) / sqrt((a+b)(a+c)(d+b)(d+c)) |
| Cohen's kappa | ((a+d)W−E)/(W²−E), with E = (a+b)(a+c)+(d+c)(d+b) |

An undefined scalar returns `NA_real_` and one informative warning per call.
A report records an NA and a reason per affected group and metric, without a
warning per group. Use `empty`, `zero_weight`, `one_class` or `zero_denominator`
in that priority order where applicable. Empty and zero-mass count matrices
contain zeros. Invalid inputs raise errors. A legitimate infinite Poisson loss
remains positive infinity. Never drop a valid loss because ranking is undefined.

## Ranking, losses and reports

- **Ranking.** AUC is winning positive-negative pair mass plus half the tied
  pair mass, divided by total pair mass. Pair weight is the product of case
  weights. Binary Gini and oriented Somers' D are 2 × AUC − 1. Require both
  classes to have positive mass for discrimination curves and summaries.
  Reject continuous targets for binary Gini. Use exact ties including signed
  zeros. Adjacent representable doubles remain distinct.
- **Curves.** Sweep complete equal-score blocks from most to least event-like.
  ROC starts at (0,0) and ends at (1,1). KS is the maximum absolute TPR−FPR.
  Retain the signed gap and first maximizing point in sweep order. Partial AUC
  is raw trapezoidal area over a specified FPR interval in [0,1], with linear
  interpolation at its edges. PR starts at (recall 0, precision 1). Average
  precision uses end-of-block precision times recall gain. Trapezoidal PR
  uses the average of consecutive precisions. Gains and lift use realized
  population shares at whole blocks, with no arbitrary splitting of ties.
- **Binary losses.** Brier is mean squared probability error. Validate binary
  log loss before clipping to [1e−15, 1−1e−15]. Average the negative natural log
  of the observed class probability. Use unclipped probabilities for decisions,
  Brier and calibration.
- **Poisson and regression.** Require finite nonnegative integer counts and
  finite nonnegative means. Use negative log Poisson mass. A zero mean gives
  zero loss for zero counts and +Inf for positive counts. Average absolute
  and squared residuals for MAE and MSE. MSLE uses squared differences of
  `log1p` on nonnegative inputs. RMSE and RMSLE take the square root after
  averaging.
- **Multiclass.** Require unique class names on prediction columns or an
  explicit column order for unnamed data. Resolve labels before indexing.
  Enforce a one-to-one mapping with declared classes, including unused levels.
  Reject unknown outcomes. For log loss validate each probability in [0,1]
  and each row sum within 1e−6 of one. Average negative log observed-class
  probability with the same endpoint bounds as binary log loss. For `mauc`,
  use each class score against all other classes. Return the existing list
  `mauc`, `auc` in declared class order (factor levels or explicit order,
  otherwise sorted labels). Default to the macro mean, with prevalence
  weighting by request. Flag an absent class and return NA for its AUC and
  the full aggregate. Preserve other per-class values.
- **Calibration.** Require strictly increasing bin edges from 0 to 1.
  Bins include their left boundary and exclude their right boundary except
  that the final bin includes 1. ECE is the weighted mean absolute gap between
  bin event rates and mean probabilities. Empty bins contribute zero mass.
  O/E is weighted events divided by weighted predicted events.
- **Reports.** `modelMetrics()` and its binary wrapper return `summary`,
  `details` and `diagnostics`. Include key columns, `n_input`, `n_retained`,
  `weight_sum` and requested scalars in request order. Preserve observed
  complete keys in first-seen order, including groups left empty after
  omissions. Record excluded totals by group and missing-key rows separately.
  With no keys return one pooled row. Store curves, matrices and threshold
  tables in details. A pooled AUC includes between-group pairs. Label a mean
  of group AUCs separately.

## Maintainer sign-off

The maintainer approved these rules on 1 January 2027. They cover decisions
D02–D04 and issues [#12](https://github.com/JackStat/ModelMetrics/issues/12)
and [#32](https://github.com/JackStat/ModelMetrics/issues/32).

| Rule | Decision |
| --- | --- |
| Multiclass probability rows must sum to one | **Changed.** The limit is 1e−6. The proposed 1e−12 rejected single-precision predictions, which miss one by about 1e−7, and broke `caret::mnLogLoss()` on them. |
| The second text label in sorted order is the event | **Changed.** An order that depends on capitals or the locale is an error without `event`. For “bad” and “Good” the same call returned an AUC of 1 in the C locale and 0 in en_US. |
| A score equal to the cutoff predicts the non-event | Approved. `inclusive = TRUE` counts it as the event. This is the rule [PR #33](https://github.com/JackStat/ModelMetrics/pull/33) asked for. |
| Missing values are an error | Approved. `na_rm = TRUE` drops the whole row for every input. |
| Undefined results are `NA` with a warning | Approved, including an `NA` average from `mauc()` when a class is absent. |
| Invalid input is an error | Approved. This covers unknown options, values outside their domain, continuous outcomes in `gini()` and unnamed class columns without `classes`. |
| Numeric codes other than 0 and 1 need `event` | Approved. |
| `ce(fit)` uses a strict 0.5 cutoff | Approved. Linear, Poisson and regression-tree fits are rejected. A tree fitted with unequal costs is scored at 0.5, not by its own decisions. |

A plain running sum of single-precision softmax output missed one by at most
9e−7 with 100 classes and 1.9e−6 with 1,000. Callers with that many classes
should divide each row by its sum first.

**Still open.** Independent statistical review of every rule. Maintainer
approval of the combined report in MM-20, groups in MM-21, calibration in
MM-22 and the input forms added in MM-28. MM-05 through MM-09 own the implementation and migration
documentation. MM-48 owns the isolated 1.x repair.
