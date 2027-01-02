# ModelMetrics 2.0 backend handoff

> This is a record of a review on January 1, 2027. It describes the code at `6a1e99d`. The four fixes below have since been merged into `codex/integration`, so the wrong results shown here no longer occur.

**Start with the four fixes below.** They account for all six discrepancies in the [MM-49 results](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-49/evidence/blockers-integration.txt). Multiclass validation comes first because unchecked class indices reach native code. For performance, the strongest measured opportunity is reusing the existing grouped threshold sweep.

Reviewed against [codex/integration at 6a1e99d](https://github.com/JackStat/ModelMetrics/tree/6a1e99d6d21186b212ebf6961ea1730ea34ffb07) on January 1, 2027. MM-49 recorded the results on `b39585e`. The affected public paths are unchanged at the reviewed tip. Priorities are suggestions. Expected behavior follows the [proposed MM-02 contract](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-02/README.md).

## P0 · Correctness

### 1. Match multiclass probabilities to labels before indexing · MM-05, 08, 16

```r
a <- factor(c("a", "b"), levels = c("a", "b"))
p <- cbind(b = c(.2, .9), a = c(.8, .1))
mauc(a, p)$mauc  # observed 0, expected 1
mlogLoss(a, p)   # observed 1.956012, expected 0.164252
```

[Both wrappers](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/R/ModelMetrics.R#L21-L81) assume column order follows class order. [Native log loss](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/logLoss_.cpp#L15-L26) also uses the label as a column index without checking bounds.

- Resolve class names once, preserving unused levels. Require explicit order for unnamed columns. Reject mismatched row counts, invalid indices, duplicate, missing or unknown classes before indexing.
- For log loss, validate probabilities and row sums within 1e−12 of one. The true-class probabilities here are 0.8 and 0.9. Permuting named columns must preserve both metrics. Keep valid per-class AUCs if another class is absent and flag the undefined macro average.

### 2. Make cutoff equality consistent · MM-06, 19

For `y = c(0, 1)` and `s = c(.5, .9)`, `confusionMatrix(y, s, .5)` is perfect, yet `specificity(y, s)` returns 0. [Specificity, MCC and kappa](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/confusionMatrix_.cpp#L60-L162) classify equality as positive while the matrix uses strict `>`.

Derive every metric from the same counts. At 0.5 the default should give specificity, MCC and kappa of 1. An explicit inclusive option should move the tied negative to FP. Preserve the required `mcc()` cutoff.

### 3. Make binary Gini invariant to row order · MM-11, 12, 13

With four scores of 0.5, truth `c(0,0,1,1)` gives −1 and reversing truth gives +1. [The current sorts](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/R/gini.R#L28-L35) leave ties dependent on input order. Give tied pairs half credit through the shared AUC calculation. Both orders should yield AUC 0.5 and binary Gini `2 * AUC - 1 = 0`. Keep continuous targets outside that identity.

### 4. Separate Poisson means from probabilities · MM-07

`logLoss(5, 5, "poisson")` returns 5.787492 instead of 1.740302. [The wrapper](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/R/logLoss.R#L28-L40) clips the mean to nearly one before choosing the distribution. [The kernel](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/logLoss_.cpp#L33-L37) also evaluates `gamma` before taking its log, risking overflow.

Dispatch first. Validate integer counts and nonnegative finite means. Compare against `-dpois(y, lambda, log = TRUE)` including large counts. At zero mean, zero counts cost 0 and positive counts cost `Inf`.

**Acceptance check** — Run the [existing six-case probe](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-49/blockers.R) against the rebuilt package using the [MM-49 instructions](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-49/README.md#reproduce-on-a-development-checkout). All six differences should be within 1e−12.

## P1 · Additional implementation risks

- **Fitted predictions · MM-09.** In the [earlier MM-51 comparison](https://github.com/JackStat/ModelMetrics/blob/ebab0f3a95d7591e6f27fc0c025d5ad275e4e7b2/tools/mm-51/evidence/interfaces.tsv), GBM log loss was 8.01467 versus 0.68581 on response probabilities. Brier was 0.47737 versus 0.24634. Audit `$fit` in `R/{logLoss,brier,mae,msle,rmsle}.R`. Verify family, tree count, row alignment and exactly one inverse link where needed. Compare each supported fit with explicit response predictions.
- **Input handling · MM-05, 07, 18.** [Boundary cases](https://github.com/JackStat/ModelMetrics/blob/ebab0f3a95d7591e6f27fc0c025d5ad275e4e7b2/tools/mm-51/evidence/boundaries.tsv) show ignored AUC options, mismatched factor encodings in direct `ce()`, out-of-range Brier probabilities and negative MSLE inputs. Validate lengths, labels and domains once. Apply a joint missing-row mask. Honor supported options and reject others. Keep direct `ce()` in label mode by default.
- **Undefined ratios · MM-06, 19.** [PPV and NPV](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/confusionMatrix_.cpp#L28-L110) can return 0 for an empty denominator while other ratios yield `NaN`. Reserve zero for a defined zero. Return `NA_real_` with one scalar warning or a reason in reports. Compute Fβ directly from counts to avoid propagating undefined intermediate ratios.
- **Parallel execution · MM-10, 24.** [AUC](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/auc_.cpp#L35-L110) has a variable-step tie loop and shared sums without reductions. [Gini](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/gini_.cpp#L16-L23) reads the previous iteration. These are risks if OpenMP is enabled. Keep dependent loops serial and establish deterministic agreement across thread counts before enabling parallel paths.

## Performance opportunities

**Measured · MM-19, 20, 21.** Reuse [MM-50’s internal sweep](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-50/README.md#local-measurements) for grouped reports. It sorts at most once per group, processes whole tie blocks and restores duplicate cutoffs in caller order. Keep a lightweight single-cutoff path.

| Median reporting time, 100,000 rows | 99 cutoffs | 1 cutoff |
| --- | ---: | ---: |
| Internal sweep or stream | 16 ms | 10 ms |
| Direct base R counts | 292 ms | 7 ms |
| Repeated ModelMetrics counts | 577 ms | 11 ms |

These local results cover ten folds and eight metrics over five warm runs, excluding fitting. Direct counting won at one cutoff. [Raw measurements](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-50/evidence/measurements.tsv) include memory usage.

**Candidates to benchmark**

1. **Counts · MM-06.** Replace four scans per matrix with one pass. F1 and Fβ currently rebuild the matrix twice through precision and recall. Reuse all four counts across requested metrics.
2. **Multiclass · MM-16, 17.** Remove the dense one-hot target matrix. After O(nK) validation, accumulate one selected log probability per row in O(n) time with constant extra accumulator space. Reuse scratch storage across AUC columns.
3. **Ranking · MM-12, 14.** [`length(actual > 10000)`](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/R/auc.R#L39-L46) allocates a logical vector and takes the same branch for every nonempty input. Choose one verified ranking path before tuning a crossover. Reuse ordered blocks for AUC, Gini and ROC where possible.
4. **Losses · MM-18, 23.** Fuse [residual and log-error reductions](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/src/error.cpp#L26-L58), Brier and binary loss where inputs permit. Use `log1p` for small values. Derive roots from existing means. Compare allocations and elapsed time after numerical parity.

## Already covered on integration

[MM-48/49](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-49/README.md) repaired fitted `ce()` and preserved AUC input names. [MM-50](https://github.com/JackStat/ModelMetrics/blob/6a1e99d6d21186b212ebf6961ea1730ea34ffb07/tools/mm-50/README.md) addressed tiny-weight MCC underflow in the internal sweep. Keep those regression cases when connecting public wrappers. Once behavior changes, update the site examples, interactive calculations and performance article together.
