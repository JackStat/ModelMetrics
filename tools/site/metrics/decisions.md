# confusionMatrix miller fawcett

## Formula

$$C_{ab}=\sum_{i=1}^{n}\mathbf{1}\{\hat y_i=a,\; y_i=b\}$$

For each row, the indicator contributes 1 to exactly one cell. The row index $a$ is the prediction and the column index $b$ is the observation. Both begin at class 0. A score strictly above the cutoff predicts 1. Equality predicts 0.

## Interpretation

Read **across** a predicted class to see what happened to its members. Read **down** an actual class to see which decisions they received. The diagonal counts correct decisions. The off-diagonal cells keep the two kinds of error separate.

> **Reconstruct the decisions.** At 0.60 the starting example flags three rows. Two are events and one is a false alarm. The seven cleared rows contain five non-events and two missed events. That gives 7 correct decisions out of 10.

Use `use_names = TRUE` to label both axes. Supply `weights` for case masses, `inclusive = TRUE` to count equality as positive, or `direction = "lower"` for scores where smaller values favor the event. The panel uses strict, higher-score decisions.

## Computation

A single C++ pass validates the inputs and adds each retained row’s weight to one of four cells. All fixed-cutoff rates use the same counts. Compute the matrix once if you need several rates for the same decisions.

## History and sources

In 1955 Miller and Nicely tabulated which spoken consonants listeners heard in place of others. Their tables revealed patterns that a single error percentage would hide. Fawcett’s treatment of ROC analysis shows how binary tables at successive cutoffs produce operating points.

# ce cover esl

## Formula

$$\mathrm{CE}=\frac{1}{n}\sum_{i=1}^{n}\mathbf{1}\{\hat y_i\ne y_i\}$$

Each wrong label costs one and each correct label costs zero. This is the sample mean of **zero–one loss**, or one minus accuracy. With binary decisions, the numerator counts false positives plus false negatives. With several classes, every mismatch still costs one.

## Interpretation

The fraction lies between 0 and 1. Lower is better. On representative unseen cases it estimates how often the rule will be wrong. If all mistakes cost the same, choosing the most probable class minimizes expected error. For a binary event that means choosing it above probability 0.5, with either decision optimal at equality.

> **Check the label rule.** At 0.60 the starting example makes one false alarm and misses two events, so error is 3/10. Always predicting 0 would miss four events, for 4/10. The one fewer error hides a trade between misses and false alarms.

`ce()` compares labels by default. Factors are compared by label. Use `type = "probability"` or `type = "score"` to apply a cutoff to predictions. [Supported binary fits](fitted_metrics.html) use a strict 0.5 cutoff. Recalculate fitted results from CRAN 1.2.2.2 and earlier development builds. Empty inputs return `NA` with a warning.

## Computation

In label mode a C++ scan sums the weights of mismatches. In score and probability modes it counts false positives and false negatives. Dividing by the retained weight gives the error rate. Both calculations take linear time.

## History and sources

Misclassification probability is a basic risk in statistical decision theory. Cover and Hart’s 1967 analysis compared nearest-neighbor error with the best attainable Bayes error. That distinction matters here because a measured error rate describes one fitted rule on one sample.

# ppv predictive ir

## Formula

$$\mathrm{PPV}=\frac{\mathrm{TP}}{\mathrm{TP}+\mathrm{FP}}$$

Precision estimates the conditional probability of an event **given a positive decision**. For event prevalence $\pi$, sensitivity $r$ and specificity $s$, Bayes’ rule gives the same quantity as

$$\frac{\pi r}{\pi r+(1-\pi)(1-s)}.$$

## Interpretation

Higher precision means fewer false alarms per review. It can rise while more events go undetected. Pair it with [recall](recall.html), which conditions on actual events.

> **Count the reviews.** The starting queue has two true alerts and one false alarm. Its precision is 2/3. At the same sensitivity of 1/2 and specificity of 5/6, a population with 10% events would have just 25% precision.

With no alerts the denominator is zero. R returns `NA` with a warning. If there are alerts and all are false alarms, precision is zero.

## Computation

`ppv()` and `precision()` divide the true positive count by the total weight flagged in the shared decision scan. No sorting is required.

## History and sources

Information retrieval calls the fraction of returned documents that are relevant *precision*. Diagnostic testing calls the same conditional proportion *positive predictive value*. Altman and Bland explain why the population event rate changes this number even when the test characteristics stay fixed.

# npv predictive sensitivity

## Formula

$$\mathrm{NPV}=\frac{\mathrm{TN}}{\mathrm{TN}+\mathrm{FN}}$$

Negative predictive value estimates the probability of a non-event **given a negative decision**. With prevalence $\pi$, sensitivity $r$ and specificity $s$, Bayes’ rule gives

$$\frac{(1-\pi)s}{(1-\pi)s+\pi(1-r)}.$$

## Interpretation

Higher values mean fewer missed events among the cases cleared. The complement, $1-\mathrm{NPV}$, is the fraction of cleared cases that are actually events. This can be small simply because events are rare. Compare it with the overall event rate and check [recall](recall.html).

> **Look inside the cleared group.** Five of seven cleared rows are true non-events, so NPV is 5/7, about 71.4%. Two of seven are missed events. By contrast, specificity uses all six actual non-events as its denominator.

With at least one negative decision NPV ranges from 0 to 1. When every case is flagged, R returns `NA` with a warning.

## Computation

`npv()` divides the weight of true negatives by the weight of all negative decisions. The shared scan includes equality in the negative group by default.

## History and sources

The distinction between predictive values and test characteristics is central to diagnostic testing. Altman and Bland’s paired 1994 papers explain the reversal of conditioning. A reader deciding whether to trust a negative result needs the predictive value, while a reader studying false alarms needs specificity.

# recall youden sensitivity ir

## Formula

$$\mathrm{Recall}=\frac{\mathrm{TP}}{\mathrm{TP}+\mathrm{FN}}$$

Condition on all actual events, then ask how often the rule flags them. The result estimates $P(\hat Y=1\mid Y=1)$. Its complement is the miss rate. For positive decisions defined by $S>c$, recall is the fraction of event scores above $c$.

## Interpretation

Recall ranges from 0 to 1 when there are events. Higher means fewer missed events. Flagging every case guarantees recall of 1 but can overwhelm a review queue. Use [precision](ppv.html) or [specificity](tnr.html) to quantify that cost.

> **Lower the threshold.** Initially the rule catches two of four events for 50% recall. Lower the cutoff from 0.60 to 0.42. The event scored 0.43 enters the queue, lifting recall to 75%. The non-event at 0.57 also enters.

An event exactly at the cutoff is missed by default. With no actual events the ratio is undefined and R returns `NA` with a warning.

## Computation

`recall()`, `sensitivity()` and `tpr()` divide true positives by the total weight of actual positives from the same linear scan.

## History and sources

Diagnostic testing calls this rate *sensitivity*. Information retrieval calls it *recall*, the share of all relevant documents found. Youden’s 1950 index combined sensitivity and specificity to evaluate a test, and ROC analysis uses sensitivity as its vertical coordinate.

# tnr youden sensitivity fawcett

## Formula

$$\mathrm{TNR}=\frac{\mathrm{TN}}{\mathrm{TN}+\mathrm{FP}}$$

Specificity estimates $P(\hat Y=0\mid Y=0)$. Restrict the denominator to actual non-events. The complementary fraction, $1-\mathrm{TNR}$, is the false positive rate on the horizontal axis of an ROC curve.

## Interpretation

Higher specificity means that a smaller fraction of non-events is disturbed by an alert. The rate ranges from 0 to 1 when non-events exist. It says nothing by itself about how many true events the model catches or how trustworthy a negative decision is.

> **Watch the boundary.** At 0.60 five of six non-events are cleared, for 83.3% specificity. At 0.57 the tied non-event is still cleared. Lower the cutoff to 0.56 and specificity falls to 4/6.

Like [the confusion matrix](confusionMatrix.html), specificity counts equality as negative by default. Set `inclusive = TRUE` to reproduce the older inclusive positive rule. With no actual negatives R returns `NA` with a warning.

## Computation

`tnr()` and `specificity()` divide the weight of true negatives by the total weight of actual negatives in the shared decision scan.

## History and sources

Youden’s 1950 index gives sensitivity and specificity equal roles by adding them and subtracting one. In ROC analysis, plotting sensitivity against one minus specificity shows the tradeoff as a cutoff changes. A single specificity value describes just one point on that curve.
