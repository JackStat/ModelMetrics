# confusionMatrix miller fawcett

## Formula

$$C_{ab}=\sum_{i=1}^{n}\mathbf{1}\{\hat y_i=a,\; y_i=b\}$$

Each row of data adds one to a single cell. The matrix row $a$ is the predicted class and the matrix column $b$ is the actual class, with class 0 first in both. A score above the cutoff predicts 1. A score equal to the cutoff predicts 0.

## Interpretation

Read across a row to see what happened to the cases that received the same prediction. Read down a column to see how one actual class was predicted. Correct decisions are on the diagonal, and the two kinds of error are in the other two cells.

> **Example.** At a cutoff of 0.60, the starting data have three positive predictions, of which two are events and one is a false alarm. The other seven rows are five non-events and two missed events. That makes 7 correct decisions out of 10.

Set `use_names = TRUE` to label both axes. You can also supply case `weights`, count ties with the cutoff as positive (`inclusive = TRUE`), or treat low scores as evidence for the event (`direction = "lower"`). The lab on this page uses the defaults.

## Computation

One pass in C++ checks the inputs and adds each row’s weight to one of the four cells. The single-cutoff metrics, such as precision and recall, are calculated from the same four counts. If you need several of them at one cutoff, ask [`modelMetrics()`](modelMetrics.html) for all of them. It counts once.

## History and sources

Miller and Nicely’s 1955 study recorded which consonants listeners mistook for which others. The resulting tables show patterns that one overall error rate would hide. Fawcett’s introduction to ROC analysis shows how the binary table changes as the cutoff moves.

# ce cover esl

## Formula

$$\mathrm{CE}=\frac{1}{n}\sum_{i=1}^{n}\mathbf{1}\{\hat y_i\ne y_i\}$$

Classification error is the share of labels that are wrong, or one minus accuracy. For two classes, the numerator is the false positives plus the false negatives. It works the same way with more classes, where any mismatch counts as one error. This is also called **zero–one loss**.

## Interpretation

Lower is better, on a scale from 0 to 1. If all mistakes are equally costly, the rule with the lowest expected error picks the most probable class. With two classes, that means predicting the event when its probability is above 0.5.

> **Example.** At a cutoff of 0.60, the starting data have one false alarm and two missed events, so the error is 3/10. Predicting 0 for every row would miss all four events, for an error of 4/10.

Called with two vectors, `ce()` compares labels directly, including factor labels. To apply a cutoff to predictions, set `type = "probability"` or `type = "score"`. [Supported binary fits](fitted_metrics.html) use a cutoff of 0.5. If you used `ce(fit)` in CRAN 1.2.2.2 or an earlier development build, recalculate the result. Empty inputs return `NA` with a warning.

## Computation

When comparing labels, a C++ loop adds up the weights of the rows that don’t match. With a cutoff, it counts false positives and false negatives instead. The total is divided by the weight of all retained rows.

## History and sources

The probability of misclassification is a standard risk in statistical decision theory. Cover and Hart’s 1967 paper compares the error of the nearest-neighbor rule with the Bayes error, which is the lowest any rule can achieve.

# ppv predictive ir

## Formula

$$\mathrm{PPV}=\frac{\mathrm{TP}}{\mathrm{TP}+\mathrm{FP}}$$

Precision is the share of positive predictions that are correct. Given an event rate $\pi$, sensitivity $r$ and specificity $s$, Bayes’ rule writes the same quantity as

$$\frac{\pi r}{\pi r+(1-\pi)(1-s)}.$$

## Interpretation

Higher precision means less time spent on false alarms. It says nothing about the events the model missed, so read it with [recall](recall.html). Precision also depends on how common the event is.

> **Example.** Two of the three cases flagged in the starting data are events, so precision is 2/3. With the same sensitivity (1/2) and specificity (5/6) in a population where 10% of cases are events, precision would be 25%.

If nothing is flagged, precision is undefined and R returns `NA` with a warning. If every flagged case is a false alarm, it is zero.

## Computation

`ppv()` and `precision()` divide the weight of the true positives by the weight of everything flagged, using the counts described under [confusion matrix](confusionMatrix.html). Nothing is sorted.

## History and sources

*Precision* is the information retrieval term for the share of returned documents that are relevant. In diagnostic testing the same quantity is called *positive predictive value*. Altman and Bland explain why it changes with prevalence even when the test itself stays the same.

# npv predictive sensitivity

## Formula

$$\mathrm{NPV}=\frac{\mathrm{TN}}{\mathrm{TN}+\mathrm{FN}}$$

Negative predictive value is the share of negative predictions that are correct. With event rate $\pi$, sensitivity $r$ and specificity $s$, Bayes’ rule gives

$$\frac{(1-\pi)s}{(1-\pi)s+\pi(1-r)}.$$

## Interpretation

Higher is better. The complement, $1-\mathrm{NPV}$, is the share of cleared cases that turn out to be events. When events are rare, NPV is high even for a model with no skill, so compare it with the overall share of non-events and check [recall](recall.html) too.

> **Example.** Five of the seven cases cleared in the starting data are non-events, so NPV is 5/7, or about 71.4%. Specificity answers a different question. It divides the same five by all six actual non-events.

If every case is flagged, NPV is undefined and R returns `NA` with a warning.

## Computation

`npv()` divides the weight of the true negatives by the weight of all negative predictions. Scores equal to the cutoff count as negative by default.

## History and sources

Altman and Bland’s two 1994 notes explain the difference between predictive values and sensitivity or specificity. Predictive values start from the test result. Sensitivity and specificity start from the true condition.

# recall youden sensitivity ir

## Formula

$$\mathrm{Recall}=\frac{\mathrm{TP}}{\mathrm{TP}+\mathrm{FN}}$$

Recall is the share of actual events that the model flags. One minus recall is the miss rate. If a case is flagged when its score is above $c$, recall is the fraction of event scores above $c$.

## Interpretation

Higher recall means fewer missed events. You can always get a recall of 1 by flagging everything, so look at [precision](ppv.html) or [specificity](tnr.html) to see what that costs.

> **Example.** At the starting cutoff of 0.60, two of the four events are flagged, for a recall of 50%. Lowering the cutoff to 0.42 also catches the event scored 0.43 and brings recall to 75%. It flags the non-event at 0.57 as well.

An event with a score equal to the cutoff counts as missed by default. If there are no actual events, recall is undefined and R returns `NA` with a warning.

## Computation

`recall()`, `sensitivity()` and `tpr()` are the same calculation. Each divides the weight of the true positives by the weight of all actual events.

## History and sources

Diagnostic testing calls this rate *sensitivity*. In information retrieval, *recall* is the share of relevant documents that were found. Youden’s 1950 index combines it with specificity, and it is the vertical axis of a ROC curve.

# tnr youden sensitivity fawcett

## Formula

$$\mathrm{TNR}=\frac{\mathrm{TN}}{\mathrm{TN}+\mathrm{FP}}$$

Specificity is the share of actual non-events that the model leaves alone. One minus specificity is the false positive rate, which is the horizontal axis of a ROC curve.

## Interpretation

Higher specificity means fewer non-events are flagged by mistake. It doesn’t tell you how many events were caught, or how far you can trust a negative prediction. For those, see [recall](recall.html) and [negative predictive value](npv.html).

> **Example.** At a cutoff of 0.60, five of the six non-events are cleared, for a specificity of 83.3%. At 0.57 the non-event scored 0.57 is still cleared, because a tie counts as negative. At 0.56 it is flagged and specificity drops to 4/6.

Set `inclusive = TRUE` to count ties as positive, which is how `tnr()` worked in earlier versions. If there are no actual non-events, R returns `NA` with a warning.

## Computation

`tnr()` and `specificity()` divide the weight of the true negatives by the weight of all actual non-events.

## History and sources

Youden’s 1950 index is sensitivity plus specificity minus one, which gives the two equal importance. Plotting sensitivity against one minus specificity at every cutoff gives a ROC curve, and a single specificity describes one point on it.
