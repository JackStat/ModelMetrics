# auc mann hanley

## Formula

$$\mathrm{AUC}=\frac{W+\tfrac12 T}{n_+n_-}$$

Pair every event with every non-event, which makes $n_+n_-$ pairs. $W$ counts the pairs where the event has the higher score and $T$ counts ties. The same number is the area under the curve of true positive rate against false positive rate, with tied scores joined by straight segments.

## Interpretation

An AUC of 0.75 means that a randomly chosen event outscores a randomly chosen non-event 75% of the time, counting a tie as half. A perfect ranking scores 1, a ranking with no information scores about 0.5, and a completely reversed ranking scores 0. You need both classes in the data. For 0/1 outcomes, 1 is the event. Use `event` to choose a different label and `direction = "lower"` if low scores mean the event is more likely.

> **Example.** The four events in the starting data outrank 2, 4, 6 and 6 non-events, which is 18 wins in 24 pairs. Move the score in row 6 from 0.43 to 0.90 and it passes two more non-events, so AUC rises to 20/24, or 0.833.

AUC depends only on the order of the scores. Changing the cutoff has no effect on it, and neither does any strictly increasing transformation, including one that ruins the probabilities. Check those with the [Brier score](brier.html). [ranking_curves()](ranking_curves.html) gives the thresholds, KS, partial ROC area and two precision-recall summaries. [gains_table()](gains_table.html) shows how many cases you would have to review to find a given share of the events.

## Computation

AUC can be written in terms of ranks. If $R_+$ is the sum of the events’ average ranks, then

$$W+\tfrac12 T=R_+-\frac{n_+(n_++1)}{2}.$$

ModelMetrics gets the same answer without building the ranks. It goes through the scores in order, one group of tied scores at a time, and credits each event with the non-events below it plus half of those in its own group. With 50,000 rows in each class, this avoids comparing 2.5 billion pairs.

For unweighted data, most of the time goes into putting the scores in order, so the C++ code looks for a shortcut first. Scores that are already sorted, in either direction, are read straight through. Whole numbers from 0 to 1,000, four-decimal probabilities and scores with few distinct values can be counted instead of sorted. Other large inputs are split into ranges and sorted range by range. Each shortcut checks its own assumptions and falls back to a full sort if they fail, so two different scores are never treated as a tie. With unequal case weights, unordered scores always get a full sort.

Set `sorted = TRUE` if the scores should already be in order and you want an error when they aren’t. Ties are allowed, and the order can be ascending or descending.

The [1982 CT example](../articles/hanley-mcneil-1982.html) works through [109 ratings](hanleyMcNeil1982.html) in which ties make a real difference.

## History and sources

Mann and Whitney studied the two-sample statistic behind this formula in 1947. Hanley and McNeil’s 1982 paper explained that the area under a ROC curve is the chance of ranking a randomly chosen pair correctly.

# gini lorenz gini tasche

## Formula

$$G=2\,\mathrm{AUC}-1=\frac{W-L}{W+L+T}$$

Compare every event with every non-event. $W$ counts pairs where the event scores higher, $L$ counts pairs where it scores lower, and $T$ counts ties. Ties stay in the denominator but don’t help or hurt. With case weights, a pair counts as the product of its two weights.

## Interpretation

For binary outcomes, this Gini is the same as Somers’ D of the score given the outcome. It is −1 for a reversed ranking, 0 for no net advantage and 1 for a perfect ranking. A Gini of 0.5 is halfway from random to perfect.

> **Example.** The starting data have 18 wins and 6 losses in 24 pairs, so Gini is $(18-6)/24=0.5$. Choose *Tied scores* to see how a group of equal scores enters the gains curve as a single step.

Both classes need positive weight. Use `direction = "lower"` if lower scores mean the event is more likely. This definition doesn’t apply to continuous outcomes.

## Computation

`gini()` and `somers_d()` calculate [ROC AUC](auc.html), double it and subtract one. Labels 0, 1, 0 with scores 0.1, 0.5, 0.9 and weights 2, 3, 1 give six weighted wins and three losses, so the result is $(6-3)/9=1/3$. The order of the rows never affects how ties are handled.

## History and sources

Lorenz plotted cumulative shares of wealth in 1905, and Gini worked on measuring income inequality. Credit scoring borrows the idea by sorting borrowers by model score and comparing the resulting area with the best possible one. Tasche shows how this accuracy ratio relates to ROC area and deals separately with tied scores.

# mauc fawcett hand ovr

## Formula

$$A_k=\mathrm{AUC}(\mathbf{1}\{y=k\},s_k) \qquad \mathrm{mAUC}=\frac{1}{K}\sum_{k=1}^{K} A_k$$

For each of the $K$ classes, treat its members as events and everyone else as non-events, and calculate [AUC](auc.html) from that class’s score column $s_k$. By default the overall result is the plain average of the $K$ areas. `mauc()` returns a list with the area for each class in `auc`, named by class, and their average in `mauc`.

Use `average = "prevalence"` to weight each area by the class’s share of the cases. Suppose classes A, B and C have 2, 1 and 1 cases and areas of 1, 0.5 and 0. The plain average is 0.5. The prevalence average is (2 × 1 + 1 × 0.5 + 1 × 0) / 4, or 0.625. Case `weights` change how much each pair counts within an area, and they also count toward the class shares.

## Interpretation

Higher is better, from 0 to 1. Each area tells you how often a member of the class outscores a nonmember in that class’s own column, with ties counting half. In the default average every class has the same weight, however rare it is. The non-events for each class are a mixture of the other classes, so the areas still depend on class frequencies.

> **Example.** Row 2 of the starting data belongs to class B. Its B score of 0.30 beats both of the non-B rows, which have 0.10, but its highest score is 0.40 for class A. All three AUCs are 1, yet assigning each row to its highest score would get row 2 wrong.

Name each column after its class, including factor levels that don’t occur in the data. For an unnamed matrix, pass `classes` in column order. If a class is absent or has zero total weight, its area and the overall average are `NA`, and a warning names the class. The other areas are still returned. The **Class C absent** example shows this. Read the per-class areas alongside [multiclass log loss](mlogLoss.html), which does respond to the probabilities.

## Computation

`mauc()` matches columns to labels by name, then runs the [AUC](auc.html) code once for each class. Each column is ordered separately, so the time grows with the number of classes, although columns that are already sorted or have few distinct values are quicker.

## History and sources

There are several ways to extend ROC area to more than two classes. Fawcett describes a one-vs-rest version by Provost and Domingos that weights each class by its prevalence, which is what `average = "prevalence"` does. The default gives every class the same weight, which the scikit-learn documentation calls macro averaging. Hand and Till average over pairs of classes instead. If you report the number, say that it is a **one-vs-rest AUC** and which average you used.
