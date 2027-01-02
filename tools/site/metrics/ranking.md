# auc mann hanley

## Formula

$$\mathrm{AUC}=\frac{W+\tfrac12 T}{n_+n_-}$$

Draw one event and one non-event independently from the evaluation data. Of the $n_+n_-$ possible pairs, $W$ have a higher score for the event and $T$ are tied. This fraction also equals the area under the curve of true positive rate against false positive rate as the cutoff moves through the scores, with straight segments across tied blocks.

## Interpretation

An AUC of 0.75 gives the event a 75% chance of winning that comparison if a coin breaks ties. A value of 1 means perfect ordering, 0.5 means no net advantage and 0 means completely reversed ordering. Both classes must be present. By default 1 is the event for 0/1 outcomes. Set `event` for another label and use `direction = "lower"` if smaller scores favor that event.

> **Count the pairs.** In the starting data, the four events outrank 2, 4, 6 and 6 non-events. That gives 18 wins out of 24 pairs. Move the score of row 6 from 0.43 to 0.90. It passes two more non-events and AUC rises to 20/24, or 0.833.

Use [ranking_curves()](ranking_curves.html) to inspect thresholds, KS, partial ROC area and both precision-recall summaries. Use [gains_table()](gains_table.html) to see how many cases must be reviewed to capture those events. Moving the cutoff alone changes the operating point. A strictly increasing transformation keeps every comparison intact, even if it makes the probabilities unreliable. Use [Brier score](brier.html) to assess those probabilities.

## Computation

Give the scores ascending average ranks and sum the event ranks to get $R_+$. Subtracting the sum of ranks the events would occupy at the very bottom leaves the pair credit.

$$W+\tfrac12 T=R_+-\frac{n_+(n_++1)}{2}$$

[Reproduce the 1982 CT example](../articles/hanley-mcneil-1982.html) with [the 109 ratings](hanleyMcNeil1982.html) and see where the half-credit rule matters.

Each event beats every lower-scored non-event and gets half credit for non-events in its group. With equal weights, counting twice the credit keeps the numerator integral. With unequal weights, the calculation uses class mass. With 50,000 rows per class this avoids enumerating 2.5 billion pairs.

For vector inputs, `auc(y, score, sorted = TRUE)` checks that retained scores run in either ascending or descending order. Ties are allowed. A change of direction raises an error. Use `direction = "lower"` when smaller scores favor the event, regardless of row order.

The unweighted calculation detects ordered scores automatically. It can count repeated scores or sort smaller ranges separately. A probability grid is safe only when all scores in an occupied slot are exactly equal. If distinct scores share a slot, the calculation discards the counts and sorts the original scores.

## History and sources

Mann and Whitney developed the two-sample rank statistic behind this calculation in 1947. Hanley and McNeil explained how the area under a receiver operating characteristic curve describes the chance of correctly ordering two cases. That connection gives both the statistical interpretation and the efficient algorithm.

# gini lorenz gini tasche

## Formula

$$G=2\,\mathrm{AUC}-1=\frac{W-L}{W+L+T}$$

Compare each event with each non-event. $W$ counts wins for the event, $L$ counts losses and $T$ counts tied pairs. With case weights, each pair counts as the product of the two weights. Ties stay in the denominator and add no net advantage.

## Interpretation

Binary Gini equals Somers’ D of the score given the outcome. Only pairs with different outcomes enter the calculation. The scale runs from −1 for reversed ordering through 0 for no net advantage to 1 for perfect ordering. A Gini of 0.5 means the model captures half the area available between random and perfect ranking.

> **Compare two rankings.** The starting data have 18 wins and 6 losses across 24 pairs. The normalized advantage is $(18-6)/24=0.5$. Select *Tied scores* to see how each group enters the gain curve together.

Both classes need positive weight. Use `direction = "lower"` for scores that decrease with event likelihood. Continuous targets require a different definition.

## Computation

`gini()` and `somers_d()` use the same pair credit as [ROC AUC](auc.html). For example, labels 0, 1, 0 with scores 0.1, 0.5, 0.9 and weights 2, 3, 1 give six weighted wins and three losses. The result is $(6-3)/9=1/3$. Changing row order cannot break a tie.

## History and sources

Lorenz plotted cumulative shares of wealth in 1905. Gini studied inequality using concentration measures. In credit scoring the ordering comes from a model, and the area is normalized against the best achievable ranking. Tasche derives the link between this accuracy ratio and ROC area and treats discrete scores separately.

# mauc fawcett hand ovr

## Formula

$$A_k=\mathrm{AUC}(\mathbf{1}\{y=k\},s_k) \qquad \mathrm{mAUC}=\frac{1}{K}\sum_{k=1}^{K} A_k$$

For each of $K$ classes, mark its members as events, pool the other classes and rank by that class’s score column $s_k$. Each comparison earns one for a win and half for a tie. By default, average the $K$ areas equally. The returned list contains `auc` for the named class areas and `mauc` for their mean.

Use `average = "prevalence"` to weight areas by each class’s share of the observed outcomes. For example, if A, B and C have 2, 1 and 1 cases and areas 1, 0.5 and 0, their macro mean is 0.5. Their prevalence average is (2 × 1 + 1 × 0.5 + 1 × 0) / 4 = 0.625. Case `weights` affect the pairs within each area and the shares used for prevalence averaging.

## Interpretation

Imagine choosing a class uniformly, then drawing a member and a nonmember. The score measures how often the member ranks higher, with half credit for ties. The mean ranges from 0 to 1 and higher is better. Each class gets the same vote, but the mix of negatives within each comparison still depends on class frequencies.

> **Ranking and routing can disagree.** In the initial data, row 2 belongs to B. Its B score of 0.30 beats both non-B scores of 0.10, yet A has the largest score on that row at 0.40. All three AUCs are 1 even though a highest-score rule misroutes that ticket.

Give every class a named column, including unused factor levels. For an unnamed matrix pass `classes` in column order. A class with no positive or no negative weight leaves its area and either average undefined. The warning identifies each undefined class. The `auc` vector keeps all entries in class order, including the defined areas. Try the **Class C absent** example. Inspect the per-class values alongside [multiclass log loss](mlogLoss.html).

## Computation

`mauc()` matches column names to labels and calls the binary rank algorithm once per class. For $n$ rows this takes $K$ rankings of length $n$ and $K$ linear scans. Each ranking avoids a table of member–nonmember pairs. Wide score matrices still cost memory and each column generally needs its own ordering.

## History and sources

Several extensions of binary ROC area coexist. Fawcett discusses treating each class as positive in turn. Hand and Till’s influential 2001 construction instead averages comparisons between pairs of classes. Report **one-vs-rest AUC** and specify macro or prevalence averaging so readers can reproduce the result.
