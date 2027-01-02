# f1Score dice rijsbergen ir

## Formula

$$F_1=\frac{2PR}{P+R}=\frac{2\,\mathrm{TP}}{2\,\mathrm{TP}+\mathrm{FP}+\mathrm{FN}}$$

F1 is the harmonic mean of [precision](ppv.html) $P$ and [recall](recall.html) $R$. The second form writes it as an overlap between the set of predicted events and the set of actual events. It is twice the size of the intersection divided by the sum of the two set sizes.

## Interpretation

F1 runs from 0 to 1, and it reaches 1 only when the predicted and actual events are exactly the same cases. It is high only when precision and recall are both high. True negatives don’t appear in the formula, so adding easy negatives to the data leaves F1 unchanged.

> **Example.** Precision in the starting data is 2/3 and recall is 1/2. Their ordinary average is 0.583, while F1 is $4/(4+1+2)=0.571$, a little closer to the lower of the two.

F1 is zero when there are errors but no true positives. If there are no actual events and no predicted events, it is undefined and R returns `NA` with a warning.

## Computation

`f1Score()` works from the counts rather than from precision and recall. That way it still gives an answer, zero, when events were missed and nothing was flagged, even though precision is undefined.

## History and sources

Dice used the same overlap formula in 1945 to measure how often two species occur together. In information retrieval it grew out of work on combining precision and recall, including van Rijsbergen’s in the 1970s.

# fScore rijsbergen ir

## Formula

$$F_\beta=\frac{(1+\beta^2)PR}{\beta^2P+R}$$

$P$ is precision, $R$ is recall and $\beta$ is positive. In terms of counts,

$$F_\beta=\frac{(1+\beta^2)\,\mathrm{TP}}{(1+\beta^2)\,\mathrm{TP}+\beta^2\,\mathrm{FN}+\mathrm{FP}}.$$

## Interpretation

Higher is better, from 0 to 1. Values of $\beta$ above 1 put more weight on recall, and values below 1 put more weight on precision. The default in R is 1, which gives [F1](f1Score.html). The lab starts at 2 so that the effect is easy to see. Choose $\beta$ before you compare models.

> **Example.** Two hits, one false alarm and two misses give $F_2=10/19=0.526$. With $\beta=1$ the score is $4/7=0.571$, and with $\beta=0.5$ it is 0.625, because precision is higher than recall here.

With $\beta=2$, a missed event counts four times as much as a false alarm in the denominator. $\beta$ must be a finite positive number. If there are no actual events and no predicted events, R returns `NA` with a warning.

## Computation

`fScore()` uses the same counts as the other single-cutoff metrics. It rescales the terms before dividing so that extreme values of $\beta$ don’t overflow.

## History and sources

Van Rijsbergen looked at how a single measure of retrieval effectiveness could reflect whether a searcher cares more about finding relevant documents or about avoiding irrelevant ones. Manning and colleagues explain how $\beta$ relates to the weights in the harmonic mean.

# mcc matthews chicco

## Formula

$$\mathrm{MCC}=\frac{ad-bc}{\sqrt{(a+b)(a+c)(d+b)(d+c)}}$$

Here $a$ is the number of true positives, $b$ false positives, $c$ false negatives and $d$ true negatives. This is the ordinary Pearson correlation between two 0/1 vectors, the actual classes and the predicted classes.

## Interpretation

MCC is 1 when every prediction is right, −1 when every prediction is wrong, and 0 when predictions and outcomes are uncorrelated. Swapping which class is called positive doesn’t change it. It is a correlation, so 0.36 doesn’t mean 36% accuracy. For the share of wrong decisions, use [classification error](ce.html).

> **Example.** In the starting table $ad=2\times5=10$ and $bc=1\times2=2$. The row and column totals are 3, 4, 6 and 7, so MCC is $8/\sqrt{504}=0.356$, although 70% of the decisions are correct.

MCC is undefined when every prediction is the same or only one class is present. R then returns `NA` with a warning. `mcc()` has no default cutoff, so you need to supply one. Scores equal to the cutoff count as negative unless you set `inclusive = TRUE`.

## Computation

`mcc()` uses the same four counts as the other single-cutoff metrics. It works with conditional rates instead of multiplying the four totals together, because that product can overflow or underflow with extreme weights.

## History and sources

For a 2 × 2 table, MCC is the same as the phi coefficient. The name comes from Matthews’s 1975 paper, which compared predicted and observed secondary structure in a protein, T4 phage lysozyme. Chicco and Jurman compare MCC with accuracy and F1 on six example tables.

# kappa cohen

## Formula

$$\kappa=\frac{p_o-p_e}{1-p_e}$$

$p_o$ is the observed agreement, the share of labels that match. $p_e$ is the agreement you would expect if the two sets of labels were independent but kept the same class frequencies. If $u$ is the share predicted positive and $v$ is the share of actual events, then $p_e=uv+(1-u)(1-v)$.

## Interpretation

Kappa is 1 for complete agreement, 0 when agreement is no better than the class frequencies would produce by themselves, and negative when it is worse. It depends on those frequencies, so two models with the same accuracy can have different kappas.

> **Example.** Three of the ten predictions and four of the ten outcomes are positive, so expected agreement is $0.3\times0.4+0.7\times0.6=0.54$. Observed agreement is 0.70, which covers $0.16/0.46=0.348$ of the distance from 0.54 to 1.

If both sets of labels are all the same class, expected agreement is 1 and R returns `NA` with a warning. Base R also has a `kappa()` function, for matrix condition numbers. Write `ModelMetrics::kappa()` if there is any doubt about which one you are calling.

## Computation

`kappa()` uses the same four weighted counts as the other single-cutoff metrics, arranged to avoid overflow and underflow with extreme weights. Scores equal to the cutoff count as negative by default.

## History and sources

Cohen introduced kappa in 1960 to measure agreement between two raters sorting the same items into categories. Here the model is one rater and the observed outcome is the other.
