# f1Score dice rijsbergen ir

## Formula

$$F_1=\frac{2PR}{P+R}=\frac{2\,\mathrm{TP}}{2\,\mathrm{TP}+\mathrm{FP}+\mathrm{FN}}$$

Here $P$ is [precision](ppv.html) and $R$ is [recall](recall.html). Their harmonic mean is the reciprocal of their average reciprocal when both are positive. The count form also shows the overlap between two sets, twice the number of shared positives divided by the sum of the two set sizes.

## Interpretation

F1 ranges from 0 to 1 when defined. A value of 1 requires the predicted and observed positive sets to coincide. A high value requires both good coverage and a high fraction of correct alerts. Adding correctly rejected negatives leaves F1 unchanged.

> **Compare the means.** The starting precision is 2/3 and recall is 1/2. Their arithmetic mean is 0.583. F1 is $4/(4+1+2)=0.571$, closer to the smaller rate.

F1 is zero when there are errors and no true positives. If there are no actual or predicted positives, the denominator vanishes and R returns `NA` with a warning.

## Computation

`f1Score()` uses the three relevant counts from a single decision scan. The count formula stays defined when there are missed events but no predicted positives.

## History and sources

Dice described the same overlap expression for ecological association in 1945. Its use in retrieval developed through work on combining precision and recall, including van Rijsbergen’s framework. The two traditions give different ways to understand why true negatives do not enter F1.

# fScore rijsbergen ir

## Formula

$$F_\beta=\frac{(1+\beta^2)PR}{\beta^2P+R}$$

$P$ is precision, $R$ is recall and $\beta$ is positive. Substituting the counts gives another way to see the weighting.

$$F_\beta=\frac{(1+\beta^2)\,\mathrm{TP}}{(1+\beta^2)\,\mathrm{TP}+\beta^2\,\mathrm{FN}+\mathrm{FP}}$$

## Interpretation

Higher is better on the 0 to 1 scale. A beta above 1 emphasizes recall and a beta below 1 emphasizes precision. At 1 the result is [F1](f1Score.html). The R default is 1. The panel starts at 2 to make the effect visible.

> **Hold the decisions fixed.** Two hits, one false alarm and two misses give $F_2=10/19=0.526$. Change beta to 1 to get $4/7=0.571$. At 0.5 the score rises to 0.625 because precision exceeds recall.

At beta 2 a miss carries four times the denominator weight of a false alarm. Set beta to a finite positive value. With no actual or predicted positives R returns `NA` with a warning.

## Computation

`fScore()` uses the shared counts and scales the terms before division to handle very large and small beta values. The scan takes linear time.

## History and sources

Van Rijsbergen studied how retrieval effectiveness can reflect a preference between finding relevant documents and avoiding irrelevant ones. The modern F family expresses that preference through a weighted harmonic mean. Manning and colleagues give the connection between the harmonic weights and beta.

# mcc matthews chicco

## Formula

$$\mathrm{MCC}=\frac{ad-bc}{\sqrt{(a+b)(a+c)(d+b)(d+c)}}$$

Let $a$ count true positives, $b$ false positives, $c$ false negatives and $d$ true negatives. This is Pearson correlation for two binary vectors. Their covariance is $(ad-bc)/n^2$ using divisor $n$. Dividing by both standard deviations cancels the sample-size factors and leaves the expression above.

## Interpretation

MCC is 1 for perfect agreement, −1 for exact reversal and 0 for no sample association when both vectors vary. Switching both class encodings leaves it unchanged. A correlation of 0.36 is not a 36% accuracy rate. For the fraction of wrong decisions use [classification error](ce.html).

> **Follow the cross-products.** In the starting table, $ad=2\times5=10$ and $bc=1\times2=2$. The four margins are 3, 4, 6 and 7. The result is $8/\sqrt{504}=0.356$ despite 70% agreement.

A constant prediction or a single observed class has zero variance. R returns `NA` with a warning. Supply the cutoff explicitly to `mcc()`. Equality predicts the non-event unless you set `inclusive = TRUE`.

## Computation

`mcc()` uses conditional rates from the four counts to avoid multiplying very large or very small margins. It requires a single linear scan.

## History and sources

The statistic is also known as the phi coefficient for a 2 × 2 table. The name MCC comes from Matthews’s 1975 comparison of predicted and observed protein secondary structure. Counting correct rejections as well as hits mattered because a structural category could occupy only a fraction of a sequence.

# kappa cohen

## Formula

$$\kappa=\frac{p_o-p_e}{1-p_e}$$

Observed agreement $p_o$ is the fraction of matching labels. Let $u$ be the fraction predicted positive and $v$ the actual event fraction. If two sets of labels were assigned independently while keeping those rates, expected agreement would be $p_e=uv+(1-u)(1-v)$. Kappa divides the observed improvement by the largest possible improvement over this baseline on the scale up to 1.

## Interpretation

A kappa of 1 means complete agreement when defined. Zero means agreement at the marginal baseline, and negative values indicate less agreement. Different marginal frequencies can limit the attainable range and change kappa even when raw accuracy stays fixed.

> **Account for the baseline.** Three of ten predictions and four of ten outcomes are positive. Expected agreement is $0.3\times0.4+0.7\times0.6=0.54$. The observed 0.70 closes $0.16/0.46=0.348$ of the gap to perfect agreement.

When both label sets are constant in the same class, $p_e=1$ and R returns `NA` with a warning. Use `ModelMetrics::kappa()` to distinguish this calculation from the matrix condition number in base R.

## Computation

`kappa()` obtains observed and expected agreement from the same four weighted counts. A score exactly at the cutoff predicts the non-event by default. The calculation takes linear time.

## History and sources

Cohen proposed kappa in 1960 for two raters assigning nominal categories to the same items. Here one set of ratings is the model decision and the other is the observed label. The baseline comes from those two marginal distributions, so it need not equal a 50–50 guess.
