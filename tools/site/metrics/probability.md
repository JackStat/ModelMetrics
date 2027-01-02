# brier brier murphy proper

## Formula

$$\mathrm{BS}=\frac{1}{n}\sum_{i=1}^{n}(p_i-y_i)^2$$

For each of $n$ rows, $p_i$ is the predicted probability of the event and $y_i$ is 1 if the event happened and 0 if it didn’t. If the true probability is $q$, the expected loss from forecasting $p$ has two parts.

$$\mathbb E[(p-Y)^2]=q(1-q)+(p-q)^2$$

The first part is the randomness in the outcome, which no forecast can remove. The second is the cost of reporting $p$ when the truth is $q$. It is zero only when $p=q$, so the Brier score rewards honest probabilities. Scores with this property are called **strictly proper**.

## Interpretation

Lower is better. The score runs from 0, when every forecast is certain and right, to 1, when every forecast is certain and wrong. Compare models on the same cases. When events are rare, a model can score well by always predicting a low probability, so compare it with a constant forecast at the event rate.

> **Example.** Four of the ten starting rows are events. Predicting 0.40 for every row scores 0.24, and the model scores 0.19496. Row 3 is the worst miss, contributing $(0.22-1)^2=0.6084$ before averaging.

The Brier score mixes calibration with the ability to separate high-risk from low-risk cases. A reliability plot helps you tell the two apart. [Log loss](logLoss.html) is much harsher on a near-zero probability for an event that happens.

## Computation

`brier()` uses the same C++ loop as [mean squared error](mse.html), after checking that every prediction is between 0 and 1. The loop applies any case `weights` as it goes. There is no sorting or binning.

## History and sources

You can [score the original ten rain forecasts](../articles/brier-1950.html) with the [1950 dataset](brier1950.html).

Brier proposed the score for weather forecasts in 1950. His version adds up the squared errors over every possible outcome. With two outcomes the errors are the same size, so his score is exactly twice the one reported here. Murphy later split the score into reliability, resolution and uncertainty.

# logLoss good proper

## Formula

$$L=-\frac{1}{n}\sum_{i=1}^{n}\ln q_i$$

Here $q_i$ is the probability the model gave to what actually happened, which is $p_i$ for an event and $1-p_i$ otherwise. This is the negative Bernoulli log likelihood divided by $n$. Because it uses natural logarithms, the units are **nats per observation**.

## Interpretation

Lower is better, and zero is the best possible value. In theory, giving zero probability to something that then happens costs an infinite amount. On average, a forecaster does best by reporting the true probabilities.

> **Example.** If an event happens, lowering its forecast from 0.50 to 0.05 raises the loss from 0.693 to 2.996. Each tenfold drop in probability adds $\ln 10$, about 2.303. The mean loss over the ten starting rows is 0.547.

$e^{-L}$ is the geometric mean of the probabilities given to the observed outcomes, about 0.579 in this example. To keep the loss finite, the binary version clips probabilities to $[10^{-15},1-10^{-15}]$ after checking that they are valid.

### Poisson counts

For a count $y$ and predicted mean $\lambda$, the loss for one row is $\lambda-y\ln\lambda+\ln(y!)$. Use `logLoss(y, lambda, distribution = "poisson")`, which should agree with `-mean(dpois(y, lambda, log = TRUE))`. For example, `logLoss(5, 5, "poisson")` gives 1.740302. Means can be above one and are not clipped. A positive count with a predicted mean of zero has infinite loss, unless its weight is zero. The lab above covers only the binary case.

## Computation

After the inputs are checked, a C++ loop adds up the loss for each row. It uses `-log(p)` for an event and `-log1p(-p)` for a non-event. For counts it evaluates the Poisson log probability, and below 256 it looks up the part that depends only on the count. Rows with zero weight are skipped. The total is divided by the sum of the weights, and the individual losses are never stored.

## History and sources

Good’s 1952 paper proposed rewarding forecasters by the logarithm of the probability they gave to the outcome, and connected the idea to information theory. Log loss is the same score with its sign reversed. Gneiting and Raftery set it within the general theory of proper scoring rules.

# mlogLoss good proper

## Formula

$$L=-\frac{1}{n}\sum_{i=1}^{n}\ln p_{i,y_i}$$

Each row holds a probability for each of $K$ classes. The loss takes the probability given to the class that occurred, $p_{i,y_i}$, and averages its negative logarithm over the rows. This is also called categorical cross-entropy.

## Interpretation

Lower is better. A model that spreads its probability evenly over the classes scores $\ln K$, and one that is always certain and right scores zero, or about `1e-15` after clipping. Every row counts equally unless you supply `weights`, so common classes have the most influence on the result.

> **Example.** The four starting rows give 0.80, 0.30, 0.70 and 0.60 to the correct class. Their negative logs average 0.574, compared with 1.099 for an even three-way split. Row 2 costs 1.204, and only its probability for class B matters.

Name each column after its class, or pass `classes` in column order if the matrix has no names. Labels must match exactly, so `01` and `1` are different. Each row must contain probabilities between 0 and 1 that sum to one within `1e-6`. Keep a column for every class, including any that don’t appear in the data you are scoring.

## Computation

R matches the labels to the columns. C++ then reads the whole matrix once, checks the range and the row sums, and keeps the probability of the observed class from each row. Those probabilities go through the same loop as [binary log loss](logLoss.html), with the same clipping. No indicator matrix is built.

## History and sources

Good’s logarithmic rule works for any set of mutually exclusive outcomes. In expectation, the loss equals the entropy of the true class probabilities plus the Kullback–Leibler divergence from the forecast, so the divergence is the part a better forecast could remove. Gneiting and Raftery cover the theory.
