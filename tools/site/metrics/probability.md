# brier brier murphy proper

## Formula

$$\mathrm{BS}=\frac{1}{n}\sum_{i=1}^{n}(p_i-y_i)^2$$

For each of $n$ rows, $p_i$ is the probability of the event and $y_i$ is 1 if it occurred and 0 otherwise. If the true event probability is $q$, the expected loss from forecasting $p$ splits into two parts.

$$\mathbb E[(p-Y)^2]=q(1-q)+(p-q)^2$$

The first term is the variation in the outcome itself. The second is the extra loss from reporting the wrong probability. Reporting $q$ uniquely minimizes the expectation. This is what **strictly proper** means.

## Interpretation

Lower is better, from 0 for certain correct forecasts to 1 for certain wrong ones. Compare models on the same cases. A small score can come from predicting a rare event is almost always absent, so compare against a constant forecast at the event rate.

> **Use a baseline.** Four of the ten starting rows are events. Always predicting 0.40 scores 0.24. The model scores 0.19496. Row 3 alone contributes $(0.22-1)^2=0.6084$ before averaging.

The score reflects both calibration and the ability to separate groups with different event rates. A reliability plot helps distinguish them. [Log loss](logLoss.html) penalizes a near-zero probability on an observed event more heavily.

## Computation

`brier_()` evaluates squared differences and their mean in compiled Rcpp code. Work grows linearly with the row count. There is no sort, cutoff search or grouping into probability bins. Predictions must be in $[0,1]$. With `weights`, R takes the weighted mean of the squared errors.

## History and sources

[Score the ten rain forecasts](../articles/brier-1950.html) with the [1950 dataset](brier1950.html).

Brier introduced the score for weather forecasts in 1950. His original convention sums squared errors over all outcomes. For two outcomes the two errors have equal magnitude, so that sum is twice the single-event score reported here. Murphy later separated the score into reliability, resolution and uncertainty.

# logLoss good proper

## Formula

$$L=-\frac{1}{n}\sum_{i=1}^{n}\ln q_i$$

For a binary outcome $y_i$, the probability assigned to what happened is $q_i=p_i$ when $y_i=1$ and $q_i=1-p_i$ otherwise. Multiplying those probabilities gives the independent Bernoulli likelihood. Taking its negative natural logarithm and dividing by $n$ gives mean loss in **nats per observation**.

## Interpretation

Lower is better. The ideal loss is zero. Assigning zero probability to an observed outcome gives infinite theoretical loss. Under the true distribution the expected logarithmic loss is minimized by reporting the true probabilities.

> **Measure the cost of confidence.** For an event, lowering the forecast from 0.50 to 0.05 raises the loss from 0.693 to 2.996 nats. Every tenfold drop in probability adds $\ln 10$. Across the ten starting rows, mean loss is 0.547.

The geometric mean probability assigned to the observed outcomes is $e^{-L}$. The binary example therefore assigns about 0.579 on that scale. Check probabilities first. The binary loss clips valid probabilities to $[10^{-15},1-10^{-15}]$, making endpoint losses finite.

### Poisson counts

For a count $y$ and mean $\lambda$, the theoretical loss per row is $\lambda-y\ln\lambda+\ln(y!)$. A mean of zero puts all mass on zero. `logLoss(y, lambda, distribution = "poisson")` uses the original nonnegative means, including values above one. Check it against `-mean(dpois(y, lambda, log = TRUE))`. A positive count at zero mean has infinite loss. For example, `logLoss(5, 5, "poisson")` gives 1.740302. Zero-weight observations contribute no loss. The lab shows the binary case.

## Computation

After input validation, a C++ loop computes the loss of each retained row. For binary outcomes it uses `-log(p)` for an event and `-log1p(-p)` otherwise. For counts it evaluates the Poisson log probability directly. The loop accumulates a weighted sum without allocating a vector of losses. It skips zero-weight rows and divides by the sum of retained weights.

## History and sources

Good’s 1952 paper linked rewarding probability estimates to information theory. A logarithmic score rewards the probability of the realized outcome. Taking its negative gives the loss minimized here. Gneiting and Raftery place this rule in the broader theory of proper scores.

# mlogLoss good proper

## Formula

$$L=-\frac{1}{n}\sum_{i=1}^{n}\ln p_{i,y_i}$$

Row $i$ supplies a distribution over $K$ classes. Select the probability in the observed class column $y_i$. Equivalently, multiply the vector of log probabilities by a vector with a single 1 at the true class and zeros elsewhere, sum, then negate. This is categorical cross-entropy.

## Interpretation

The lower the loss, the more probability the model assigns to the outcomes that occur. A uniform forecast costs $\ln K$ nats per row. Perfect certainty on the correct classes gives zero theoretical loss. Every row gets equal weight, so a populous class can dominate the result.

> **Follow the selected cells.** The starting rows select 0.80, 0.30, 0.70 and 0.60. Their negative logs average 0.574 nats, compared with 1.099 for a uniform three-class forecast. Row 2 costs 1.204 nats even though only the probability of B enters its loss.

Name each column for its class or pass `classes` in column order for an unnamed matrix. Each row must contain probabilities in $[0,1]$ summing to one within `1e-12`. Use exact labels. A text label such as `01` is distinct from `1`. Keep the complete set of columns even when one class is absent. The function clips entries at the binary log-loss bounds after validation.

## Computation

R matches class labels and clips the matrix in $O(nK)$ time. The native routine checks the indices and reads one observed probability per row. It needs no indicator matrix.

## History and sources

The same logarithmic rule Good discussed applies to any finite set of mutually exclusive outcomes. In modern scoring theory, the expected loss equals the entropy of the true class distribution plus its Kullback–Leibler divergence from the forecast. The divergence is the avoidable penalty for reporting the wrong distribution.
