# MM-09 · Fitted model audit

This 2.0 development work builds on [MM-08](https://github.com/JackStat/ModelMetrics/commit/be649b81fa6dfd57a1851ff3de5ee4dc934fed52).
The package version remains 1.2.3. Identify the tested build by the SHA-256
in the [local evidence](evidence.txt).

## What a fitted call measures

See the [public method table](../../man/fitted_metrics.Rd) or run
`help("fitted_metrics", package = "ModelMetrics")`. The [comparison tests](../../tests/testthat/test-adapters.R)
cover each row of that table with real models, original outcomes and
separately extracted predictions. The [classification error tests](../../tests/testthat/test-fitted-ce.R)
also check ties, event order, raw votes, exclusions and rejected fits.

| Class | Source and row identity | Main exclusions |
| --- | --- | --- |
| glm | Retained model-frame response and named fitted means. Keep names in frame order. Binomial, Poisson and Gaussian families have separate rules. | Grouped trials, fractions for binary metrics, missing frame, unknown families and reordered rows |
| lm | Retained single response and named fitted values in frame order | Classification, probability loss, unavailable model frame and multiple responses |
| glmerMod | Retained frame and conditional binomial or Poisson means in the same order, including fitted random effects | Grouped trials and other families |
| gbm | Retained training outcomes and final fitted values. Apply inverse logit for Bernoulli, exponential for Poisson and identity for Gaussian. | Missing data, offsets, validation splits, inconsistent tree counts and other distributions |
| randomForest | Named second-class out-of-bag vote share or out-of-bag regression prediction. Check retained row IDs when present. | Missing votes, zero out-of-bag trees, misaligned rows, invalid totals and multiclass fits |
| rpart | Retained class codes and named second-class probability, or retained anova response and prediction. Preserve leaf assignment order without padding excluded rows. | Missing outcomes, offsets, multiclass fits and other tree methods |

The [shared extractors](../../R/adapters.R) use each retained row once.
Where the model stores unnamed arrays, the original training order is the
only row identifier. A manual permutation that leaves no identifiers cannot
be detected. Preserve the fit or pass independently aligned vectors.

## Migration

Recompute older fitted reports from the original fits or saved predictions.
For a binomial fit with complete data, the following calls agree.

```r
d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
fit <- glm(y ~ x, data = d, family = binomial())
p <- predict(fit, type = "response")
ce(fit)                           # 0.25
ce(d$y, as.integer(p > 0.5))       # 0.25
brier(fit)                        # 0.1875
brier(d$y, p)                      # 0.1875
```

- Keep the frame for linear models and GLMs. Retain outcomes for trees and
  training data for boosting. Row exclusions follow the fit. A fitted call
  does not reuse fitting weights as evaluation weights.
- Use explicit aligned vectors for held-out observations, evaluation weights,
  a different tree count, a different event or a custom cutoff. For example,
  `ce(d$y, p, type = "probability", cutoff = 0.8)` gives 0.5. The default
  two-vector call compares labels literally. For tree offsets, reconstruct
  predictions on the original outcome scale before evaluating vectors.
- Keep the original 25 exports and 57 method registrations. For a metric
  without a fitted method, supply the vectors directly. For example, use
  `mae(y, p)` for a linear fit. Gaussian GLMs and regression forests now
  support the regression errors listed in the public table.
- Binary metrics reject count models even when all counts equal zero or
  one. Only `ce` applies the strict cutoff to probabilities. The event is
  1, TRUE or the second level. Use explicit decisions for cost-sensitive
  rules. The [1.x review](../mm-49/methods.md) remains separate.

## Old, expected and current results

The [observation script](observe.R) runs in a fresh process per library.
Compare [CRAN 1.2.2.2](cran.txt), [pinned GitHub 1.2.3](github.txt),
[MM-08](mm-08.txt) and [MM-09](after.txt). Each row gives the call,
observed result and independent expectation. The simple tree below uses
the eight-row example repeated twelve times. The separate MM-46 reproduction
changes outcomes in selected groups, so its tree results differ.

| Case | Pinned 1.x | MM-08 | Reference and MM-09 |
| --- | ---: | ---: | --- |
| Binomial GLM classification error | 1 | 0.25 | Rows 4 and 5 are wrong, 2/8 |
| Binary tree classification error | 0.358031 | 0.25 | 24/96, from the event column and strict cutoff |
| Binary tree Brier | Not run | Matrix error | Mean squared probability residual, 0.1875 |
| Binary tree log loss | Not run | Matrix error | −(6 log(0.75) + 2 log(0.25))/8 ≈ 0.562335 |
| Bernoulli boosting Brier | 0.939420 | Probability error | Response-scale squared residuals, 0.188028 |
| Bernoulli boosting MAE | 0.742551 | 0.742551 | Response-scale absolute residuals, 0.385266 |
| AUC and Brier on Poisson 0/1 counts | 0.75 and 0.1875 | Same | Reject both |
| GLM MAE after reversing fitted rows | 0.625 | 0.625 | Reject misalignment |

The [CI audit](verify.R) checks `boundary`, `article_a` and `article_b`
from the [fixtures](../mm-02/fixtures.json). The two article examples both
rank perfectly, while the Brier scores are 0.225 and 0.025. It compares
all 46 supported fitted methods with the corresponding vector call.
[MM-13](../mm-13/README.md) adds independent signed pair checks for the
five fitted Gini methods. All 46 now have direct formula checks. The audit verifies that `ce.lm` and
13 unregistered combinations give explicit errors. See the [per-method results](comparisons.txt)
and [historical inventory](../mm-01/README.md).

## Reproduce

From the repository root with the [CI dependencies](../ci/README.md) installed, run

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
sh tools/ci/failure-proof.sh
sh tools/ci/review.sh
Rscript --vanilla tools/mm-09/observe.R artifacts/library
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/mm-50/randomized.R
COVERAGE_BASE=be649b81fa6dfd57a1851ff3de5ee4dc934fed52 Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/ci/preview.R
Rscript --vanilla tools/mm-47/verify.R
Rscript --vanilla tools/mm-49/blockers.R artifacts/library
```

The coverage report lists four unexecuted lines in the extraction helpers.
Two guard missing optional packages and one checks the shape and column
names returned by the tree prediction API. The fourth rejects unsupported
mixed-model families. A separate Gamma mixed-model probe checked this
rejection outside the coverage run.

The two tied Gini cases failed on the MM-09 build and pass with MM-13. Independent review, downstream compatibility checks and
release approval remain pending.
