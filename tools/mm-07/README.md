# MM-07 · Binomial and Poisson log loss

This local 2.0 development change starts from [MM-06](https://github.com/JackStat/ModelMetrics/commit/7ef861cb9ce7fd345b462e88427e02dfcd507737).
The package version is still 1.2.3. The original GitHub build, MM-06 and
this checkout have the same version label. Use the source commit and
[archive digest](evidence.txt) to distinguish them.

## Migration

Keep the third positional argument to select the distribution. The default
is binomial. The value of a prediction alone cannot identify its scale.

```r
logLoss(0:1, c(.1, .9))                            # 0.1053605
logLoss(5, 5, "poisson")                           # 1.740302
logLoss(0, 0, "poisson")                           # 0
logLoss(2, 0, "poisson")                           # Inf
logLoss(c(2, 5), c(0, 5), "poisson", weights = c(0, 1))  # 1.740302
```

- Recompute Poisson losses from the original counts and predicted means on
  the response scale. The pinned 1.x builds clipped means before choosing
  the distribution. [MM-05](../mm-05/README.md) fixed the public Poisson
  path. MM-07 keeps that result in the native implementation and removes
  the old gamma-based calculation. A zero mean assigns all probability
  to zero. Any positive-weight positive count at that mean gives infinite
  loss, even if the other rows are valid.
- For binary outcomes, supply probabilities for the selected event. Values
  outside [0, 1] raise errors. The loss clips valid probabilities to
  [1e-15, 1 − 1e-15] and computes only the observed-class term. For a
  non-event, `-log1p(-p)` preserves precision close to zero. The two
  endpoints differ slightly in floating point because the upper bound is
  represented as `1 - 1e-15`. Neither Brier nor threshold decisions use
  these clipped values.
- Supply case weights by name on vector calls. Divide by retained weight.
  Zero mass skips evaluation after validation, so a zero-weight impossible
  count contributes nothing. Missing inputs require `na_rm = TRUE` for joint
  omission. Empty or all-zero-weight inputs return NA with one warning.
  Negative weights, infinities and invalid domains remain errors.
- GLMs use their fitted family. Mixed models use conditional fitted means.
  Bernoulli and Poisson boosting use response predictions at the final tree.
  Use complete training data without offsets for fitted boosting calls.
  Fitted methods reject unused options. Use aligned vectors for custom
  evaluation weights and held-out predictions.

## Evidence

The same [observation script](observe.R) produced results for
[CRAN 1.2.2.2](cran.txt), [pinned GitHub 1.2.3](github.txt),
[MM-06](mm-06.txt) and [MM-07](after.txt). Compare the
[MM-02 contract](../mm-02/README.md) and the [required package tests](../../tests/testthat/test-loss.R).

| Case | Pinned 1.x | MM-06 | Required result and reason |
| --- | ---: | ---: | --- |
| Count 5, mean 5 | 5.787492 | 1.740302 | 5 − 5 log(5) + log(120) ≈ 1.740302 |
| Count 0, mean 0 | 1e-15 | 0 | Zero, since the observation has probability one |
| Count 2, mean 0 | 69.770700 | Inf | Positive infinity, since the observation is impossible |
| Count 1000, mean 1000 | Inf | 4.372900 | 4.372900 from the log probability without factorial overflow |
| Non-event, p = 1e-12 | 9.9997787828e-13 | 9.9997787828e-13 | 1.0000000000005e-12 from p + p²/2 to double precision |
| Counts 2 and 5, means 0 and 5, weights 0 and 1 | 37.779096 | Unused argument error | 1.740302 from the only contributing row |

The [distributed fixtures](../mm-02/fixtures.json) cover `count5`,
`count0` and `impossible_count`. The [reference checks](verify.R) compare
the five required rates with `dpois` and small counts with the direct
log-factorial formula. They also compare binary values with `dbinom`,
independently omit incomplete and zero-weight rows, and check conditional
mixed-model predictions. The [native bridge](../../src/bridge.cpp) calls
R's log Poisson mass on the main thread. The [loss accumulator](../../src/core/loss.hpp)
scales the weighted sum by powers of two to avoid overflowing intermediate
products or losing tiny contributions. It uses no per-row loss vector.

## Reproduction

With the [CI dependencies](../ci/README.md) installed, run from the root

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
sh tools/ci/failure-proof.sh
sh tools/ci/review.sh
Rscript --vanilla tools/mm-07/observe.R artifacts/library
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/mm-50/randomized.R
COVERAGE_BASE=7ef861cb9ce7fd345b462e88427e02dfcd507737 Rscript --vanilla tools/ci/coverage.R
Rscript --vanilla tools/ci/preview.R
Rscript --vanilla tools/mm-47/verify.R
Rscript --vanilla tools/mm-49/blockers.R artifacts/library
```

The CI review runs the MM-07 reference checks. Run the observation script
in a fresh process for each installed library. The [local evidence](evidence.txt)
records the checks and remaining release hold. The last command still
exits with status 1 for two tied Gini cases tracked under MM-13.

MM-08 owns multiclass loss. MM-09 still needs the full fitted-model audit,
including row identity, tree and forest methods, and the public support
table. Use explicit aligned vectors for those cases in the meantime.
Independent review and release approval remain pending.
