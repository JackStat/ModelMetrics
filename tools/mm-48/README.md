# MM-48 · Fitted classification error in 1.x

Local candidate **1.2.2.3**, 1 January 2027. All 51 files of the
[CRAN mirror base](https://github.com/cran/ModelMetrics/commit/eb195501a4fa0c72fb2616b1174344ac324fd6d8)
matched the [pinned 1.2.2.2 archive](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-01/evidence/sources.json)
byte for byte. The release branch keeps the native code, registered methods
and two-vector comparison. See the [migration notes](../../NEWS.md),
[worked example](../../man/ce.Rd) and [regression tests](../../tests/testthat/test-fitted-ce.R).

## Recalculation

Recompute previous fitted calls from the original retained outcomes and
model predictions. Use the same row set, event and prediction source. For
each case below the reference is the fraction of labels different from
`as.integer(p > 0.5)`. The label call, independent count and corrected fitted
call agreed in all five binary cases. The last two rows have no automatic
classification rule. Use explicit decisions when you have a justified rule.

| Method and prediction basis | [1.2.2.2](https://github.com/JackStat/ModelMetrics/blob/c94c9de93b5e3724ff50f63745c4c54d104d1a0f/tools/mm-46/README.md) | [Candidate](review.txt) |
| --- | ---: | ---: |
| Binomial glm, response | 1 | 2/8 = 0.25 |
| Binary randomForest, out-of-bag votes | 0.989583 | 42/96 = 0.4375 |
| Binomial glmerMod, conditional response | 1 | 18/96 = 0.1875 |
| Bernoulli gbm, all 20 trees | 1 | 42/96 = 0.4375 |
| Binary rpart, second-class probability | 0.286311 | 42/96 = 0.4375 |
| lm | 1 | Rejected |
| Regression rpart | 0.121606 | Rejected |

## Repeat the review

Run in a clean checkout with Rcpp, data.table, testthat, randomForest,
lme4, gbm and rpart installed. The [review script](review.R) refits the
MM-46 data in seed order and checks predictions from each model's own API.
It fails if any of the optional model packages are missing.

```sh
root=$PWD
out=$(mktemp -d)
cd "$out"
R CMD build --no-manual --md5 "$root"
_R_CHECK_CRAN_INCOMING_REMOTE_=false R CMD check --as-cran --no-manual ModelMetrics_1.2.2.3.tar.gz
Rscript --vanilla "$root/tools/mm-48/review.R" ModelMetrics.Rcheck
```

## Initial local results and limits

On Apple Silicon macOS 26.5.2 with R 4.6.2, R CMD check returned OK.
All 58 new assertions passed. The full suite recorded 131 passes, zero
failures or warnings and one existing empty test in test_logloss.R.
Examples ran successfully. The archive excluded this review directory.
The tested tarball had SHA-256
`0164133d409e74bd7ad4537e4fc2cb8d57bdc0fbf9c423d13e94e31d3d79c557`.

covr 4.1.0 with package tests covered 77 of 80 instrumented lines in
R/ce.R (96.25%). The three unexecuted stops handle unavailable lme4,
unavailable rpart and malformed prediction column names from rpart.
Both packages were installed and the tree returned its documented columns.

The initial tests ran before the downstream regression case below. Use the
[maintenance workflow](../../.github/workflows/maintenance.yaml) source artifact
and SHA-256 for each subsequent review. No CRAN submission or release was made.

## Dyn4cast follow-up

In the first candidate, Dyn4cast 11.11.28-3 called `auc()` before `ce(fit)`.
Ranking could remove names from the same vector held by the model, causing
the alignment check to fail. Ranking now uses an unnamed input and preserves
the caller's row identifiers. The regression test verifies AUC 0.75 followed
by fitted CE 0.25. Truly unaligned predictions are still rejected.
