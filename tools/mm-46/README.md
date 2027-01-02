# MM-46 · Classification error on fitted models

Both [MM-01 builds](../mm-01/evidence/sources.json) reproduced the discrepancy on
1 January 2027, using R 4.6.2 on macOS 26.5.2 arm64. On these synthetic inputs,
every explicit label call matched the independently counted errors. Every
fitted call in the table disagreed. The original Atorus input and environment
are unknown. This is an independent reproduction.

## Results

The event is 1 and the decision rule is a response score strictly above 0.5.
The reference column also gives the measured `ce(truth, decisions)` on both builds.
The last two columns show `ce(fit)`. Values are rounded to six decimals.

| Model and prediction used for the reference | Wrong / total | Reference | CRAN 1.2.2.2 | GitHub 1.2.3 |
| --- | ---: | ---: | ---: | ---: |
| Binomial glm, response probability | 2 / 8 | 0.250000 | 1.000000 | 1.000000 |
| randomForest, out-of-bag votes for class 1 | 42 / 96 | 0.437500 | 0.989583 | 0.989583 |
| Binomial glmerMod, conditional response probability | 18 / 96 | 0.187500 | 1.000000 | 1.000000 |
| Bernoulli gbm, response probability at 20 trees | 42 / 96 | 0.437500 | 1.000000 | 1.000000 |
| rpart classification, class 1 probability | 42 / 96 | 0.437500 | 0.286311 | 0.286311 |
| lm, numeric prediction (diagnostic) | 2 / 8 | 0.250000 | 1.000000 | 1.000000 |
| rpart regression, numeric prediction (diagnostic) | 42 / 96 | 0.437500 | 0.121606 | 0.121606 |

The last two cases apply a chosen cutoff to numeric predictions for binary
outcomes. These models have no inherent class decision. The maintenance
release needs an explicit policy for them. These fixtures measure behavior
and cannot be used to compare predictive performance across models.

## Eight rows to reproduce the GLM result

```r
d <- data.frame(x = rep(0:1, each = 4), y = c(0,0,0,1,0,1,1,1))
fit <- glm(y ~ x, data = d, family = binomial())
p <- predict(fit, type = "response")
labels <- as.integer(p > 0.5)
which(d$y != labels)             # 4, 5
mean(d$y != labels)              # 0.25
ModelMetrics::ce(d$y, labels)    # 0.25
ModelMetrics::ce(fit)            # 1
```

One of the first four rows is positive and three of the last four are positive.
The fitted probabilities are approximately 0.25 and 0.75. Decisions are four
zeros followed by four ones. Only rows 4 and 5 are wrong. Comparing each
probability directly with a binary outcome counts all eight as wrong.

## Why the results differ

The [R methods](../../R/ce.R) feed numeric predictions into an
[exact inequality comparison](../../src/error.cpp) except for rpart.
The independent calculations in [reproduce.R](reproduce.R) also recreate
the observed legacy values to within 1e-12 for every row of the table.

- **glm and glmerMod** pass probabilities directly. The mixed model reference
  includes the fitted group effects.
- **randomForest** passes the second column of vote fractions. All rows had
  out-of-bag votes. Only one fraction equaled its true label exactly. Preserve
  the distinction between out-of-bag and full-forest predictions in a fix.
- **gbm** passes the stored Bernoulli log odds. The reference uses response
  probabilities, checked against the inverse logit of the stored values.
- **rpart** calls `msle.default()`. For this classification tree the observed
  number matches squared log error averaged over the internal 1/2 class codes
  and the first probability column. The reference decisions also match
  `predict(tree, type = "class")`.
- **lm** compares reconstructed responses directly with continuous fitted values.

## Controls and limits

- Reversing the GLM factor levels makes 0 the event and reverses the decisions.
  Omitting one row with a missing predictor preserves the eight usable rows.
  In both cases the label result is 0.25 and the model result is 1.
- A fixed zero logit produces six probabilities of exactly 0.5. The strict rule
  predicts six negatives and makes two errors. The model returns 1.
- Applying 0.8 to the original probabilities gives four errors out of eight.
  This checks explicit decisions only. The fitted methods have no documented
  cutoff argument.
- A Poisson GLM on counts returned 1 without warning. A Gaussian GLM was
  rejected. Neither has a binary reference here. Define supported families
  and scales before MM-48. Keep the two-vector label interface intact.

## Evidence and rerun

[Comparison](evidence/comparison.json) · [CRAN observations](evidence/cran-1.2.2.2/results.json)
· [GitHub observations](evidence/github-1.2.3/results.json) · [CRAN session](evidence/cran-1.2.2.2/sessionInfo.txt)
· [GitHub session](evidence/github-1.2.3/sessionInfo.txt)

Each folder includes a log and process exit code. The JSON records the source
pin, row IDs, truth, scores, decisions, independent counts, observed values,
warnings and errors. No fitted or label call in the table warned. All seven
fitted results also matched the corresponding MM-01 snapshots.

From the repository root, use an existing [MM-01 run](../mm-01/README.md#reproduce)
or create one. Supply its printed directory to the second command.

```sh
(cd tools/mm-01 && sh run.sh)
(cd tools/mm-46 && sh run.sh ../mm-01/.local/run.XXXXXXXX)
```

Each build runs in a fresh vanilla R process with seed 1234. The script checks
the installed version, namespace and native library path. It writes a fresh
directory under `.local/`. The [comparison](compare.R) checks the hand count,
controls, MM-01 results and agreement between builds. A successful run means
the observations are reproducible. The fitted discrepancies remain open for
MM-48. Independent statistical review and checks on other platforms are pending.
