# ModelMetrics

Evaluate models in R with a consistent set of functions for ranking, classification, probability scoring and regression.

## Install from CRAN

See the [CRAN package page](https://cran.r-project.org/package=ModelMetrics)
for the current release and source archive. This preview describes the development version.

```r
install.packages("ModelMetrics")
```

## A first example

Use 1 for an event and give higher scores to rows more likely to experience it. AUC is the fraction of event and non-event pairs ranked correctly, with half credit for ties.

```r
library(ModelMetrics)
y <- c(0, 0, 0, 1, 0, 0, 0, 1, 0, 1, 1, 0, 1, 1, 1, 1)
p <- seq(.03, .93, by = .06)
auc(y, p)
#> [1] 0.859375
```

<div class="demo" data-demo="roc"></div>

At 0.50, six of eight events are detected and two non-events are flagged. Changing the cutoff changes those decisions. The scores retain the same order, so AUC stays fixed.

## From probabilities to decisions

Suppose eight observations have known outcomes. A model gives the first
four a 25% chance of the event and the last four a 75% chance.
Predict the event when its probability exceeds 0.5.

```r
truth <- c(0, 0, 0, 1, 0, 1, 1, 1)
probability <- rep(c(0.25, 0.75), each = 4)
decision <- as.integer(probability > 0.5)
ModelMetrics::ce(truth, decision)
# [1] 0.25
```

Row 4 is a missed event and row 5 is a false alarm. Two mistakes in eight
decisions give an error rate of 25%. See the [worked R example](reference/ce.html)
and the [confusion matrix](reference/confusionMatrix.html) for the four counts.

**Using a fitted model?** This development version corrects `ce(fit)` for
supported binary models. It uses a strict 0.5 cutoff on the event probability.
Recalculate results from CRAN 1.2.2.2 and earlier development builds.
See the [fitted model guide](reference/fitted_metrics.html) for training and out-of-bag
predictions. For held-out data or custom cutoffs, pass explicit labels as above.

## Choose a metric

Read the [getting started guide](articles/start.html) or browse the [function reference](reference/index.html). For classification error, pass explicit decisions to `ce()`. For example, use `ce(y, as.integer(p > .5))`.

| Question | Function | Input |
| --- | --- | --- |
| Do events rank above non-events? | [ROC AUC](reference/auc.html) | Scores |
| How close are probabilities to outcomes? | [Brier score](reference/brier.html) | Event probabilities |
| How many events did the decision rule catch? | [Recall](reference/recall.html) | Scores and a cutoff |
| How large are prediction errors in the original units? | [Mean absolute error](reference/mae.html) | Numeric predictions |

## Worked examples

Explore the [industry articles](articles/index.html) on trial endpoints, credit risk, fraud review, retail demand and support ticket routing.

## Reproducing the Classics

With the development build, [load nine historical datasets](articles/classics.html) and check results against the original papers. Start with [Brier’s rain forecasts](articles/brier-1950.html) or [Hanley and McNeil’s CT ratings](articles/hanley-mcneil-1982.html).

## Reporting a problem

Search [open and closed issues](https://github.com/JackStat/ModelMetrics/issues)
before filing a report. For a wrong result or crash, include a small example
with invented data, your expected and actual results, the package version
and relevant details from `sessionInfo()`. For classification, identify the
event class, prediction scale and cutoff. Remove personal information, local
paths and credentials from any output you share.

**For sensitive reports**, run `maintainer("ModelMetrics")` in R and email
the maintainer privately with a short description. Ask how to share details
safely. Keep confidential data, customer records and private correspondence
out of public issues.
