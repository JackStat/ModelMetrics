# ModelMetrics

Evaluate models in R with a consistent set of functions for ranking, classification, probability scoring and regression.

## Installation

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

## Choose a metric

Read the [getting started guide](articles/start.html) or browse the [function reference](reference/index.html). For classification error, pass explicit decisions to `ce()`. For example, use `ce(y, as.integer(p > .5))`.

## Worked examples

Explore the [industry articles](articles/index.html) on trial endpoints, credit risk, fraud review, retail demand and support ticket routing.

## Reproducing the Classics

[Load nine historical datasets](articles/classics.html) and check results against the original papers. Start with [Brier’s rain forecasts](articles/brier-1950.html) or [Hanley and McNeil’s CT ratings](articles/hanley-mcneil-1982.html).
