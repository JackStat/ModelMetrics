# ModelMetrics

Metrics for checking how good a model’s predictions are, in R. ModelMetrics covers rankings, probabilities, yes/no decisions, multiple classes and numeric forecasts.

## Install from CRAN

The current release is on [CRAN](https://cran.r-project.org/package=ModelMetrics).
This site describes the development version, which has some functions that aren't in the release yet.

```r
install.packages("ModelMetrics")
```

## A first example

Code the event as 1, with higher scores for cases more likely to be events. AUC is the share of event and non-event pairs that the model ranks correctly, counting ties as half.

```r
library(ModelMetrics)
y <- c(0, 0, 0, 1, 0, 0, 0, 1, 0, 1, 1, 0, 1, 1, 1, 1)
p <- seq(.03, .93, by = .06)
auc(y, p)
#> [1] 0.859375
```

<div class="demo" data-demo="roc"><table>
<thead><tr><th scope="col">Cutoff</th><th scope="col">Events found</th><th scope="col">False alarms</th><th scope="col">Recall</th><th scope="col">False positive rate</th></tr></thead>
<tbody>
<tr><th scope="row">0.10</th><td>8 of 8</td><td>6 of 8</td><td>1</td><td>0.75</td></tr>
<tr><th scope="row">0.25</th><td>7 of 8</td><td>5 of 8</td><td>0.875</td><td>0.625</td></tr>
<tr><th scope="row">0.50</th><td>6 of 8</td><td>2 of 8</td><td>0.75</td><td>0.25</td></tr>
<tr><th scope="row">0.75</th><td>3 of 8</td><td>0 of 8</td><td>0.375</td><td>0</td></tr>
<tr><th scope="row">0.90</th><td>1 of 8</td><td>0 of 8</td><td>0.125</td><td>0</td></tr>
</tbody></table></div>

At a cutoff of 0.50, the model finds six of the eight events and flags two non-events. Moving the cutoff changes those counts but not the AUC, which depends only on the order of the scores.

## From probabilities to decisions

Here a model gives four cases a 25% chance of the event and another four a 75%
chance. We predict the event when the probability is above 0.5.

```r
truth <- c(0, 0, 0, 1, 0, 1, 1, 1)
probability <- rep(c(0.25, 0.75), each = 4)
decision <- as.integer(probability > 0.5)
ModelMetrics::ce(truth, decision)
# [1] 0.25
```

Row 4 is a missed event and row 5 is a false alarm, so two of the eight decisions
are wrong. The [classification error](reference/ce.html) page has more examples, and
the [confusion matrix](reference/confusionMatrix.html) gives all four counts.

**If you have used `ce(fit)` on a fitted model**, recalculate the result. CRAN 1.2.2.2
and earlier development builds could get it wrong. The development version predicts
the event when its probability is above 0.5. The
[fitted model guide](reference/fitted_metrics.html) lists the supported models. For new
data or a different cutoff, make the decisions yourself as shown above.
[Moving from 1.x to 2.0](articles/migration.html) lists the other results that change.

## Choose a metric

[Which metric should I use?](articles/choosing.html) has every function in one table, with what it tells you, what to give it and what to watch for. These are the usual choices.

| Question | Function | Input |
| --- | --- | --- |
| Are events ranked above non-events? | [ROC AUC](reference/auc.html) | Scores |
| How close are the probabilities to the outcomes? | [Brier score](reference/brier.html) | Event probabilities |
| How many of the events were caught? | [Recall](reference/recall.html) | Scores and a cutoff |
| How large are the errors, in the original units? | [Mean absolute error](reference/mae.html) | Numeric predictions |

Three short articles explain the choices that go wrong most often.

- [What AUC counts](articles/auc-pairs.html), and why ties count half.
- [A good ranking isn’t a good probability](articles/calibration.html), with probabilities you can change.
- [Why accuracy misleads on rare events](articles/rare-events.html).

The [getting started guide](articles/start.html) fits a small model and measures it from start to finish.

## Worked examples

There are [articles](articles/index.html) on trial endpoints, credit risk, fraud review, retail demand and support ticket routing.

## Reproducing the Classics

The development version includes data from [nine published studies](articles/classics.html), with articles that recalculate their results. Good ones to start with are [Brier’s rain forecasts](articles/brier-1950.html) and [Hanley and McNeil’s CT ratings](articles/hanley-mcneil-1982.html).

## Reporting a problem

Search [open and closed issues](https://github.com/JackStat/ModelMetrics/issues)
before opening a new one. For a wrong result or a crash, please include a small
example with made-up data, what you expected, what you got, the package version
and the relevant parts of `sessionInfo()`. For a classification metric, say which
class is the event, whether the predictions are scores or probabilities, and what
cutoff you used. Check the output for personal information, file paths and
passwords before you post it.

If the report involves anything confidential, don't open a public issue. Run
`maintainer("ModelMetrics")` in R to get the maintainer's email address, send a
short description and ask how to share the details.
