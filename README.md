## ModelMetrics: Rapid Calculation of Model Metrics
[Package checks and coverage](https://github.com/JackStat/ModelMetrics/actions)
[![Downloads](https://cranlogs.r-pkg.org/badges/ModelMetrics)](https://CRAN.R-project.org/package=ModelMetrics)

Maintained by Tyler Hunt

### Introduction
ModelMetrics is a much faster and reliable package for evaluating models. ModelMetrics is written in using Rcpp making it faster than the other packages used for model metrics.


### Installation

Install the [CRAN release](https://cran.r-project.org/package=ModelMetrics) in R.

```r
install.packages("ModelMetrics")
```

For the development version, use [devtools](https://github.com/r-lib/devtools).

```r
devtools::install_github("JackStat/ModelMetrics")
```

### Reporting a problem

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

### Benchmark and comparison

```r
N = 100000
Actual = as.numeric(runif(N) > .5)
Predicted = as.numeric(runif(N))

actual = Actual
predicted = Predicted

s1 <- system.time(a1 <- ModelMetrics::auc(Actual, Predicted))
s2 <- system.time(a2 <- Metrics::auc(Actual, Predicted))
# Warning message:
# In n_pos * n_neg : NAs produced by integer overflow
s3 <- system.time(a3 <- pROC::auc(Actual, Predicted))
s4 <- system.time(a4 <- MLmetrics::AUC(Predicted, Actual))
# Warning message:
# In n_pos * n_neg : NAs produced by integer overflow
s5 <- system.time({pp <- ROCR::prediction(Predicted, Actual); a5 <- ROCR::performance(pp, 'auc')})


data.frame(
  package = c("ModelMetrics", "pROC", "ROCR")
  ,Time = c(s1[[3]],s3[[3]],s5[[3]])
)

# MLmetrics and Metrics could not calculate so they are dropped from time comparison
#        package   Time
# 1 ModelMetrics  0.030
# 2         pROC 50.359
# 3         ROCR  0.358
```



