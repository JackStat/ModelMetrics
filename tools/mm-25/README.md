# MM-25 · Benchmark against 1.x and other packages

[All results](evidence/m1-max/summary.tsv) · [Every timing](evidence/m1-max/times.tsv) ·
[Reports and other packages](evidence/m1-max/tasks.tsv) · [Peak memory](evidence/m1-max/peak.tsv) ·
[Checks](evidence.txt) · [Article for users](../../vignettes/articles/performance.Rmd)

The installed functions, input checks included, against CRAN 1.2.2.2 and the
last 1.x commit (3da8b84), on one thread.

- **Correct.** Every answer matches a direct formula in base R on every machine,
  and no call failed. The largest relative difference is 7.5e-16.
- **Faster.** At one million rows the median call is 11 times as fast on an Apple
  M1 Max. It is 9.3 times as fast on a hosted Linux machine,
  8.1 times on Windows and 9.8 times on an Intel Mac.
- **No regression outside the budget.** Nothing is both 10% and 0.1 ms slower
  than 1.x. The [calls that are slower](#slower-calls) are listed with a reason.
- **Less memory.** `auc()` on five million rows peaks at 231 MB instead of 421 MB.

| Call | 1.2.2.2 | 2.0 | Times as fast |
|:---|---:|---:|---:|
| `auc()` | 85.5 | 8.23 | 10 |
| `auc()`, very uneven scores | 79.4 | 31.3 | 2.5 |
| `auc()`, four decimal places | 54.7 | 3.31 | 17 |
| `auc()`, scores in falling order | 109 | 4.27 | 26 |
| `auc()` in 100 groups | 98.7 | 18.1 | 5.5 |
| `gini()` | 113 | 8.29 | 14 |
| `confusionMatrix()` | 63.1 | 0.87 | 72 |
| `f1Score()` | 126 | 0.88 | 144 |
| Seven rates at one cutoff | 456 | 1.05 | 433 |
| `brier()` | 13.8 | 1.40 | 9.8 |
| `logLoss()` | 20.8 | 10.7 | 1.9 |
| `logLoss()`, Poisson | 53.0 | 11.2 | 4.7 |
| `rmse()` | 8.82 | 1.33 | 6.6 |
| `mae()` | 5.33 | 1.32 | 4.0 |
| `msle()` | 17.8 | 5.80 | 3.1 |
| `mauc()`, ten classes | 811 | 72.5 | 11 |
| `mlogLoss()`, ten classes | 87.9 | 14.9 | 5.9 |
| `mlogLoss()`, two classes | 25.6 | 13.5 | 1.9 |

Median milliseconds for one million rows on the M1 Max. 1.2.3 is within 4% of
1.2.2.2 for all of them.

## Plan hypotheses

Section 9 of the plan listed speedups to test. These are the measured ranges
over all kinds of scores and numbers of classes, against 1.2.2.2 on the M1 Max.

| Metrics | 1,000 | 10,000 | 100,000 | 1,000,000 |
|:---|---:|---:|---:|---:|
| AUC, continuous scores | 3.0–4.3 | 2.7–10 | 2.1–11 | 2.5–12 |
| AUC, repeated scores | 3.1–7.6 | 4.2–22 | 5.0–18 | 5.0–18 |
| AUC, scores in order | 4.1–5.3 | 9.0–16 | 10–17 | 12–26 |
| Gini, alone or with AUC | 3.2–10 | 13–16 | 29–38 | 14–27 |
| Counts and rates at a cutoff | 0.91–3.5 | 6.5–24 | 17–63 | 20–73 |
| F1 and F scores | 5.4–5.5 | 41 | 119 | 144 |
| Classification error | 0.50 | 2.3 | 5.2 | 5.8 |
| Brier score | 0.85 | 4.5 | 9.0 | 9.8 |
| Log loss, binary | 1.2 | 2.1 | 1.9 | 1.9 |
| Log loss, Poisson | 2.9 | 4.6 | 4.8 | 4.7 |
| MAE, MSE and RMSE | 0.44–0.66 | 1.9–3.1 | 3.7–6.2 | 4.0–6.7 |
| MSLE and RMSLE | 0.75–0.77 | 2.4 | 3.1 | 3.1 |
| Multiclass AUC | 6.5–20 | 9.7–17 | 8.7–14 | 9.8–11 |
| Multiclass log loss | 0.92–8.8 | 1.5–13 | 1.7–9.4 | 1.9–5.9 |

| Hypothesis | At one million rows | Result |
|:---|:---|:---|
| AUC 2–4× on continuous scores, under 10 ms as a stretch | 2.5–12×, 8.2 ms on uniform scores and 31 ms on very uneven ones | Met. The stretch fails for uneven scores |
| AUC 5–15× on discrete scores, under 2 ms as a stretch | 5.0–18×, 3.1 ms at best | Met. The stretch is missed |
| Gini 5–20× | 14×, and no measurable cost beside AUC in a report | Met |
| Counts 2–4× | 20–73× | Exceeded. Seven rates in one call are 433× as fast |
| F scores 4–8× | 144× | Exceeded |
| Binary log loss 2–4× | 1.9× | Just short. Each row still takes one logarithm |
| MAE, MSE, RMSE, MSLE, RMSLE and Brier 1.5–3× | 3.1–9.8× | Exceeded, but slower at 1,000 rows |
| `mauc()` 2–10× | 9.8–11× | Met |
| `mlogLoss()` 5–100× | 1.9× with two classes, 5.9× with ten, and 9.4× with 100 at 100,000 rows | Met, except with two classes |

The one-hot matrix of `mlogLoss()` is gone. Every row of probabilities is now
checked instead, which takes back part of the gain when there are few classes.

## Slower calls

The budget is a median more than 10% and 0.1 ms slower in all three rounds.
The first runs found three kinds of call near or over it. All were fixed here.

| Found | Before | Now |
|:---|:---|:---|
| Poisson `logLoss()` on a million rows | 1.05× the time of 1.x on the M1 Max, 1.4–1.7× on the hosted machines | 0.21× on the M1 Max, and 0.18× to 0.29× on the hosted machines. The log factorial of counts below 256 comes from a table |
| `mlogLoss()` with two classes | 1.7× at 1,000 rows on the M1 Max, and 1.2× at a million rows on Linux | 1.09× at 1,000 rows, 0.68× or less above that |
| Reports on 1,000 rows, seven rates | 0.67 ms | 0.15 ms, by not using `data.frame()` and the set functions in base R |

Nothing is over the budget now, so no route was disabled or rolled back. These
calls are still slower on the M1 Max, all at 1,000 rows:

| Call | Slower by | Reason to accept it |
|:---|:---|:---|
| `mae()`, `mse()`, `rmse()`, `msle()`, `rmsle()`, `brier()`, `ce()` and `specificity()` | 0.002 to 0.009 ms | Input checks with a fixed cost. 1.x accepted unequal lengths and missing values |
| `mlogLoss()` with two classes | 0.004 ms | Each row must be a set of probabilities |

The hosted machines show the same calls up to 0.024 ms slower at 1,000 rows, and add
`kappa()` on Linux. The only slower call on more rows is `auc()` with very uneven
scores on Linux, by 8% at 100,000 rows.

A Poisson count of 256 or more takes about 58 ns, because it isn't in the table.
The 1.x versions return `Inf` above 170.

## Machines

Milliseconds for one million rows, in 1.2.2.2 and then in 2.0, on one thread.
[Linux](evidence/linux/environment.txt) is a hosted AMD EPYC 9V74 with GCC 15.2, and
[Windows](evidence/windows/environment.txt) a hosted Intel processor with GCC 14.3.
The [Intel Mac](evidence/macos-intel/environment.txt) is a hosted Core i7-8700B with Apple clang 17.

| Call | Apple M1 Max | Linux | Windows | Intel Mac |
|:---|---:|---:|---:|---:|
| `auc()` | 85.5 → 8.23 | 106 → 14.7 | 127 → 17.4 | 216 → 22.2 |
| `auc()`, four decimal places | 54.7 → 3.31 | 66.8 → 9.72 | 83.5 → 10.7 | 131 → 10.4 |
| `gini()` | 113 → 8.29 | 163 → 14.7 | 184 → 17.5 | 224 → 24.2 |
| `confusionMatrix()` | 63.1 → 0.87 | 74.9 → 0.68 | 78.4 → 1.34 | 200 → 2.94 |
| `brier()` | 13.8 → 1.40 | 18.2 → 1.18 | 18.2 → 2.21 | 41.7 → 3.87 |
| `logLoss()` | 20.8 → 10.7 | 27.3 → 14.3 | 78.9 → 32.9 | 59.0 → 22.9 |
| `rmse()` | 8.82 → 1.33 | 11.7 → 1.05 | 5.48 → 2.05 | 27.7 → 3.96 |
| `mauc()`, ten classes | 811 → 72.5 | 942 → 132 | 1366 → 168 | 2192 → 227 |
| `mlogLoss()`, ten classes | 87.9 → 14.9 | 158 → 31.9 | 434 → 49.8 | 361 → 42.1 |

| Times as fast, all calls | Apple M1 Max | Linux | Windows | Intel Mac |
|:---|---:|---:|---:|---:|
| Median at 1,000 rows | 3.4 | 2.5 | 3.1 | 4.0 |
| Median at 100,000 rows | 10 | 7.4 | 7.9 | 14 |
| Median at 1,000,000 rows | 11 | 9.3 | 8.1 | 9.8 |

## Other packages

| One million rows, ms | 2.0 | Metrics | pROC | ROCR | caret |
|:---|---:|---:|---:|---:|---:|
| AUC | 8.27 | 176 | 457 | 733 |  |
| Partial AUC | 36.9 |  | 455 |  |  |
| ROC points | 44.4 |  | 457 | 839 |  |
| Log loss | 10.7 | 16.3 |  |  |  |
| Brier score | 1.43 | 2.65 |  |  |  |
| RMSE | 1.33 | 2.66 |  |  | 2.65 |
| Seven rates at one cutoff | 1.07 |  |  |  | 36.7 |
| Log loss, ten classes | 14.8 |  |  |  | 74.8 |

yardstick 1.5.0 isn't installed on the M1 Max, so this comparison ran on the hosted
Linux machine. The results on [Windows](evidence/windows/tasks.tsv) and the
[Intel Mac](evidence/macos-intel/tasks.tsv) lead to the same order.

| One million rows, ms | 2.0 | yardstick |
|:---|---:|---:|
| AUC | 14.9 | 156 |
| ROC points | 72.2 | 192 |
| Log loss | 14.5 | 218 |
| Brier score | 1.32 | 32.9 |
| RMSE | 1.30 | 11.7 |
| Seven rates at one cutoff | 1.12 | 288 |
| AUC in 100 groups | 27.6 | 265 |
| Weighted AUC | 52.9 | 191 |
| Average precision | 66.5 | 180 |
| Log loss, ten classes | 25.7 | 482 |
| Multiclass AUC, ten classes | 133 | 2035 |

## Reports

| Report, ms | 1K rows, report | 1K rows, calls | 1M rows, report | 1M rows, calls |
|:---|---:|---:|---:|---:|
| AUC alone | 0.11 | 0.025 | 7.30 | 8.23 |
| AUC, Gini, KS and average precision | 0.17 | 0.12 | 36.1 | 59.0 |
| Nine metrics | 0.18 | 0.44 | 25.8 | 32.9 |
| AUC with curves, gains and deciles | 0.30 | 0.18 | 81.5 | 96.3 |
| AUC and log loss for ten classes | 0.19 | 0.16 | 82.5 | 86.9 |

The fixed cost of a report is about 0.1 ms. Below that, separate calls win for
two or three metrics. Requesting Gini beside AUC adds nothing measurable.

| 500 rows, ten folds, 99 cutoffs | ms |
|:---|---:|
| ModelMetrics | 1.58 |
| repeated confusionMatrix() | 20.4 |
| base R | 5.23 |
| caret | 794 |

The eight statistics of `caret::thresholder()` on MM-50's saved predictions.
All routes agree within 1e-12.

## Memory

| Peak memory, MB | 1.2.2.2 | 2.0 |
|:---|---:|---:|
| Data only | 232 | 231 |
| `auc()` | 421 | 231 |
| `gini()` | 646 | 232 |
| `brier()` | 232 | 231 |
| `recall()` | 231 | 231 |
| `logLoss()` | 272 | 231 |
| Data only, two classes | 500 | 498 |
| `mlogLoss()`, two classes | 739 | 508 |
| Data only, ten classes | 309 | 307 |
| `mauc()`, ten classes | 492 | 329 |
| `mlogLoss()`, ten classes | 397 | 328 |

Median of three whole R processes. Binary and two-class data have five million
rows, and ten-class data one million. [summary.tsv](evidence/m1-max/summary.tsv)
has the bytes that R allocated in each call.

## Very large data

| ms, and GB for the whole process | 1.2.2.2 | 2.0 |
|:---|---:|---:|
| `auc()`, 10 million rows | 735 | 138 |
| `brier()`, 10 million rows | 140 | 13.7 |
| `logLoss()`, 10 million rows | 212 | 108 |
| Peak memory, 10 million rows | 0.83 GB | 0.34 GB |
| `auc()`, 100 million rows | 8185 | 2648 |
| `brier()`, 100 million rows | 1406 | 137 |
| `logLoss()`, 100 million rows | 2078 | 1067 |
| Peak memory, 100 million rows | 6.70 GB | 2.49 GB |

[Three calls](evidence/m1-max/large.tsv) per build, in one round. AUC keeps less of its lead at 100
million rows, 3.1× instead of 10×.

## Limits

- Random data from one seed. Real scores can be easier or harder to put in order.
- The budget was only applied on the M1 Max and the hosted machines above. Hosted
  machines are shared, so their timings vary more.
- Several threads are measured in [MM-24](../mm-24/README.md), not here.
- `data.table` has no OpenMP on the M1 Max. On the hosted
  machines it uses two threads by default, which takes `auc()` in 1.2.2.2 from 106
  to 72 ms on Linux. 2.0 takes 14.5 ms on one.
- No 1.x release has the corrected formulas yet, so that comparison is open.
  Add it to [setup.sh](setup.sh) when one is published.
- GitHub assigns the processors. Runs before the fixes above got an Intel one for Linux
  and an AMD one for Windows, and flagged the same calls.

## Left for other tickets

MM-26 documents every function and the changed defaults. MM-28 checks the
packages that depend on ModelMetrics.

## Reproduce

```sh
Rscript --vanilla tools/ci/build.R
sh tools/mm-25/setup.sh artifacts/baselines
sh tools/mm-25/run.sh artifacts/baselines artifacts/library artifacts/benchmark
Rscript --vanilla tools/mm-25/tables.R check
```

The whole run takes about six minutes on the M1 Max. `tables.R` prints the tables
on this page and in the article, and `check` stops if they differ from the
evidence. Other packages are optional. The [hosted workflow](../../.github/workflows/benchmarks.yaml)
runs on Linux, Windows and an Intel Mac when the scripts change.
