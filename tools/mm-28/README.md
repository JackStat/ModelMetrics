# MM-28 · Compare the beta candidate with 1.x and check the packages that use it

[Comparison with 1.x](compare.R) · [Every function and argument](evidence/interface.tsv) ·
[Reasons for changed results](evidence/cran-reasons.tsv) · [Downstream workflow](../../.github/workflows/downstream.yaml) ·
[Downstream results](evidence/downstream.tsv) · [Checks](evidence.txt)

**Recommendation: ready for a beta that people install from GitHub. Not ready for
CRAN.** Nothing from 1.x is missing, and each changed result has a reason. Eight of
the nine packages that use ModelMetrics work as before. The ninth, Dyn4cast, needs
a [small change](patches/Dyn4cast.patch) first. The maintainer decides.

| Candidate | |
|:---|:---|
| Version | 1.99.0, so that a beta can be told apart from 1.2.3 |
| Commit | [6ef17cf](https://github.com/JackStat/ModelMetrics/commit/6ef17cf8ed0d78f1b2ff3cee19b422f45c2f8e70) |
| Archive | `ModelMetrics_1.99.0.tar.gz`, 131 files that match the commit |
| SHA-256 | `efd8f50a6e255107afa542b8771e0accaccd2c7cfcf64137a1f048aaaf4e1f2b` |
| From | [Workflow run 53289595851](https://github.com/JackStat/ModelMetrics/actions/runs/53289595851), kept for 90 days |

Every hosted check installed this one archive. The checks on Apple silicon used a
local build of the same code.

## The check found a bug

Dyn4cast and sGMRFmix stopped with an error. The new input checks accepted only
bare vectors, but `predict()` returns a matrix with one column for some models, and
forecasts are time series. 1.x accepted both. So do these now, along with labelled
numbers, in every function and for fitted models. Dates, times and `integer64` are
an error, because the number that R stores for them isn't their value.

The comparison used only bare vectors, which is why it passed. It now makes 831 more
calls with other forms, and 810 of them fail with the earlier build.

## Functions

| | In both 1.x builds | Same | More arguments | Removed or moved | New |
|:---|---:|---:|---:|---:|---:|
| Functions | 25 | 10 | 15 | 0 | 15 |
| Methods | 57 | 47 | 10 | 0 | 0 |

New arguments come after the old ones, so calls by position still work.

## Results

[compare.R](compare.R) makes the same 4,539 calls in 1.2.2.2, in 1.2.3 and in the
candidate. It works out the right answer for each call in base R, and stops if the
candidate has another one or if a result changed without a reason.

| | CRAN 1.2.2.2 | GitHub 1.2.3 |
|:---|---:|---:|
| Same result | 3,674 | 3,675 |
| Changed for a known reason | 865 | 864 |
| Wrong or unexplained | 0 | 0 |

Linux, Windows, Intel macOS and Apple silicon agree. "Same" means equal to 12 digits.

| Reason | Calls | Example, 1.2.2.2 → candidate | Basis |
|:---|---:|:---|:---|
| A score equal to the cutoff is the non-event everywhere | 106 | `tnr()` 0 → 0.18 | Approved |
| Undefined results are `NA` with a warning | 46 | `ppv()` with nothing flagged 0 → `NA` | Approved |
| A missing value is an error, or dropped with `na_rm` | 175 | `confusionMatrix()` a count → error | Approved |
| Values outside the domain are an error | 78 | `brier()` of scores 283,876 → error | Approved |
| Codes other than 0 and 1 need `event` | 85 | Classes 1 and 2: a count → error | Approved |
| Class probabilities sum to 1 | 20 | `mlogLoss()` 1.40 → error | Approved |
| Classes are matched by name, not by position | 97 | Factor in `confusionMatrix()` 0 0 3 → 3 2 2 | Approved for the default event |
| Class columns are matched by name | 80 | `mauc()` with columns in another order 0.61 → 0.39 | Approved for unnamed columns |
| `weights`, `direction` and `na_rm` are used | 13 | `auc()` with weights 0.5 → 0.67 | Approved for unknown options |
| Fitted models are scored on the right scale | 39 | `ce()` of a logistic fit 1 → 0.28 | Approved for `ce()` |
| A tie counts half in `gini()` | 62 | 0.19 → 0.17 | Contract |
| Poisson means aren't clipped to 1 | 20 | `logLoss()` 4.70 → 2.69 | Contract |
| False alarms without an event give an F score of 0 | 10 | `NaN` → 0 | Contract |
| `use_names` labels the matrix | 1 | error → labels, as in 1.2.3 | Contract |
| A matrix with several columns counts column by column | 12 | `auc()` error → 0.34 | **New here** |
| Dates, times and `integer64` are an error | 21 | `mae()` of dates 0.33 → error | **New here** |

"Approved" is the [sign-off](../mm-02/README.md#maintainer-sign-off) of 1 January 2027.
"Contract" follows from the [definitions](../mm-02/README.md), but isn't one of the
eight approved rules. The [migration guide](../../vignettes/articles/migration.Rmd)
shows each change except the matrix with several columns, where the old AUC was wrong
or an error. It left out the F score until now.

## Packages that use ModelMetrics

The CRAN and Bioconductor indexes still list the nine packages recorded in
[MM-01](../mm-01/README.md), on 2 January 2027. Each went through `R CMD check` with
1.2.2.2 and with the candidate, including its vignettes and the tests that are
skipped on CRAN. The status of every step and the printed output of examples and
tests were compared.

| Package | Uses | With the candidate |
|:---|:---|:---|
| Dyn4cast 11.11.28-3 | 20 functions | **Example and test fail.** Same as before with the patch |
| RaSEn 3.0.0 | `auc()` | Same |
| TSPred 5.1.1 | `rmse()` | Same |
| interflex 1.4.1 | `logLoss()` | Same |
| preciseTAD 1.24.0 | `mcc()` | Same |
| NHSRdatasets 1.0.0 | `auc()` of a fit, in a vignette | Same |
| bigstatsr 1.6.2 | `auc()`, in a test | Same |
| sGMRFmix 0.3.0 | `auc()` and `f1Score()`, in a vignette | Same, after the fix above |
| swag 0.1.0 | Nothing. It only suggests the package | Same |

**Dyn4cast** asks for log loss, precision, recall, the Brier score and Gini for a
linear model of counts. None of them exists for such an outcome. 1.x returned
numbers anyway, for example a mean log loss of −480 and a Brier score of 8. The candidate stops, which is an approved rule.
The patch returns 0 for these five, as Dyn4cast already does for AUC and kappa. With
it, the package passes with both versions, so its author can release first.

The change to `ce(fit)` also corrects a result in Dyn4cast. On a small logistic fit
it reports a classification error of 1 with 1.x, and the right 0.25 with the candidate.

## Related issues

- [#29](https://github.com/JackStat/ModelMetrics/issues/29), an AUC that changed
  between calls: 200 calls gave one answer in both 1.x builds and in the candidate,
  on all four systems. The report was for 1.2.2 on macOS 10.15 with a development
  version of R. That setup wasn't available.
- [#23](https://github.com/JackStat/ModelMetrics/issues/23), a crash in `auc()`
  inside caret: the code runs in every build. The original setup, R 3.4.3 on macOS
  10.12, wasn't available either. caret has since moved to pROC.

Neither was reproduced, so neither is shown to be fixed. The code they point to is
gone: 2.0 ranks on one thread and checks lengths first.

## Decisions for review

1. Go ahead with a beta from GitHub.
2. Accept one-column matrices, time series and labelled numbers, and read a matrix
   with several columns column by column. sGMRFmix does this.
3. Keep the error for Dyn4cast's five metrics, and send its author the patch before a
   CRAN release. Nothing was sent.
4. Number the beta 1.99.0.

No route through the code has to be disabled.

## Before CRAN

- Dyn4cast has the patch, or its author has had the notice that CRAN asks for.
- An independent statistical review, and a second person for the
  [40 changed interfaces](../mm-51/README.md).
- Approval of the combined report (MM-20), groups (MM-21) and calibration (MM-22).
- This check again on the final archive. [Repeat it](#reproduce) shortly before, because
  packages change.

## Limits

- Only packages on CRAN and Bioconductor that name ModelMetrics directly. Code on
  GitHub, and packages that reach it through another one, weren't searched.
- The packages were checked on Linux only. `mlr3extralearners`, which interflex
  suggests, isn't on CRAN and wasn't installed.
- The calls are made-up data, and both old builds were compiled with today's R.

## Reproduce

The workflow runs when its scripts change, or by hand from the Actions tab. For the
comparison with 1.x on your computer:

```sh
Rscript --vanilla tools/ci/build.R
sh tools/mm-25/setup.sh artifacts/baselines
Rscript --vanilla tools/mm-28/compare.R artifacts/baselines/cran artifacts/library artifacts/compare cran
```
