# Moving from the two pinned builds to the proposed contract

The [CRAN 1.2.2.2 log](cran.log) and [GitHub 1.2.3 log](github.log) record
the same results for the calls in [observe.R](observe.R). Fitted examples
come from [MM-46](../mm-46/README.md). The [MM-01 comparison](../mm-01/evidence/comparison.json)
records the version-specific matrix option. Results in the proposal column
are expectations for implementation. All new options below are for 2.0.

Use these inputs for the examples.

```r
y <- c(0, 1)
s <- c(.5, .9)
f <- factor(c("no", "yes"), levels = c("no", "yes"))
actual <- factor(c("a", "b"), levels = c("a", "b"))
p <- cbind(b = c(.2, .9), a = c(.8, .1))
```

## Binary decisions and ranking

| Affected calls | Observed in 1.x | Proposed result and migration |
| --- | --- | --- |
| `confusionMatrix(y,s)`, specificity / tnr, MCC, kappa | Matrix correct on both rows. Specificity 0, `mcc(y,s,.5)` NaN, kappa 0. | Strict > makes all three metrics 1. For the old inclusive decisions use e.g. `specificity(y,s,inclusive=TRUE)` → 0. Inclusive MCC is NA with a warning, kappa 0. Apply the same option to the matrix and other rates for a consistent report. |
| Matrix names | `use_names=TRUE` errors on CRAN and labels axes on GitHub. | `confusionMatrix(y,s,use_names=TRUE)` labels predicted rows and actual columns. Omit the option for the existing unnamed shape. |
| Binary factors and characters | `specificity(f,c(.2,.9))` gives NaN. `auc(c("yes","no"),c(.1,.9))` gives 0 with the captured collation. | Factor labels map by event. `specificity(f,c(.2,.9),event="yes")` → 1. If scores represent “no”, specify `auc(c("yes","no"),c(.1,.9),event="no")` → 1. Text labels whose order depends on capitals or the locale, such as “Good” and “bad”, error without `event`. |
| Numeric 1/2 classes | `auc(c(1,2),c(.2,.9))` gives 0. | The unmapped call errors. `auc(c(1,2),c(.2,.9),event=2)` → 1. Make the same mapping for all binary metrics. |
| Score direction | `auc(y,c(800,500),direction="lower")` gives 0 because the option is ignored. | Same call → 1. Use the lower direction only when smaller scores indicate greater event risk. |
| Weighted evaluation | `auc(c(0,1,0),c(.1,.5,.9),weights=c(2,3,1))` gives 1/2. | Same call → 2/3. Omit weights for 1/2. Review existing uses of `...` for ignored arguments. |
| Binary Gini | `gini(c(0,0,1,1),rep(.5,4))` gives −1, reversing labels gives 1. | Both give 0 with half credit for ties. Recompute tied rankings. Use a separate concentration measure for continuous outcomes. |
| Single-class ranking | `auc(c(0,0),c(.1,.2))` gives NaN. | Same call → NA with a warning. Handle missing discrimination separately from valid losses. |
| Precision / ppv, NPV, recall / sensitivity / tpr, specificity / tnr, F scores, MCC and kappa | `precision(y,c(.1,.2))` and `npv(y,c(.8,.9))` give 0. `f1Score(c(0,0),c(.2,.3))` gives NaN. | These three calls each give NA with a warning. Use `is.na()` to flag undefined ratios. `f1Score(y,c(.1,.2))` still gives zero because its denominator is positive. |
| F-beta | `fScore(y,c(.1,.8),beta=0)` gives 1. | Zero, negative and nonfinite beta error. Use `precision(y,c(.1,.8))` → 1 for precision alone. |
| Vector CE | `ce(y,c(.2,.8))` compares the numeric inputs as labels and gives 1. Reversed factor codes for matching labels also give 1. | Numeric label mode remains literal. `ce(y,c(.2,.8),type="probability")` → 0. `ce(f,factor(c("no","yes"),levels=c("yes","no")))` → 0 by label. |

## Fitted CE for the maintenance release

These numbers use the [captured synthetic fits](../mm-46/reproduce.R). Recompute
prior fitted-model reports from the original labeled rows. Compare new values
against explicit decisions. The vector equivalents below can be used today
with the fitted objects and data from that script.

| Method | Observed | Proposed result and equivalent explicit decision |
| --- | ---: | --- |
| Binomial glm | 1 | 0.25 with `ce(d$y, as.integer(predict(bin,type="response") > .5))`. |
| Binomial glmerMod | 1 | 0.1875 with `ce(train$y, as.integer(predict(mixed,type="response",re.form=NULL) > .5))`. |
| randomForest | 0.989583 | 0.4375 with `ce(train$y, as.integer(predict(forest,type="prob")[,"1"] > .5))`. Supplying new data changes the prediction basis. |
| Bernoulli gbm | 1 | 0.4375 with `ce(train$y, as.integer(predict(boost,train,n.trees=20,type="response") > .5))`. |
| Classification rpart | 0.286311 | 0.4375 with `ce(train$y, as.integer(predict(tree,type="prob")[,"1"] > .5))`. Use explicit classes for a custom cost rule. |
| lm and regression rpart | 1 and 0.121606 | Both fitted calls error. If a 0.5 threshold is justified, `ce(d$y, as.integer(predict(linear) > .5))` → 0.25 and `ce(train$y, as.integer(predict(regtree) > .5))` → 0.4375. |
| Poisson glm | 1 for the MM-46 count fit | Reject automatic classification. Use `logLoss(counts$y,predict(poisson_fit,type="response"),"poisson")` after the count-loss repair, or specify an actual decision problem. |

## Losses, missingness and validation

| Affected calls | Observed in 1.x | Proposed result and migration |
| --- | --- | --- |
| Missing values across metrics | `mse(c(1,NA,4),c(2,3,4),na_rm=TRUE)` gives NA. | Default errors. The displayed call jointly omits row 2 and gives 1/2. For groups and weights use [the same mask](examples.md#additional-omission-example). |
| Binary Brier and log loss | For `y` and `c(-.1,1.1)`, Brier is 0.01 and log loss is approximately 1e−15. | Both error. Supply valid probabilities, e.g. `brier(y,c(.1,.9))` → 0.01 and `logLoss(y,c(.1,.9))` → −log(0.9). Check the model's response scale before scoring. |
| Poisson log loss | `logLoss(5,5,"poisson")` gives 5.787492. With mean 0, counts 0 and 1 give 1e−15 and 34.538776. | Same calls give 1.740302, 0 and +Inf. Supply original count means, including values above 1. Recalculate any reports based on clipped means. |
| MSLE and RMSLE | `msle(-.5,0)` gives 0.480453. | Both reject negative inputs. For signed outcomes use e.g. `mse(-.5,0)` → 0.25, with a different loss interpretation. |
| Multiclass column order | `mauc(actual,p)` gives macro 0 and per-class 0,0. `mlogLoss(actual,p)` gives 1.956012. | Same calls match names, giving macro 1, per-class 1,1 and loss −log(0.8×0.9)/2 ≈ 0.164252. For both old and new builds explicitly reorder with `p[,levels(actual),drop=FALSE]`. |
| Multiclass validation | `mlogLoss(actual,p*.5)` gives 2.649159 even though rows sum to 0.5. | Reject invalid rows. Supply the original normalized `p`. For unnamed columns declare order with `colnames(p) <- c("b","a")` before scoring. |

## Structural changes and new report behavior

The following examples follow the [source interface](../../R/ModelMetrics.R)
and proposed contract. Invalid native inputs were excluded from the capture.

- **Lengths and domains.** Existing wrappers can pass unchecked lengths or
  class indices into native code. Reject `ce(c(0,1),1)` and unrecognized
  multiclass labels before indexing. Supply two aligned decisions, e.g.
  `ce(y,c(1,1))` → 0.5. Correct the label mapping instead of relying on
  numeric column offsets. Reject misplaced options such as `auc(y,s,wieghts=y)`.
- **Groups.** Replace separate splits with
  `modelMetrics(c(0,1,0,1),c(.1,.2,.8,.9),metrics="auc",group_by=c("A","A","B","B"))`.
  The summary has two rows with AUC 1 each. Dropping `group_by` gives pooled
  AUC 0.75. For absent multiclass levels retain the class result as NA and
  identify the affected group before choosing a different class vocabulary.

## Recreate the 1.x observations

Run from `tools/mm-02` with the location printed by the [MM-01 runner](../mm-01/README.md#reproduce).
The output is a transcript of existing functions. No proposed implementation
is loaded.

```sh
Rscript --vanilla observe.R ../mm-01/.local/run.XXXXXXXX/cran
Rscript --vanilla observe.R ../mm-01/.local/run.XXXXXXXX/github
```

The [fixture file](fixtures.json) is an unchanged copy of
`ModelMetrics-2.0-Team/checks/fixtures.json` from the revision 2 handoff.
Its SHA-256 is `679371a0fb3c21ac3b040c2bfe7de665e1d46991e5ff1572d45877adc781d88a`.
