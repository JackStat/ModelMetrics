# How to derive the 90 fixture answers

[Contract](README.md) · [Original inputs and full-precision answers](fixtures.json) · [Migration](migration.md)

These are proposed reference values. They describe what a reviewer should
derive before looking at package output. In each JSON input, `y` is truth,
`x` is the prediction, `w` defaults to ones, and `classes` lists column order.
Use event 1, higher scores first, and strict > 0.5 unless overridden. CE here
uses probabilities. JSON `null` means undefined (R `NA_real_`), while `"Inf"`
means positive infinity. Check counts, ordering, dimensions and missingness
exactly. Allow absolute error 1e−12 on bounded answers and 1e−12 times
max(1, absolute reference) on finite unbounded losses.

## Ranking and curves

| Case | Calculation and result |
| --- | --- |
| `tie` | The two events win 1½ and 3 of their three comparisons. AUC = 4½/6 = 0.75 and Gini = 0.5. |
| `all_tied` | All four pairs get half credit in every ordering. AUC = 0.5 and Gini = 0. One block moves TPR and FPR together to 1, so KS = 0. That block captures every positive at precision 2/4, giving average precision 0.5. |
| `weighted` | The event of weight 3 outranks negative mass 2 and loses to mass 1. AUC = 6/9 = 2/3 and Gini = 1/3. |
| `inverse` | The only event loses the pair. AUC = 0, Gini = −1. Selecting the negative first gives TPR−FPR = −1, so KS = 1. |
| `adjacent` | 0.5000000000000001 is greater than 0.5. The pair is a win, giving AUC = Gini = 1. |
| `precision_recall` | One of two pairs wins, giving AUC = 1/2. PR points (recall, precision) are (0,1), (1/2,1), (1/2,1/2), (1,2/3). AP = 1/2 + (1/2)(2/3) = 5/6. Trapezoids give 1/2 + (1/2)(1/2+2/3)/2 = 19/24. |
| `partial` | Three wins in four pairs give AUC = 3/4. TPR is 1/2 up to FPR 1/2 and then 1. Raw area on [1/4,3/4] is 1/8 + 1/4 = 3/8. Maximum gap KS = 1/2. |
| `two_vintages` | Both within-group pairs win, giving AUC_A = AUC_B = 1. The A event loses to the B negative. The B event wins against both negatives. Pooled AUC = 3/4. |

## Decisions and weights

Counts below are in **TN, FP, FN, TP** order, the column-major order of the
R matrix. Derive all ratios from the same four cells.

| Case | Calculation and result |
| --- | --- |
| `boundary` | Strict > yields decisions 0,1 and counts (1,0,0,1). CE = 0. Accuracy, specificity, recall, MCC and kappa are all 1. |
| `boundary_inclusive` | With ≥ both decisions are 1. Counts (0,1,0,1) give accuracy 1/2, specificity 0, recall 1 and kappa 0. MCC is NA because the predicted-negative margin is zero. |
| `one_class` | Counts (2,0,0,0). AUC and Gini lack positive mass. Precision and recall have zero denominators. All four are NA. Specificity = 1 and Brier = (0.01 + 0.04)/2 = 0.025. |
| `no_predicted_positive` | Counts (1,0,1,0). Precision is NA. Recall = 0/1 and F1 = 0/1. Specificity = 1 and CE = 1/2. |
| `zero_weight` | All three rows are retained. Only the middle negative has mass, so W = 1. AUC and recall are NA. Brier = (0.1−0)² = 0.01. |
| `article_a` | Both events beat both negatives, so AUC = 1. Neither clears 0.5, so recall = 0. Brier = (0.01+0.04+0.49+0.36)/4 = 0.225. |
| `article_b` | Ranking stays perfect, AUC = 1. Both events clear 0.5, so recall = 1. Brier = (0.01+0.04+0.04+0.01)/4 = 0.025. |

### mixed_counts

With a negative score exactly at 0.5, strict comparison gives TN = 2,
FP = 1, FN = 1, TP = 3. The total is 7.

| Outputs | Hand calculation |
| --- | --- |
| Precision, NPV, recall, specificity | 3/4, 2/3, 3/4, 2/3 |
| F1, balanced accuracy, Youden J, Jaccard | 6/8 = 3/4, (3/4+2/3)/2 = 17/24, 3/4+2/3−1 = 5/12, 3/5 |
| LR+, LR−, diagnostic odds | (3/4)/(1/3) = 9/4, (1/4)/(2/3) = 3/8, (3×2)/(1×1) = 6 |
| Kappa, MCC | (5×7−25)/(49−25) = 5/12 and (6−1)/sqrt(4×4×3×3) = 5/12 |

## Loss and calibration

| Case | Calculation and result |
| --- | --- |
| `count5` | −log P(Y=5 given mean 5) = 5−5 log(5)+log(120) ≈ 1.740302180612. |
| `count0` | A zero-mean Poisson gives probability 1 to zero. Loss = 0. |
| `impossible_count` | A zero-mean Poisson gives probability 0 to two. Loss = +Inf. |
| `named_classes` | Mapping columns b,a,c gives observed probabilities 0.8, 0.7, 0.7. Mean loss = −log(0.8×0.7×0.7)/3 ≈ 0.312164479731. Every class beats both other rows in its own column, giving macro AUC = 1. |
| `regression` | Residuals 0,−2,2 give MAE = 4/3, MSE = 8/3 and RMSE = sqrt(8/3). Log residuals 0,−log(2),log(2) give MSLE = 2 log(2)²/3 ≈ 0.320302009279 and RMSLE ≈ 0.565952303007. |
| `bins` | Each bin contains two rows with event rate 0.5. Mean probabilities are 0.2 and 0.9, including the final 1. ECE = (0.3+0.4)/2 = 0.35. O/E = 2/2.2 = 10/11. |

## Additional omission example

For groups `B,A,B,A,C,NA`, truth `0,1,1,0,1,1`, scores `0.1,0.8,NA,0.2,0.6,0.7`
and weights `1,2,3,0,NA,1`, the default errors. Joint omission removes rows
3, 5 and 6. Row 4 is complete with zero mass.

| Group | Input | Retained | Weight | Brier | AUC reason |
| --- | ---: | ---: | ---: | ---: | --- |
| B | 2 | 1 | 1 | 0.01 | one_class |
| A | 2 | 2 | 2 | 0.04 | one_class |
| C | 1 | 0 | 0 | NA | empty |

The missing key accounts for the remaining input row. The pooled Brier is
(0.01 + 2×0.04)/3 = 0.03 and pooled AUC is 1. Changing both retained positive
weights to zero leaves three complete rows and produces `zero_weight` for
both pooled scalars. Negative weights always raise an error.
