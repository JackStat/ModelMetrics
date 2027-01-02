# MM-11 · Independent ranking references

[Review results](evidence.txt) · [Test helpers](../../tests/testthat/helper-ranking.R) ·
[Package tests](../../tests/testthat/test-ranking-references.R) ·
[Input recipes](cases.R) · [Installed-package review](verify.R)

The references use base R and do not call ModelMetrics. They take aligned
finite scores and binary outcomes already encoded as 0 and 1. Larger
scores indicate the event. Weights must be finite and nonnegative with
a finite sum. Zero-weight rows are removed. A missing class returns
`NA_real_`. The package tests separately check the public warnings.

| Reference | How it computes AUC | Use |
| --- | --- | --- |
| `auc_pairs()` | Compare every event with every non-event, awarding half a win on exact equality. Weight pairs by the product of their class-normalized weights. | Tiny inputs, limited to one million pairs |
| `auc_ranks()` | Sum average event ranks and subtract the minimum possible rank sum. Divide by the number of pairs. | Unweighted data at scale and explicit integer replication |
| `auc_blocks()` | Integrate the ROC trapezoids between complete descending tie blocks. | Weighted or unweighted data, including curve checks |

`ranking_blocks()` uses original row position as a secondary key. It returns
the score, cumulative row count and cumulative positive and negative mass
after each block. Adjacent representable scores stay separate. Signed
zeros tie. For the ROC area the origin is added before integration.

## Reproduce

From the repository root, use the [CI prerequisites](../ci/README.md).
The full grid runs in the review job to keep routine package checks short.

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
Rscript --vanilla tools/mm-11/verify.R
```

The [review script](../ci/review.sh) saves `artifacts/review/ranking.txt`.
If a numerical comparison fails, read
`readRDS("artifacts/review/ranking-failure.rds")` for the case ID,
full-precision inputs, weights, expected answer and observed results.
The tests use an absolute tolerance of 1e-12 for AUC. Counts, score
boundaries, dimensions and undefined values are checked separately.

### Exhaustive and adversarial cases

The 30 nonconstant five-bit label masks are crossed with 243 base-three
score vectors. The least significant bit and trit identify the first row.
The same pair result must hold for both integer scores 0, 1, 2 and their
transformation `(x - 1) * .01`. Each case also checks reordered rows,
score reversal and the lower-score direction. Two five-row examples
exercise all 120 permutations each.

```r
source("tests/testthat/helper-ranking.R")
source("tools/mm-11/cases.R")
d <- ranking_five(mask = 18L, code = 211L)
auc_pairs(d$y, d$x)
d <- ranking_case(13000L, "subnormal")
c(ranks = auc_ranks(d$y, d$x), blocks = auc_blocks(d$y, d$x))
```

The 120 larger checks use eight sizes and 15 distributions, with a
separate deterministic seed for each combination. These R recipes follow
the team's prototype categories and use R's random generator. Other
cases include the [MM-02 fixtures](../mm-02/fixtures.json), [issue #29](https://github.com/JackStat/ModelMetrics/issues/29)
with seed 52, and 400 weighted cases with seed 1103. Integer weights
are compared to literal replication. Both weight families check common
and class-specific rescaling, row permutations, reversal and zero removal.

## Follow-up

The references add no public API or runtime dependency. The historical
issue #29 variation did not recur here. Its original cause remains open.
Use these references for the MM-12 candidate routes before timing them.
The fixture identity `2 * AUC - 1` describes tie-neutral binary Gini.
The current `gini()` preserves input order within ties, so the two
[MM-49 tied-score checks](../mm-49/blockers.R) remain open for MM-13.
Document that change alongside the implementation. MM-14 can use the
block counts for curve checks.
