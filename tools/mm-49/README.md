# MM-49 · Release review and integration evidence

**The 1.x release remains on hold.** The fitted classification error repair
passed the automated comparisons. Six numerical comparisons failed on
the proposed maintenance archive, which still needs independent review.

The [MM-13 development review](../mm-13/README.md) now passes all six
checks on its own build. The archived maintenance candidate and its
independent review status are unchanged.

## Which results apply to which build?

- The [original review](https://github.com/JackStat/ModelMetrics/tree/671459de09b759497407ef09d035be7721bd466d/tools/mm-49)
  compared CRAN 1.2.2.2 with candidate 1.2.2.3 at `ee258be`. The
  [archive digest](evidence/archive.txt), [method table](methods.md) and
  [candidate output](evidence/review.txt) refer to that archive only.
  The [baseline](evidence/downstream-baseline.txt) and
  [candidate](evidence/downstream-candidate.txt) downstream probes show
  Dyn4cast's fitted error changing from 1 to 0.25 with row names preserved.
- Development 1.2.3 at [b39585e](https://github.com/JackStat/ModelMetrics/commit/b39585e8edd5904f17cc9cec3d54b91ea22b7d1b)
  carries the fitted-method and ranking repairs. Its [model comparison](evidence/integration-models.txt)
  records the five supported fits, cutoff and alignment controls, and rejections.
  The regression cases use explicit labels only. See the [package tests](../../tests/testthat/test-fitted-ce.R).

## Numerical findings on the earlier archives

The [baseline](evidence/blockers-base.txt), [maintenance candidate](evidence/blockers-candidate.txt)
and [development build](evidence/blockers-integration.txt) all produced the following
results against the [proposed contract](../mm-02/README.md).

| Public metric and input | Observed | Reference |
| --- | ---: | ---: |
| Specificity with a negative exactly at the cutoff | 0 | 1 |
| Gini with tied scores, negatives first | −1 | 0 |
| Gini with tied scores, positives first | 1 | 0 |
| Poisson log loss with count and mean 5 | 5.787492 | 1.740302 |
| Multiclass AUC with reversed named columns | 0 | 1 |
| Multiclass log loss with reversed named columns | 1.956012 | 0.164252 |

## Reproduce on a development checkout

Follow the [check prerequisites](../ci/README.md), then run from the repository root.

```sh
Rscript --vanilla tools/ci/build.R
sh tools/ci/review.sh
Rscript --vanilla tools/mm-49/blockers.R artifacts/library
```

The CI review now requires correct fitted results and runs the six-case
release probe. It exits 1 if any comparison misses
its reference by more than 1e-12. Recheck the exact replacement archive after
fixes and obtain independent method review before releasing it.
