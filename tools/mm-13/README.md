# MM-13 · Weighted AUC, binary Gini and Somers’ D

[Local evidence](evidence.txt) · [Installed review](verify.R) ·
[Package tests](../../tests/testthat/test-weighted-ranking.R) ·
[Native kernel](../../src/core/weighted_auc.hpp) ·
[Interactive checks](lab.js)

## Contract

For an event and a non-event, count a win if the event has the more
favorable score, a loss if the non-event does and half a win for a tie.
By default larger scores favor the event. Each pair contributes the
product of its case weights. Binary Gini and Somers’ D of the score given
the outcome measure the winning mass minus the losing mass, divided by all
cross-class pair mass. Same-class pairs never enter the denominator.

```r
y <- c(0, 1, 0)
x <- c(.1, .5, .9)
w <- c(2, 3, 1)
auc(y, x, weights = w)                          # 2/3
gini(y, x, weights = w)                         # 1/3
somers_d(y, x, weights = w, direction = "lower") # -1/3
```

The event beats weight 2 and loses to weight 1. Its own weight of 3 gives
six winning pairs and three losing pairs. Multiplying either class by a
positive constant multiplies both totals equally. Input weights must be
finite and nonnegative, and their sum must be representable. Zero weights
drop out. Missing rows require `na_rm = TRUE`. Without positive mass in
both classes the shared input policy returns a warning and `NA_real_`.

## Implementation

[Binary Gini and Somers’ D](../../R/gini.R) use the same
[AUC](../../R/auc.R) as vector and fitted ranking. Both return
`2 * AUC - 1`. Equal retained weights use the [MM-12 routes](../mm-12/README.md).
For unequal weights, the [bridge](../../src/weighted_auc.cpp) validates
lengths before conversion and finds the largest weight in each class.
The kernel scales each class by a power of two so that pair products stay
in range. It scans monotone scores directly or sorts one index vector.
Exact ties enter the calculation together. Compensated sums track block
mass, previous class mass, wins and losses. Splitting the same tied mass
between both totals gives exactly one half for constant scores.

## Compatibility and review

Recompute earlier Gini reports that included ties between the two classes.
On four equal scores with outcomes 0, 0, 1, 1, MM-12 returned −1 or +1
depending on row order. MM-13 returns zero for every permutation.
All existing positional arguments, defaults and fitted registrations remain.
`somers_d()` is a new vector export. Vector options for `gini()` are named.
Fitted models still use their retained response-scale scores. Supply
explicit vectors for evaluation weights or a different score direction.
Continuous-response concentration measures remain separate under MM-43.

The installed review checks the supplied [fixtures](../mm-02/fixtures.json),
independent signed comparisons, integer replication, fractional weights,
rescaling, omitted zero weights, event definition, direction and row order.
The [fitted audit](../mm-09/verify.R) compares all five supported Gini
methods with the mean sign of event versus non-event score differences.
The [six numerical checks](../mm-49/blockers.R) now run as required checks
on the installed development build. Independent approval of a release
archive and downstream compatibility review remain separate.

## Reproduce

From the repository root with the [CI dependencies](../ci/README.md) and
Node.js installed, run

```sh
Rscript --vanilla tools/ci/build.R
Rscript --vanilla tools/ci/check.R
make -f tools/ci/Makefile native
make -f tools/ci/Makefile sanitize
sh tools/ci/review.sh
Rscript --vanilla tools/mm-05/verify.R
Rscript --vanilla tools/ci/preview.R
COVERAGE_BASE=590af60b0af7859a189b65ae157dfc904c29572e Rscript --vanilla tools/ci/coverage.R
sh tools/mm-10/openmp.sh
```

The diagnostic build requires OpenMP. Its worker probe is test-only.
See `artifacts/review/weighted-ranking.txt`, `numerical-checks.txt` and
`fitted-metrics.txt` in the same directory for per-run results.
