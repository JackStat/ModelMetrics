# MM-19 · Threshold diagnostics

[Public functions](../../R/diagnostics.R) · [Definitions](../../man/threshold_diagnostics.Rd) ·
[Shared formulas](../../R/decisions.R) · [Tests](../../tests/testthat/test-diagnostics.R)

The nine scalar functions use the existing fixed-cutoff scan. The internal
grouped sweep calls the same formulas for each row of counts. Public names
follow the project fixtures. The table retains its existing column names.

| Public call | Sweep column |
| --- | --- |
| accuracy | accuracy |
| balancedAccuracy | balanced_accuracy |
| fpr, fnr | fpr, fnr |
| youdenJ | youden_j |
| jaccard | jaccard |
| lrPlus, lrMinus | lr_plus, lr_minus |
| diagnosticOdds | diagnostic_odds |

The default is strictly above 0.5. Set `inclusive = TRUE` to count ties as
events. Zero denominators yield NA and one scalar warning. Reports retain
per-row reasons. Likelihood and odds ratios divide paired factors before
multiplication, with a log-scale fallback for extreme weights. Existing
precision, recall and specificity aliases retain their definitions.

## Reproduce

Run `Rscript tools/ci/build.R` and then `Rscript tools/mm-19/verify.R`.
On R 4.6.2 for macOS arm64, 144 results matched independent weighted counts
within 1e-12 over 3,000 rows, four cutoffs including a repeat, and both
comparators. The package tests also cover mixed_counts, boundary and
boundary_inclusive, undefined denominators, extreme weights and missing
rows. The public combined report remains with MM-20. The full selector
and migration guide remain with MM-26 and MM-27.
