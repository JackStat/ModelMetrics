# MM-18 · Regression and Brier accumulation

[Combined R path](../../R/residuals.R) · [Accumulator](../../src/core/residuals.hpp) ·
[Regression tests](../../tests/testthat/test-residuals.R) · [Native tests](../ci/native.cpp)

The internal combined path validates once and accumulates requested errors
in one scoring pass. MAE, MSE, RMSE, MSLE and RMSLE accept named vector
weights. Fitted methods retain their existing row and argument rules. Brier
uses the same squared residual with binary truth and probability validation.
Only log errors require nonnegative regression responses and predictions.

Power-of-two scaling keeps the exponent separate through multiplication,
summation, division by total weight and the final square root. A finite root
can survive even if the squared mean rounds to infinity or zero. The log
difference uses log1p of the gap divided by one plus the smaller input,
which preserves differences for nearby large values. The shared mask handles
missing values and weights consistently. MM-20 will own the public report.

## Reproduce

Run `Rscript tools/ci/build.R`, `Rscript tools/mm-18/verify.R` and
`make -f tools/ci/Makefile native`. The package tests cover the regression
and both article fixtures, fractional and zero weights, extreme magnitudes,
negative domains, joint omission and scalar agreement.

With R 4.6.2 on macOS arm64, 100,000 weighted rows and five requested
regression metrics gave these results after warmup. Each time is the median
of five batches of five calls.

| Path | Median | R heap bytes recorded |
| --- | ---: | ---: |
| Combined with validation | 4.4 ms | 400,048 |
| Five standalone calls | 14.6 ms | 2,000,240 |
| Combined scoring only | 2.8 ms | 0 |

The largest allocation was the 400,048-byte logical mask. A single double
residual vector would require 800,000 payload bytes. Rprofmem excludes
native stack space and prebuilt inputs. Timings are local observations.
The full cross-platform benchmark matrix remains with MM-25.
