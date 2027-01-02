# mae quantiles point hodson

## Formula

$$\mathrm{MAE}=\frac{1}{n}\sum_{i=1}^{n}|y_i-\hat y_i|$$

Subtract each prediction $\hat y_i$ from its observation $y_i$ and take the absolute value before averaging. A unit increase in the forecast reduces the absolute loss for observations above it and increases the loss for observations below it. These effects balance at a median.

## Interpretation

MAE estimates the average distance from an outcome in its original units. Zero is perfect and there is no finite upper bound. The forecast that minimizes expected absolute error is a conditional median. The sign disappears, so also examine signed errors if consistent overprediction matters.

> **Measure in units.** Actual demand of 0, 5 and 20 against forecasts of 1, 7 and 15 gives misses of 1, 2 and 5 units. MAE is $8/3=2.67$ units. Reducing any one of those misses by one unit cuts MAE by exactly 1/3.

Compare with [RMSE](rmse.html) when a five-unit miss costs more than five separate one-unit misses. Absolute loss still grows without limit, even though its growth is linear.

## Computation

`mae_()` passes the absolute differences to a compiled Rcpp mean. Each row needs a subtraction and an absolute value. The work grows linearly. The median explains the optimal forecast, but evaluating a supplied forecast requires no median computation or sort.

## History and sources

Absolute deviations have a long history in estimation. Koenker and Bassett’s 1978 quantile regression paper placed least absolute deviations within a broader family of losses. Gneiting explains why the forecast target should determine the evaluation rule.

# mse legendre point hodson

## Formula

$$\mathrm{MSE}=\frac{1}{n}\sum_{i=1}^{n}(y_i-\hat y_i)^2$$

For an outcome $Y$ with finite variance and a fixed forecast $a$, expand the square around the mean. The cross term averages to zero.

$$\mathbb E[(Y-a)^2]=\mathrm{Var}(Y)+(\mathbb E[Y]-a)^2$$

At any given set of predictors, the forecast minimizing expected squared error is therefore the conditional mean.

## Interpretation

Lower is better. Zero requires every prediction to match. Squaring gives large misses more influence and produces squared units. This is a prediction average with divisor $n$. It uses no adjustment for the number of fitted parameters.

> **Find the dominant error.** The starting residuals are −1, −2 and 5. The squared errors are 1, 4 and 25, so MSE is 10 squared units. The largest miss contributes 25 of 30, over four fifths of the total.

Use [RMSE](rmse.html) to express the same ordering in the original units. For a binary 0/1 outcome and event probabilities, this calculation is the single-event [Brier score](brier.html).

## Computation

`mse_()` creates a numeric residual vector in C++, then averages its elementwise product with itself. This requires linear work and a linear temporary vector. No model refit, matrix multiplication or optimization is involved.

## History and sources

In 1805 Legendre published the method of least squares in an appendix to his work on comet orbits. The same squared deviations used to fit observations can evaluate forecasts on fresh cases. Gneiting explains why squared loss is appropriate for a mean forecast.

# rmse legendre point hodson

## Formula

$$\mathrm{RMSE}=\sqrt{\frac{1}{n}\sum_{i=1}^{n}(y_i-\hat y_i)^2}$$

Take the Euclidean length of the residual vector and divide by $\sqrt{n}$. The square root comes after averaging. If $e$ denotes a residual, the squared result also equals the variance of the residuals using divisor $n$ plus their squared mean.

## Interpretation

RMSE is nonnegative, with zero for perfect forecasts. It reports error in the outcome’s units while preserving the model ordering of [MSE](mse.html) on the same observations. It is at least as large as [MAE](mae.html), with equality when all absolute errors are equal.

> **See what the root restores.** Squared misses of 1, 4 and 25 average to 10. The root gives 3.16 units, compared with 2.67 units for MAE. Pull the last forecast toward 20 and watch the gap shrink until that miss is closer to the others.

To pool folds, weight their **squared** RMSEs by fold size, average, then take the root. Simply averaging RMSEs answers a different question. Report the original units and the evaluation period.

## Computation

`rmse_()` calls `mse_()` in C++ and takes one scalar square root per result. The residual vector accounts for the linear extra space. The work is linear in the number of rows, and the root adds a fixed cost. If MSE is already available, take its square root directly.

## History and sources

RMSE carries the least-squares tradition into forecast verification. Hodson reviews the history of the choice between root mean square and absolute error in the physical sciences. A Gaussian error model gives a likelihood rationale for squared loss, although computing RMSE requires no distributional assumption.

# msle box msle

## Formula

$$\mathrm{MSLE}=\frac{1}{n}\sum_{i=1}^{n}\left[\ln\frac{1+y_i}{1+\hat y_i}\right]^2$$

For nonnegative observations and forecasts, add one to each and subtract their natural logs. The shift lets zero enter the calculation. Squared loss on this scale targets the mean of $\ln(1+Y)$, so transforming the optimal forecast back gives $\exp(\mathbb E[\ln(1+Y)])-1$.

## Interpretation

Zero is perfect and smaller is better. Equal ratios of shifted values produce the same loss. A fixed absolute miss matters more near zero. At a fixed positive outcome, an underestimate has a larger penalty than an equally distant overestimate because the log curve is steeper on the lower side.

> **Compare the shifted ratios.** Forecasting 1 when the outcome is 0 costs $(\ln 2)^2=0.480$. Forecasting 15 when the outcome is 20 costs only $(\ln(21/16))^2=0.074$. With the middle row included the average is 0.212.

Check the unit of measurement before comparing results. Changing dollars to cents changes what the added one means. Use nonnegative, finite data. The R routine does not enforce that convention. See [RMSLE](rmsle.html) for the root scale.

## Computation

`msle_()` computes two natural logs per row, stores their differences, squares them into another vector and takes the mean. Runtime and working storage grow linearly. The logarithms make each row more expensive than ordinary MSE. This version computes `log(1 + x)` directly, which can lose precision for very small values.

## History and sources

Box and Cox’s 1964 work put the logarithm within a family of transformations. It provides context for changing the scale of an analysis. The specific plus-one convention here is a modern forecasting convention documented in the linked metric definition.

# rmsle box hodson rmsle

## Formula

$$\mathrm{RMSLE}=\sqrt{\frac{1}{n}\sum_{i=1}^{n}\left[\ln\frac{1+y_i}{1+\hat y_i}\right]^2}$$

Apply [RMSE](rmse.html) to the natural logs of one plus each outcome and forecast. The square root returns the result to log units. Since it is monotone, RMSLE and [MSLE](msle.html) give identical rankings on the same rows.

## Interpretation

Smaller is better, with zero for exact forecasts. If every shifted forecast differs from its shifted outcome by a factor of two in either direction, RMSLE is $\ln 2$. In general, exponentiating RMSLE gives a factor on that shifted scale. It cannot be read as an average percentage error or a prediction interval.

> **Read the scale.** The starting mean squared log error is 0.2124. Its square root is 0.461. A constant multiplicative discrepancy of $e^{0.461}\approx1.59$ on the shifted values would give the same score, even though the three individual ratios differ.

Use finite nonnegative observations and forecasts in consistent units. If error costs are measured in units of stock, inspect MAE as well. Near zero the added one can dominate the comparison.

## Computation

`rmsle_()` reuses the C++ mean squared log error routine, then takes one square root. The two log evaluations per row and intermediate vectors dominate the linear work and memory. When MSLE is already in a report, its square root gives RMSLE without rescanning the data.

## History and sources

This measure combines two established ideas, evaluating errors on a transformed scale and taking the root of a mean square. Box and Cox provide the transformation background and Hodson discusses root mean square error. The software reference documents the modern RMSLE convention.
