# mae quantiles point hodson

## Formula

$$\mathrm{MAE}=\frac{1}{n}\sum_{i=1}^{n}|y_i-\hat y_i|$$

Each row contributes the absolute difference between the observation $y_i$ and the prediction $\hat y_i$, and MAE is the average of those differences. Raising a forecast slightly helps the observations above it and hurts the ones below it. The two effects cancel at the median, which is why the median is the best constant forecast under this loss.

## Interpretation

MAE is in the same units as the outcome. Zero means every forecast was exact, and there is no upper limit. The forecast that minimizes expected absolute error is a conditional median. Because the sign of each error is dropped, MAE cannot tell you whether a model runs consistently high or low, so check the signed errors for that.

> **Example.** Actual demand is 0, 5 and 20 and the forecasts are 1, 7 and 15. The misses are 1, 2 and 5 units, so MAE is $8/3=2.67$ units. Improving any one forecast by a unit lowers MAE by 1/3.

Use [RMSE](rmse.html) instead if one five-unit miss is worse for you than five one-unit misses.

## Computation

MAE, MSE, RMSE, MSLE and RMSLE share one C++ loop. It goes through the data once, a small block of rows at a time, and adds up the weighted errors with compensated summation. Blocks with very large or very small values are added in power-of-two units, so that nothing overflows or vanishes along the way. Nothing is sorted, and no median is computed.

## History and sources

Koenker and Bassett’s 1978 paper on quantile regression treats least absolute deviations as the median case of a wider family of losses. Gneiting explains why the quantity you want to forecast should decide which loss you use, and Hodson compares MAE with RMSE.

# mse legendre point hodson

## Formula

$$\mathrm{MSE}=\frac{1}{n}\sum_{i=1}^{n}(y_i-\hat y_i)^2$$

For an outcome $Y$ with finite variance and a fixed forecast $a$, the expected squared error splits into two parts.

$$\mathbb E[(Y-a)^2]=\mathrm{Var}(Y)+(\mathbb E[Y]-a)^2$$

The first part doesn’t depend on the forecast. The second is smallest when $a$ equals the mean, so squared error rewards forecasts of the conditional mean.

## Interpretation

Lower is better, and zero means every prediction was exact. Squaring makes large misses count for more and puts the result in squared units. The divisor is $n$. This is an average over predictions, so it makes no adjustment for the number of parameters in the model.

> **Example.** The starting residuals are −1, −2 and 5. Their squares are 1, 4 and 25, which average to 10. The largest miss supplies 25 of the 30 squared units.

[RMSE](rmse.html) ranks models the same way and is easier to read because it is in the original units. For 0/1 outcomes and event probabilities, MSE is the same number as the [Brier score](brier.html).

## Computation

MSE uses the same C++ loop as [MAE](mae.html). Each error is squared and weighted as it is read, so there is no temporary vector of residuals.

## History and sources

Legendre published the method of least squares in 1805, in an appendix to his book on comet orbits. The same squared error can also be used to judge forecasts on new data. Gneiting covers why it suits forecasts of a mean.

# rmse legendre point hodson

## Formula

$$\mathrm{RMSE}=\sqrt{\frac{1}{n}\sum_{i=1}^{n}(y_i-\hat y_i)^2}$$

RMSE is the square root of [MSE](mse.html). The root is taken after averaging. Squaring RMSE gives the variance of the residuals (with divisor $n$) plus the square of their mean, so it reflects both scatter and bias.

## Interpretation

RMSE is in the outcome’s units, with zero for perfect forecasts. It ranks models in the same order as MSE on the same rows. It is never smaller than [MAE](mae.html), and the two are equal only when every absolute error is the same size.

> **Example.** Squared misses of 1, 4 and 25 average to 10, and the root is 3.16 units. MAE for the same forecasts is 2.67. Move the last forecast toward 20 and the gap narrows as that miss gets closer in size to the others.

To combine RMSE across folds, square each value, average them weighted by fold size, and then take the root. Averaging the RMSEs themselves gives a different number.

## Computation

RMSE uses the same pass over the data as [MAE](mae.html) and MSE. The root is taken before the mean is converted back to an ordinary double, so `rmse()` can return a finite value even when `mse()` overflows.

## History and sources

RMSE comes out of the least-squares tradition. Hodson’s 2022 review argues that neither RMSE nor MAE is better in general. RMSE is the natural choice when errors are roughly normal, and MAE when they follow a Laplace distribution. You don’t need to assume either distribution to calculate them.

# msle box msle

## Formula

$$\mathrm{MSLE}=\frac{1}{n}\sum_{i=1}^{n}\left[\ln\frac{1+y_i}{1+\hat y_i}\right]^2$$

MSLE is mean squared error on the scale of $\ln(1+y)$. Adding one lets the formula handle zeros. The best forecast under this loss is the mean of $\ln(1+Y)$ converted back to the original scale, $\exp(\mathbb E[\ln(1+Y)])-1$. That is never higher than the ordinary mean.

## Interpretation

Zero is perfect and smaller is better. What matters is the ratio of the shifted values, so the same absolute miss costs more near zero than it does at high volumes. For a given outcome, forecasting too low is penalized more than forecasting too high by the same amount.

> **Example.** Forecasting 1 when the outcome is 0 costs $(\ln 2)^2=0.480$. Forecasting 15 when the outcome is 20 costs $(\ln(21/16))^2=0.074$. With the middle row included, the average is 0.212.

The result depends on your units. Switching from dollars to cents changes how much the added one matters. Outcomes and predictions must be zero or greater, and `msle()` raises an error if it finds a negative value. [RMSLE](rmsle.html) is the square root.

## Computation

MSLE goes through the same C++ loop as [MAE](mae.html). For each row it takes one logarithm, `log1p(|y - p| / (1 + min(y, p)))`, which equals the size of the log ratio above and stays accurate when the two values are tiny or nearly equal. The logarithm makes each row slower than ordinary squared error.

## History and sources

Box and Cox’s 1964 paper treats the logarithm as one member of a family of power transformations, which is useful background on changing the scale of an analysis. The add-one version used here is a software convention, documented in the scikit-learn guide linked below.

# rmsle box hodson rmsle

## Formula

$$\mathrm{RMSLE}=\sqrt{\frac{1}{n}\sum_{i=1}^{n}\left[\ln\frac{1+y_i}{1+\hat y_i}\right]^2}$$

RMSLE is the square root of [MSLE](msle.html), or equivalently the [RMSE](rmse.html) of $\ln(1+y)$. Taking the root doesn’t change the order of models scored on the same rows.

## Interpretation

Smaller is better, with zero for exact forecasts. If every shifted forecast is off by a factor of two, in either direction, RMSLE is $\ln 2$. More generally, $e^{\mathrm{RMSLE}}$ is a typical ratio between the shifted values. It isn’t an average percentage error or a prediction interval.

> **Example.** The starting mean squared log error is 0.2124, and its square root is 0.461. If all three forecasts missed by the same ratio, that ratio would be $e^{0.461}\approx1.59$ on the shifted values.

Outcomes and forecasts must be nonnegative and in the same units. If your costs are in units of stock, look at MAE as well, because the added one has a large effect near zero.

## Computation

RMSLE comes from the same pass as MSLE, followed by one square root. If you already have MSLE, take its square root instead of scoring the data again.

## History and sources

Box and Cox provide background on transformed scales, and Hodson discusses root mean squared error. The scikit-learn reference documents the add-one definition used here.
