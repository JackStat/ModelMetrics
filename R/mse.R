#' @title Mean Squared Error
#' @description The average squared difference between observations and predictions.
#'
#' @param actual Observed values.
#' @param weights Optional case weights, one per row. They must be finite and not negative.
#' @return A number of at least 0, or NA with a warning if there are no rows or the
#'   weights add up to zero.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param predicted Predicted values, in the same order as \code{actual}.
#' @param \dots Passed to the method for vectors or for a fitted model. Name any
#'   options after the first two arguments.
#' @param modelObject A model fitted with \code{lm()} or \code{glm()}. See
#'   \code{\link{fitted_metrics}} for the supported families.
#'
#' @section Formula:
#' \deqn{\mathrm{MSE} = \frac{1}{n} \sum_{i=1}^{n} (y_i - \hat y_i)^2}{MSE = mean((actual - predicted)^2)}
#'   \eqn{y_i}{actual} is the observed value and \eqn{\hat y_i}{predicted} the
#'   prediction. The best constant prediction is the mean of the outcome. The sum is
#'   divided by the number of rows, not by the residual degrees of freedom. With case
#'   weights, the mean is weighted.
#' @references T. Gneiting (2011). Making and Evaluating Point Forecasts. Journal of the American
#'   Statistical Association 106, 746-762.
#'   \href{https://doi.org/10.1198/jasa.2011.r10138}{10.1198/jasa.2011.r10138}.
#'
#'   T. O. Hodson (2022). Root-mean-square error (RMSE) or mean absolute error (MAE): when to
#'   use them or not. Geoscientific Model Development 15, 5481-5487.
#'   \href{https://doi.org/10.5194/gmd-15-5481-2022}{10.5194/gmd-15-5481-2022}.
#' @seealso \code{\link{rmse}}, \code{\link{mae}}, \code{\link{brier}} and \code{\link{fitted_metrics}}.
#' @examples
#' mse(c(0, 5, 20), c(1, 7, 15))  # (1 + 4 + 25) / 3 = 10
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' mse(testDF$y, Preds)
#'
#' @export

mse <- function(...){
  UseMethod("mse")
}

#' @rdname mse
#' @export
mse.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  if (missing(predicted)) .need_predictions("mse", actual)
  .check_dots(...)
  .residual_metrics(actual, predicted, "mse", weights, na_rm)[[1L]]
}

#' @rdname mse
#' @export
mse.lm <- function(modelObject, ...) {
  .fit_score("mse", .linear_rows(modelObject), ...)
}

#' @rdname mse
#' @export
mse.glm <- function(modelObject, ...) {
  .fit_score("mse", .linear_rows(modelObject), ...)
}

#' @title Root Mean Squared Error
#' @description The square root of \code{\link{mse}}, in the units of the outcome.
#'
#' @param actual Observed values.
#' @param weights Optional case weights, one per row. They must be finite and not negative.
#' @return A number of at least 0, or NA with a warning if there are no rows or the
#'   weights add up to zero.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param predicted Predicted values, in the same order as \code{actual}.
#' @param \dots Passed to the method for vectors or for a fitted model. Name any
#'   options after the first two arguments.
#' @param modelObject A model fitted with \code{lm()} or \code{glm()}. See
#'   \code{\link{fitted_metrics}} for the supported families.
#'
#' @section Formula:
#' \deqn{\mathrm{RMSE} = \sqrt{\frac{1}{n} \sum_{i=1}^{n} (y_i - \hat y_i)^2}}{RMSE = sqrt(mean((actual - predicted)^2))}
#'   \eqn{y_i}{actual} is the observed value and \eqn{\hat y_i}{predicted} the
#'   prediction. To combine values from several samples, average their squares,
#'   weighted by size, and then take the root. With case weights, the mean is
#'   weighted.
#' @references T. O. Hodson (2022). Root-mean-square error (RMSE) or mean absolute error (MAE): when to use
#'   them or not. Geoscientific Model Development 15, 5481-5487.
#'   \href{https://doi.org/10.5194/gmd-15-5481-2022}{10.5194/gmd-15-5481-2022}.
#'
#'   T. Gneiting (2011). Making and Evaluating Point Forecasts. Journal of the American
#'   Statistical Association 106, 746-762.
#'   \href{https://doi.org/10.1198/jasa.2011.r10138}{10.1198/jasa.2011.r10138}.
#' @seealso \code{\link{mse}}, \code{\link{mae}}, \code{\link{rmsle}} and \code{\link{fitted_metrics}}.
#' @examples
#' rmse(c(0, 5, 20), c(1, 7, 15))  # sqrt(10) = 3.16
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' rmse(testDF$y, Preds)
#'
#' @export

rmse <- function(...){
  UseMethod("rmse")
}

#' @rdname rmse
#' @export
rmse.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  if (missing(predicted)) .need_predictions("rmse", actual)
  .check_dots(...)
  .residual_metrics(actual, predicted, "rmse", weights, na_rm)[[1L]]
}

#' @rdname rmse
#' @export
rmse.lm <- function(modelObject, ...) {
  .fit_score("rmse", .linear_rows(modelObject), ...)
}

#' @rdname rmse
#' @export
rmse.glm <- function(modelObject, ...) {
  .fit_score("rmse", .linear_rows(modelObject), ...)
}
