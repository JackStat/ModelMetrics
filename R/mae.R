#' @title Mean absolute error
#' @description The average absolute difference between observations and predictions, in the
#'   units of the outcome.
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
#' @param modelObject A fitted model. See \code{\link{fitted_metrics}} for the
#'   supported models and the predictions that are scored.
#'
#' @section Formula:
#' \deqn{\mathrm{MAE} = \frac{1}{n} \sum_{i=1}^{n} |y_i - \hat y_i|}{MAE = mean(|actual - predicted|)}
#'   \eqn{y_i}{actual} is the observed value and \eqn{\hat y_i}{predicted} the
#'   prediction. The best constant prediction is the median of the outcome. With case
#'   weights, the mean is weighted.
#' @references R. Koenker and G. Bassett Jr. (1978). Regression Quantiles. Econometrica 46, 33-50.
#'   \href{https://doi.org/10.2307/1913643}{10.2307/1913643}.
#'
#'   T. Gneiting (2011). Making and Evaluating Point Forecasts. Journal of the American
#'   Statistical Association 106, 746-762.
#'   \href{https://doi.org/10.1198/jasa.2011.r10138}{10.1198/jasa.2011.r10138}.
#'
#'   T. O. Hodson (2022). Root-mean-square error (RMSE) or mean absolute error (MAE): when to
#'   use them or not. Geoscientific Model Development 15, 5481-5487.
#'   \href{https://doi.org/10.5194/gmd-15-5481-2022}{10.5194/gmd-15-5481-2022}.
#' @seealso \code{\link{rmse}}, \code{\link{mse}}, \code{\link{msle}} and \code{\link{fitted_metrics}}.
#' @examples
#' mae(c(0, 5, 20), c(1, 7, 15))  # (1 + 2 + 5) / 3 = 2.67
#' data(m3First2000)
#' with(m3First2000, {
#'   scale <- (actual + theta) / 2
#'   100 * mae(actual / scale, theta / scale)  # M3 first-horizon symmetric MAPE
#' })
#'
#' @export

mae <- function(...){
  UseMethod("mae")
}

#' @rdname mae
#' @export
mae.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  if (missing(predicted)) .need_predictions("mae", actual)
  .check_dots(...)
  .residual_metrics(actual, predicted, "mae", weights, na_rm)[[1L]]
}

#' @rdname mae
#' @export
mae.glm <- function(modelObject, ...) {
  .fit_score("mae", .linear_rows(modelObject), ...)
}

#' @rdname mae
#' @export
mae.randomForest <- function(modelObject, ...) {
  .fit_score("mae", .forest_rows(modelObject), ...)
}

#' @rdname mae
#' @export
mae.glmerMod <- function(modelObject, ...) {
  .fit_score("mae", .mixed_rows(modelObject), ...)
}

#' @rdname mae
#' @export
mae.gbm <- function(modelObject, ...) {
  .fit_score("mae", .boost_rows(modelObject), ...)
}

#' @rdname mae
#' @export
mae.rpart <- function(modelObject, ...) {
  .fit_score("mae", .tree_rows(modelObject), ...)
}
