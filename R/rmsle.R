#' @title Root Mean Squared Log Error
#' @description The square root of \code{\link{msle}}.
#'
#' @param actual Observed values, zero or above.
#' @param weights Optional case weights, one per row. They must be finite and not negative.
#' @details A negative outcome or prediction causes an error. The logs are
#'   calculated in a way that stays accurate for very small values.
#' @return A number of at least 0, or NA with a warning if there are no rows or the
#'   weights add up to zero.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param predicted Predicted values, zero or above, in the same order as \code{actual}.
#' @param \dots Passed to the method for vectors or for a fitted model. Name any
#'   options after the first two arguments.
#' @param modelObject A fitted model. See \code{\link{fitted_metrics}} for the
#'   supported models and the predictions that are scored.
#'
#' @section Formula:
#' \deqn{\mathrm{RMSLE} = \sqrt{\frac{1}{n} \sum_{i=1}^{n} \left[ \ln(1 + y_i) - \ln(1 + \hat y_i) \right]^2}}{RMSLE = sqrt(mean((log(1 + actual) - log(1 + predicted))^2))}
#'   \eqn{y_i}{actual} is the observed value and \eqn{\hat y_i}{predicted} the
#'   prediction. The result depends on the units, because one is added to every
#'   value. With case weights, the mean is weighted.
#' @references T. O. Hodson (2022). Root-mean-square error (RMSE) or mean absolute error (MAE): when to use
#'   them or not. Geoscientific Model Development 15, 5481-5487.
#'   \href{https://doi.org/10.5194/gmd-15-5481-2022}{10.5194/gmd-15-5481-2022}.
#'
#'   Scikit-learn developers. Root mean squared logarithmic error. API reference and worked
#'   examples.
#'   \href{https://scikit-learn.org/stable/modules/generated/sklearn.metrics.root_mean_squared_log_error.html}{scikit-learn.org}.
#' @seealso \code{\link{msle}}, \code{\link{rmse}} and \code{\link{fitted_metrics}}.
#' @examples
#' rmsle(c(0, 5, 20), c(1, 7, 15))  # 0.461
#' rmsle(0, 1)  # log(2) = 0.693
#' @export

rmsle <- function(...){
  UseMethod("rmsle")
}

#' @rdname rmsle
#' @export
rmsle.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  .check_dots(...)
  .residual_metrics(actual, predicted, "rmsle", weights, na_rm)[[1L]]
}

#' @rdname rmsle
#' @export
rmsle.lm <- function(modelObject, ...) {
  .fit_score("rmsle", .linear_rows(modelObject), ...)
}

#' @rdname rmsle
#' @export
rmsle.glm <- function(modelObject, ...) {
  .fit_score("rmsle", .linear_rows(modelObject), ...)
}

#' @rdname rmsle
#' @export
rmsle.randomForest <- function(modelObject, ...) {
  .fit_score("rmsle", .forest_rows(modelObject), ...)
}

#' @rdname rmsle
#' @export
rmsle.glmerMod <- function(modelObject, ...) {
  .fit_score("rmsle", .mixed_rows(modelObject), ...)
}

#' @rdname rmsle
#' @export
rmsle.gbm <- function(modelObject, ...) {
  .fit_score("rmsle", .boost_rows(modelObject), ...)
}

#' @rdname rmsle
#' @export
rmsle.rpart <- function(modelObject, ...) {
  .fit_score("rmsle", .tree_rows(modelObject), ...)
}
