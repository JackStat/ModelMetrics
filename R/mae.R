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
#' @examples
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
