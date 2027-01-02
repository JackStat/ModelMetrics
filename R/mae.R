#' @title Mean absolute error
#' @description Calculates the mean absolute error
#'
#' @param actual A vector of the labels
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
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
mae.default <- function(actual, predicted, ..., na_rm = FALSE) {
  if (missing(predicted)) .need_predictions("mae", actual)
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "regression", na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  mae_(d$actual, d$predicted)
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
