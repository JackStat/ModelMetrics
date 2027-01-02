#' @title Mean absolute error
#' @description Calculates the mean absolute error
#'
#' @param actual Numeric observations.
#' @param weights Optional finite nonnegative case weights, one per row in vector calls.
#' @details Signed responses and predictions are allowed.
#'   The mean uses the sum of retained weights. Zero total weight gives NA with a warning.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Numeric predictions.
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
