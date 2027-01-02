#' @title Root Mean Squared Log Error
#' @description Calculates the root mean squared log error
#'
#' @param actual A vector of the labels
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#'
#' @export

rmsle <- function(...){
  UseMethod("rmsle")
}

#' @rdname rmsle
#' @export
rmsle.default <- function(actual, predicted, ..., na_rm = FALSE) {
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "nonnegative", na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  rmsle_(d$actual, d$predicted)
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
