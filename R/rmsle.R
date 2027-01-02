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
