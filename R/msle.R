#' @title Mean Squared Log Error
#' @description Calculates the mean square log error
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

msle <- function(...){
  UseMethod("msle")
}

#' @rdname msle
#' @export
msle.default <- function(actual, predicted, ..., na_rm = FALSE) {
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "nonnegative", na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  msle_(d$actual, d$predicted)
}

#' @rdname msle
#' @export
msle.lm <- function(modelObject, ...) {
  .fit_score("msle", .linear_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.glm <- function(modelObject, ...) {
  .fit_score("msle", .linear_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.randomForest <- function(modelObject, ...) {
  .fit_score("msle", .forest_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.glmerMod <- function(modelObject, ...) {
  .fit_score("msle", .mixed_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.gbm <- function(modelObject, ...) {
  .fit_score("msle", .boost_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.rpart <- function(modelObject, ...) {
  .fit_score("msle", .tree_rows(modelObject), ...)
}
