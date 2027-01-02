#' @title Mean Squared Log Error
#' @description Calculates the mean square log error
#'
#' @param actual Numeric observations.
#' @param weights Optional finite nonnegative case weights, one per row in vector calls.
#' @details Both inputs must be nonnegative. Log differences use \code{log1p}.
#'   The mean uses the sum of retained weights. Zero total weight gives NA with a warning.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Numeric predictions.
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
msle.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  .check_dots(...)
  .residual_metrics(actual, predicted, "msle", weights, na_rm)[[1L]]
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
