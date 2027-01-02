#' @title Mean Squared Log Error
#' @description The average squared difference between \code{log(1 + actual)} and
#'   \code{log(1 + predicted)}.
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
