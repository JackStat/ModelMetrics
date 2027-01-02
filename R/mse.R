#' @title Mean Squared Error
#' @description The average squared difference between observations and predictions.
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
#' @param modelObject A model fitted with \code{lm()} or \code{glm()}. See
#'   \code{\link{fitted_metrics}} for the supported families.
#'
#' @seealso \code{\link{boxCox1964}} for an example that matches a published result.
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' mse(testDF$y, Preds)
#'
#' @export

mse <- function(...){
  UseMethod("mse")
}

#' @rdname mse
#' @export
mse.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  if (missing(predicted)) .need_predictions("mse", actual)
  .check_dots(...)
  .residual_metrics(actual, predicted, "mse", weights, na_rm)[[1L]]
}

#' @rdname mse
#' @export
mse.lm <- function(modelObject, ...) {
  .fit_score("mse", .linear_rows(modelObject), ...)
}

#' @rdname mse
#' @export
mse.glm <- function(modelObject, ...) {
  .fit_score("mse", .linear_rows(modelObject), ...)
}

#' @title Root Mean Squared Error
#' @description The square root of \code{\link{mse}}, in the units of the outcome.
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
#' @param modelObject A model fitted with \code{lm()} or \code{glm()}. See
#'   \code{\link{fitted_metrics}} for the supported families.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' rmse(testDF$y, Preds)
#'
#' @export

rmse <- function(...){
  UseMethod("rmse")
}

#' @rdname rmse
#' @export
rmse.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  if (missing(predicted)) .need_predictions("rmse", actual)
  .check_dots(...)
  .residual_metrics(actual, predicted, "rmse", weights, na_rm)[[1L]]
}

#' @rdname rmse
#' @export
rmse.lm <- function(modelObject, ...) {
  .fit_score("rmse", .linear_rows(modelObject), ...)
}

#' @rdname rmse
#' @export
rmse.glm <- function(modelObject, ...) {
  .fit_score("rmse", .linear_rows(modelObject), ...)
}
