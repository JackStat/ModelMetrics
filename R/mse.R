#' @title Mean Square Error
#' @description Calculates the mean square error
#'
#' @param actual Numeric observations.
#' @param weights Optional finite nonnegative case weights, one per row in vector calls.
#' @details Signed responses and predictions are allowed.
#'   The mean uses the sum of retained weights. Zero total weight gives NA with a warning.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Numeric predictions.
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fitted linear model or GLM.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#'
#' @seealso \code{\link{boxCox1964}} for a published residual sum of squares.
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

#' @title Root-Mean Square Error
#' @description Calculates the root mean square error
#'
#' @param actual Numeric observations.
#' @param weights Optional finite nonnegative case weights, one per row in vector calls.
#' @details Signed responses and predictions are allowed.
#'   The mean uses the sum of retained weights. Zero total weight gives NA with a warning.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Numeric predictions.
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fitted linear model or GLM.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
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
