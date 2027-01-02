#' @title Mean Square Error
#' @description Calculates the mean square error
#'
#' @param actual A vector of the labels
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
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
mse.default <- function(actual, predicted, ..., na_rm = FALSE) {
  if (missing(predicted)) .need_predictions("mse", actual)
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "regression", na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  mse_(d$actual, d$predicted)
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
#' @param actual A vector of the labels
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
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
rmse.default <- function(actual, predicted, ..., na_rm = FALSE) {
  if (missing(predicted)) .need_predictions("rmse", actual)
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "regression", na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  rmse_(d$actual, d$predicted)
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
