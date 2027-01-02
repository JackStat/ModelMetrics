#' @title Mean absolute error
#' @description Calculates the mean absolute error
#'
#' @param actual A vector of the labels
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject the model object. Currently supported \code{glm, randomForest, glmerMod, gbm}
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
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "regression", na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  mae_(d$actual, d$predicted)
}


#' @rdname mae
#' @export
mae.glm <- function(modelObject, ...){

  family <- family(modelObject)[[1]]
  if(any(family %in% c('binomial', 'poisson'))){
    actual <- modelObject$y
    predicted <- modelObject$fitted.values
  } else {
    stop(paste0("family: ", family, " is not currently supported"))
  }

  mae.default(actual, predicted)
}

#' @rdname mae
#' @export
mae.randomForest <- function(modelObject, ...){

  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  mae.default(actual, predicted)
}

#' @rdname mae
#' @export
mae.glmerMod <- function(modelObject, ...){

  actual <- modelObject@resp$y
  predicted <- modelObject@resp$mu

  mae.default(actual, predicted)
}

#' @rdname mae
#' @export
mae.gbm <- function(modelObject, ...){

  actual <- modelObject$data$y
  predicted <- modelObject$fit

  mae.default(actual, predicted)
}

#' @rdname mae
#' @export
mae.rpart <- function(modelObject, ...){

  actual <- modelObject$y
  predicted <- predict(modelObject)

  mae.default(actual, predicted)
}

