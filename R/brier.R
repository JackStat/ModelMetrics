#' @title Brier Score
#' @description Calculates the Brier score
#'
#' @param actual Observed binary labels, 0 or 1.
#' @param predicted Probabilities of outcome 1, in observation order.
#' @param \dots Additional arguments passed to the S3 methods.
#' @param modelObject A fitted model. Methods are registered for \code{glm}, \code{randomForest}, \code{glmerMod}, \code{gbm} and \code{rpart}.
#'
#' @details For binary outcomes the mean squared probability error counts
#'   the event category once. Brier (1950) included both complementary
#'   categories, doubling this value. See \code{\link{brier1950}}.
#' @return Mean squared error between the probability and the binary outcome.
#' @examples
#' data(brier1950)
#' with(brier1950, brier(rain, probability))  # 0.095
#' with(brier1950, 2 * brier(rain, probability))  # 0.19 in the paper
#'
#' @export

brier <- function(...){
  UseMethod("brier")
}

#' @rdname brier
#' @export
brier.default <- function(actual, predicted, ...){
  brier_(actual, predicted)
}


#' @rdname brier
#' @export
brier.glm <- function(modelObject, ...){

  family <- family(modelObject)[[1]]
  if(any(family %in% c('binomial', 'poisson'))){
    actual <- modelObject$y
    predicted <- modelObject$fitted.values
  } else {
    stop(paste0("family: ", family, " is not currently supported"))
  }

  brier.default(actual, predicted)
}

#' @rdname brier
#' @export
brier.randomForest <- function(modelObject, ...){

  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  brier.default(actual, predicted)
}

#' @rdname brier
#' @export
brier.glmerMod <- function(modelObject, ...){

  actual <- modelObject@resp$y
  predicted <- modelObject@resp$mu

  brier.default(actual, predicted)
}

#' @rdname brier
#' @export
brier.gbm <- function(modelObject, ...){

  actual <- modelObject$data$y
  predicted <- modelObject$fit

  brier.default(actual, predicted)
}

#' @rdname brier
#' @export
brier.rpart <- function(modelObject, ...){

  actual <- modelObject$y
  predicted <- predict(modelObject)

  brier.default(actual, predicted)
}

