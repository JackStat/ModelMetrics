#' @title Classification error
#' @description Computes the fraction of observations with an incorrect class decision.
#' Convert probabilities to class decisions before comparing them. In this version,
#' fitted model methods can give incorrect results. Use explicit labels as shown below.
#' The two vectors must have equal lengths and contain no missing labels.
#' Two empty vectors return \code{NA_real_} with a warning.
#'
#' @param actual Numeric class labels.
#' @param predicted Numeric class decisions in the same order and encoding as \code{actual}.
#' @param \dots Additional arguments for S3 methods.
#' @param modelObject A fitted model. Prefer the two-vector call in this version.
#' @return A numeric error rate. Zero means that every decision was correct.
#' @examples
#' data(millerNicely1955)
#' with(millerNicely1955, ce(rep(as.integer(spoken), count),
#'                           rep(as.integer(heard), count)))
#'
#' truth <- c(0, 0, 0, 1, 0, 1, 1, 1)
#' probability <- rep(c(0.25, 0.75), each = 4)
#' decision <- as.integer(probability > 0.5)
#' ce(truth, decision)  # Rows 4 and 5 are wrong.
#'
#' @export

ce <- function(...){
  UseMethod("ce")
}

#' @rdname ce
#' @export
ce.default <- function(actual, predicted, ...){
  ce_(actual, predicted)
}

#' @rdname ce
#' @export
ce.lm <- function(modelObject, ...){

  predicted <- modelObject$fitted.values
  actual <- modelObject$residuals + predicted

  ce.default(actual, predicted)
}


#' @rdname ce
#' @export
ce.glm <- function(modelObject, ...){

  family <- family(modelObject)[[1]]
  if(any(family %in% c('binomial', 'poisson'))){
    actual <- modelObject$y
    predicted <- modelObject$fitted.values
  } else {
    stop(paste0("family: ", family, " is not currently supported"))
  }

  ce.default(actual, predicted)
}

#' @rdname ce
#' @export
ce.randomForest <- function(modelObject, ...){

  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  ce.default(actual, predicted)
}

#' @rdname ce
#' @export
ce.glmerMod <- function(modelObject, ...){

  actual <- modelObject@resp$y
  predicted <- modelObject@resp$mu

  ce.default(actual, predicted)
}

#' @rdname ce
#' @export
ce.gbm <- function(modelObject, ...){

  actual <- modelObject$data$y
  predicted <- modelObject$fit

  ce.default(actual, predicted)
}

#' @rdname ce
#' @export
ce.rpart <- function(modelObject, ...){

  actual <- modelObject$y
  predicted <- predict(modelObject)

  msle.default(actual, predicted)
}
