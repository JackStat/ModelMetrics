#' @title Area Under the Curve
#'
#' @description Measures how often an event outranks a non-event.
#'
#' @param actual Observed binary labels. Use 1 for the event and 0 for the non-event.
#' @param predicted Scores in observation order. Higher scores favor the event.
#' @param \dots Additional arguments passed to the S3 methods.
#' @param modelObject A fitted model. Methods are registered for \code{glm}, \code{randomForest}, \code{glmerMod}, \code{gbm} and \code{rpart}.
#'
#' @details The empirical AUC counts a tie as half a win. See
#'   \code{\link{hanleyMcNeil1982}} for grouped CT ratings and
#'   \code{\link{robin2011}} for two published score distributions.
#' @return The fraction of event and non-event pairs ranked correctly, including half credit for ties.
#' @examples
#' data(hanleyMcNeil1982)
#' with(hanleyMcNeil1982, auc(abnormal, rating))  # 0.8931711
#' data(fawcett2006)
#' with(fawcett2006, auc(actual, score))          # 0.68
#'
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' auc(testDF$y, Preds)
#' # using s3 method for glm
#' auc(glmModel)
#'
#'
#' @export

auc <- function(...){
  UseMethod("auc")
}

#' @importFrom data.table frankv
#' @rdname auc
#' @export
auc.default <- function(actual, predicted, ...){

  binaryChecks(actual, 'auc')

  if (inherits(actual, 'factor')) {
    actual <- as.integer(actual) - 1L
  } else if (inherits(actual, 'character')) {
    actual <- as.integer(as.factor(actual)) - 1L
  }

  if(length(actual > 10000)){
    # frankv can remove names by reference, including from a glm's fitted values.
    ranks = frankv(unname(predicted))
    AUC <- auc3_(actual, predicted, ranks)
  } else {
    AUC <- auc_(actual, predicted)
  }
  return(AUC)
}

#' @rdname auc
#' @export
auc.glm <- function(modelObject, ...){

  family <- family(modelObject)[[1]]
  if(any(family %in% c('binomial', 'poisson'))){
    actual <- modelObject$y
    predicted <- modelObject$fitted.values
  } else {
    stop(paste0("family: ", family, " is not currently supported"))
  }

  auc.default(actual, predicted)
}

#' @rdname auc
#' @export
auc.randomForest <- function(modelObject, ...){

  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  auc.default(actual, predicted)
}

#' @rdname auc
#' @export
auc.glmerMod <- function(modelObject, ...){

  actual <- modelObject@resp$y
  predicted <- modelObject@resp$mu

  auc.default(actual, predicted)
}

#' @rdname auc
#' @export
auc.gbm <- function(modelObject, ...){

  actual <- modelObject$data$y
  predicted <- modelObject$fit

  auc.default(actual, predicted)
}

#' @rdname auc
#' @export
auc.rpart <- function(modelObject, ...){

  actual <- modelObject$y
  predicted <- predict(modelObject)

  auc.default(actual, predicted)
}

