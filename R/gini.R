#' @title GINI Coefficient
#'
#' @description Calculates the GINI coefficient for a binary classifcation model
#'
#' @param actual A vector of the labels. Can be \code{numeric, character, or factor}
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject the model object. Currently supported \code{glm, randomForest, glmerMod, gbm}
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' gini(testDF$y, Preds)
#' # using s3 method for glm
#' gini(glmModel)
#'
#' @export

gini <- function(...){
  UseMethod("gini")
}

#' @rdname gini
#' @importFrom data.table fsort
#' @export
gini.default <- function(actual, predicted, ..., event = NULL, na_rm = FALSE) {
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "score", event = event, na_rm = na_rm)
  if (.undefined_input(d, ranking = TRUE)) return(NA_real_)
  gini_(d$actual[order(-d$predicted)]) / gini_(d$actual[order(-d$actual)])
}

#' @rdname gini
#' @export
gini.glm <- function(modelObject, ...){

  family <- family(modelObject)[[1]]
  if(any(family %in% c('binomial', 'poisson'))){
    actual <- modelObject$y
    predicted <- modelObject$fitted.values
  } else {
    stop(paste0("family: ", family, " is not currently supported"))
  }

  gini.default(actual, predicted)
}

#' @importFrom stats predict
#' @rdname gini
#' @export
gini.randomForest <- function(modelObject, ...){

  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  gini.default(actual, predicted)
}

#' @rdname gini
#' @export
gini.glmerMod <- function(modelObject, ...){

  actual <- modelObject@resp$y
  predicted <- modelObject@resp$mu

  gini.default(actual, predicted)
}

#' @rdname gini
#' @export
gini.gbm <- function(modelObject, ...){

  actual <- modelObject$data$y
  predicted <- modelObject$fit

  gini.default(actual, predicted)
}

#' @rdname gini
#' @export
gini.rpart <- function(modelObject, ...){

  actual <- modelObject$y
  predicted <- predict(modelObject)

  gini.default(actual, predicted)
}
