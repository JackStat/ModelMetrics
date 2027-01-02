#' @title Log Loss
#'
#' @description Calculates the log loss or entropy loss for a binary outcome
#'
#' @param actual Binary labels or nonnegative integer counts for Poisson loss.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Event probabilities or nonnegative Poisson means.
#' @param distribution the distribution of the loss function needed \code{binomial, poisson}
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject the model object. Currently supported \code{glm, randomForest, glmerMod, gbm}
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' logLoss(testDF$y, Preds)
#' # using s3 method for glm
#' logLoss(glmModel)
#'
#' @export

logLoss <- function(...){
  UseMethod("logLoss")
}

#' @rdname logLoss
#' @export
logLoss.default <- function(actual, predicted, distribution = "binomial", ...,
                            event = NULL, na_rm = FALSE) {
  .check_dots(...)
  if (!identical(distribution, "binomial") && !identical(distribution, "poisson"))
    stop(paste(distribution, "is not defined. Please use binomial or poisson"))
  kind <- if (distribution == "binomial") "probability" else "poisson"
  d <- .scalar_inputs(actual, predicted, kind, event = event, na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  if (kind == "poisson") return(-mean(stats::dpois(d$actual, d$predicted, log = TRUE)))
  eps <- 1e-15
  logLoss_(d$actual, pmax(pmin(d$predicted, 1 - eps), eps))
}

#' @rdname logLoss
#' @export
logLoss.glm <- function(modelObject, ...){

  family <- family(modelObject)[[1]]
  if(any(family %in% c('binomial', 'poisson'))){
    actual <- modelObject$y
    predicted <- modelObject$fitted.values
  } else {
    stop(paste0("family: ", family, " is not currently supported"))
  }

  logLoss.default(actual, predicted, distribution = family)
}

#' @importFrom stats predict
#' @rdname logLoss
#' @export
logLoss.randomForest <- function(modelObject, ...){

  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  logLoss.default(actual, predicted)
}

#' @rdname logLoss
#' @export
logLoss.glmerMod <- function(modelObject, ...){

  actual <- modelObject@resp$y
  predicted <- modelObject@resp$mu

  logLoss.default(actual, predicted)
}

#' @rdname logLoss
#' @export
logLoss.gbm <- function(modelObject, ...){

  actual <- modelObject$data$y
  predicted <- modelObject$fit

  logLoss.default(actual, predicted)
}

#' @rdname logLoss
#' @export
logLoss.rpart <- function(modelObject, ...){

  actual <- modelObject$y
  predicted <- predict(modelObject)

  logLoss.default(actual, predicted)
}
