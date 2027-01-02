#' @title Area Under the Curve
#'
#' @description Measures how often an event outranks a non-event.
#'
#' @param actual Observed binary labels in prediction order.
#' @param predicted Scores for the selected event.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param direction Use "higher" for larger event scores or "lower" for smaller ones.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param \dots Arguments for method dispatch. Supply vector options by name.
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
auc.default <- function(actual, predicted, ..., event = NULL, weights = NULL,
                        na_rm = FALSE, direction = "higher") {
  .check_dots(...)
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  if (is.matrix(predicted))
    stop("auc only works for binary outcomes at this time. Supply a score vector or use mauc().")
  d <- .scalar_inputs(actual, predicted, "score", event = event,
                      weights = weights, na_rm = na_rm)
  if (.undefined_input(d, ranking = TRUE)) return(NA_real_)
  x <- if (direction == "lower") -d$predicted else d$predicted
  if (!is.null(weights)) {
    # Normalize each class separately to avoid overflowing pair products.
    o <- order(x)
    ordered <- x[o]
    block <- cumsum(c(TRUE, ordered[-1L] != ordered[-length(ordered)]))
    positive <- d$actual[o] == 1
    w <- d$weights[o]
    mass <- rowsum(cbind(w * positive / d$positive, w * (!positive) / d$negative),
                   block, reorder = FALSE)
    return(sum(mass[, 1L] * (cumsum(mass[, 2L]) - mass[, 2L] / 2)))
  }
  # frankv may strip names by reference, including from fitted objects.
  auc3_(d$actual, x, frankv(unname(x)))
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

