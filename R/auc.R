#' @title Area Under the Curve
#'
#' @description Calculates the area under the curve for a binary classification model
#'
#' @param actual A vector of the labels. Can be \code{numeric, character, or factor}
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param direction Use "higher" for larger event scores or "lower" for smaller ones.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#'
#' @examples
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
  if (missing(predicted)) .need_predictions("auc", actual)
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
auc.glm <- function(modelObject, ...) {
  .fit_score("auc", .linear_rows(modelObject), ...)
}

#' @rdname auc
#' @export
auc.randomForest <- function(modelObject, ...) {
  .fit_score("auc", .forest_rows(modelObject), ...)
}

#' @rdname auc
#' @export
auc.glmerMod <- function(modelObject, ...) {
  .fit_score("auc", .mixed_rows(modelObject), ...)
}

#' @rdname auc
#' @export
auc.gbm <- function(modelObject, ...) {
  .fit_score("auc", .boost_rows(modelObject), ...)
}

#' @rdname auc
#' @export
auc.rpart <- function(modelObject, ...) {
  .fit_score("auc", .tree_rows(modelObject), ...)
}
