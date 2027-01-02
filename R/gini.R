#' @title GINI Coefficient
#'
#' @description Calculates the GINI coefficient for a binary classification model
#'
#' @param actual A vector of the labels. Can be \code{numeric, character, or factor}
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted A vector of predicted values
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#'
#' @details Scores are sorted in descending order. Equal scores retain
#'   their input order, so reordering tied observations can change the
#'   result. For tie-neutral binary Gini use \code{2 * auc(actual, predicted) - 1}.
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
#' @export
gini.default <- function(actual, predicted, ..., event = NULL, na_rm = FALSE) {
  if (missing(predicted)) .need_predictions("gini", actual)
  .check_dots(...)
  d <- .scalar_inputs(actual, predicted, "score", event = event, na_rm = na_rm)
  if (.undefined_input(d, ranking = TRUE)) return(NA_real_)
  gini_(d$actual[order(-d$predicted)])
}

#' @rdname gini
#' @export
gini.glm <- function(modelObject, ...) {
  .fit_score("gini", .linear_rows(modelObject), ...)
}

#' @importFrom stats predict
#' @rdname gini
#' @export
gini.randomForest <- function(modelObject, ...) {
  .fit_score("gini", .forest_rows(modelObject), ...)
}

#' @rdname gini
#' @export
gini.glmerMod <- function(modelObject, ...) {
  .fit_score("gini", .mixed_rows(modelObject), ...)
}

#' @rdname gini
#' @export
gini.gbm <- function(modelObject, ...) {
  .fit_score("gini", .boost_rows(modelObject), ...)
}

#' @rdname gini
#' @export
gini.rpart <- function(modelObject, ...) {
  .fit_score("gini", .tree_rows(modelObject), ...)
}
