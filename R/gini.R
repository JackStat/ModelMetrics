#' @title Binary Gini and Somers' D of Score Given Outcome
#'
#' @description Compare event scores with non-event scores. Both statistics
#'   equal twice the binary ROC area minus one.
#' @inheritParams auc
#' @param actual Binary outcomes in prediction order. Continuous responses
#'   are unsupported.
#' @param predicted Finite scores for the selected event.
#' @details For a randomly selected event and non-event, the result is the
#'   probability that the event wins minus the probability that it loses.
#'   This is Somers' D of the score given the binary outcome. Pairs with
#'   equal outcomes are excluded. Equal scores receive half credit in
#'   \code{\link{auc}} and contribute zero net advantage here.
#'
#'   Each pair has the product of its case weights. Zero-weight rows are
#'   ignored. Scaling all weights by a positive constant leaves the result
#'   unchanged when the weights and total remain representable.
#'   \code{somers_d()} accepts vectors. Supply explicit vectors to use
#'   weights, event selection or score direction with a fitted model.
#' @return A number between -1 and 1. Perfect ordering gives 1, constant
#'   scores give 0 and reversed perfect ordering gives -1. Without positive
#'   mass in both classes the result is \code{NA_real_} with a warning.
#' @examples
#' gini(c(0, 0, 1, 1), rep(.5, 4))  # 0 in any row order
#' somers_d(c(0, 1, 0), c(.1, .5, .9), weights = c(2, 3, 1))  # 1/3
#'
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
gini.default <- function(actual, predicted, ..., event = NULL, na_rm = FALSE,
                         weights = NULL, direction = "higher", sorted = FALSE) {
  if (missing(predicted)) .need_predictions("gini", actual)
  2 * auc.default(actual, predicted, ..., event = event, na_rm = na_rm,
                  weights = weights, direction = direction, sorted = sorted) - 1
}

#' @rdname gini
#' @export
somers_d <- function(actual, predicted, ..., event = NULL, na_rm = FALSE,
                     weights = NULL, direction = "higher", sorted = FALSE) {
  gini.default(actual, predicted, ..., event = event, na_rm = na_rm,
               weights = weights, direction = direction, sorted = sorted)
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
