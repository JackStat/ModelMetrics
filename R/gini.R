#' @title Binary Gini and Somers' D
#'
#' @description How well scores separate events from non-events, on a scale from -1
#'   to 1. For binary outcomes the two functions return the same number, which is
#'   twice the \code{\link{auc}} minus one.
#' @inheritParams auc
#' @param actual Observed binary outcomes, in the same order as \code{predicted}.
#'   Continuous outcomes aren't supported.
#' @param predicted Scores for the event.
#' @details Pick an event and a non-event at random. The result is the chance that
#'   the event has the higher score minus the chance that it has the lower one. Ties
#'   count as zero, whatever the order of the rows. In terms of Somers' D, this is
#'   the D of the score given the outcome.
#'
#'   With case weights, each pair counts as the product of its two weights. Rows with
#'   zero weight are ignored, and multiplying all the weights by a constant doesn't
#'   change the result.
#'
#'   \code{somers_d()} only takes vectors. To use weights, a different event or
#'   \code{direction} with a fitted model, get its predictions and pass vectors.
#' @return A number from -1 to 1. A perfect ranking gives 1, constant scores give 0
#'   and a completely reversed ranking gives -1. If either class is missing or has
#'   zero total weight, the result is \code{NA_real_} with a warning.
#' @section Formula:
#' \deqn{G = 2\,\mathrm{AUC} - 1 = \frac{W - L}{W + L + T}}{G = 2 AUC - 1 = (W - L) / (W + L + T)}
#'   Over all pairs of an event and a non-event, \eqn{W} counts those in which the event
#'   has the higher score, \eqn{L} those in which it has the lower score, and \eqn{T}
#'   the ties.
#' @references C. Gini (1921). Measurement of Inequality of Incomes. The Economic Journal 31, 124-126.
#'   \href{https://doi.org/10.2307/2223319}{10.2307/2223319}.
#'
#'   D. Tasche (2009). Estimating discriminatory power and PD curves when the number of
#'   defaults is small. Section 3, accuracy ratios and ties.
#'   \href{https://arxiv.org/abs/0905.3928}{arxiv.org}.
#' @seealso \code{\link{auc}} and \code{\link{ranking_curves}}.
#' @examples
#' gini(c(0, 0, 1, 1), c(.1, .4, .35, .8))  # 3 wins, 1 loss, 0.5
#' gini(c(0, 0, 1, 1), rep(.5, 4))  # 0 in any row order
#' somers_d(c(0, 1, 0), c(.1, .5, .9), weights = c(2, 3, 1))  # 1/3
#'
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' gini(testDF$y, Preds)
#' # the same, directly from the model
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
