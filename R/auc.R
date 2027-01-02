#' @title Area Under the Curve
#'
#' @description The share of event and non-event pairs in which the event has the
#'   higher score. Ties count as half.
#'
#' @param actual Observed binary outcomes, in the same order as \code{predicted}.
#' @param predicted Scores for the event. They don't have to be probabilities.
#' @param event The label that counts as the event, for vector inputs. Defaults to 1,
#'   TRUE or the second factor level. For text labels it is the second in sorted
#'   order, but you have to name the event if capitals or the locale could change that
#'   order. Also required for other numeric codes, such as 1 and 2.
#' @param weights Optional case weights, one per row. They must be finite and not negative.
#' @param sorted For vectors, set TRUE to get an error if the scores aren't in
#'   ascending or descending order. Ties are allowed. Missing and zero-weight rows
#'   are removed before the check. This has no effect on \code{direction}.
#' @param direction Use "higher" if larger scores mean the event is more likely,
#'   or "lower" if smaller scores do.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param \dots Passed to the method for vectors or for a fitted model. Name any
#'   options after the first two arguments.
#' @param modelObject A fitted model. See \code{\link{fitted_metrics}} for the
#'   supported models and the predictions that are scored.
#'
#' @details Scores tie only if they are exactly equal. If you want scores that are
#'   nearly equal to tie, round them first. With case weights, each pair counts as
#'   the product of its two weights, and rows with zero weight are ignored.
#'
#'   Scores that are already in order are read straight through. For other inputs the
#'   function counts repeated values, sorts smaller ranges or does a full sort,
#'   depending on the data. The choice affects the speed and not the result.
#'
#'   See \code{\link{hanleyMcNeil1982}} for an example with many ties,
#'   \code{\link{robin2011}} for two markers from a published study, and
#'   \code{\link{gini}} for the same information on a scale from -1 to 1.
#' @return A number from 0 to 1. If either class is missing or has zero total
#'   weight, the result is \code{NA_real_} with a warning.
#' @section Formula:
#' \deqn{\mathrm{AUC} = \frac{W + T/2}{n_+ n_-}}{AUC = (W + T/2) / (n1 n0)}
#'   Compare each of the \eqn{n_+}{n1} events with each of the \eqn{n_-}{n0} non-events.
#'   \eqn{W} counts the pairs in which the event has the higher score, and \eqn{T} counts
#'   the ties. This is also the area under the ROC curve, with straight lines between
#'   its points.
#' @references H. B. Mann and D. R. Whitney (1947). On a Test of Whether One of Two Random Variables Is
#'   Stochastically Larger than the Other. Annals of Mathematical Statistics 18, 50-60.
#'   \href{https://doi.org/10.1214/aoms/1177730491}{10.1214/aoms/1177730491}.
#'
#'   J. A. Hanley and B. J. McNeil (1982). The meaning and use of the area under a receiver
#'   operating characteristic (ROC) curve. Radiology 143, 29-36.
#'   \href{https://doi.org/10.1148/radiology.143.1.7063747}{10.1148/radiology.143.1.7063747}.
#' @seealso \code{\link{ranking_curves}}, \code{\link{gini}}, \code{\link{mauc}} and \code{\link{brier}}.
#' @examples
#' auc(c(0, 0, 1, 1), c(.1, .4, .35, .8))  # 3 of 4 pairs, 0.75
#' auc(c(0, 0, 1, 1), rep(.35, 4))         # only ties, 0.5
#' auc(c(0, 0, 1, 1), c(700, 650, 660, 500), direction = "lower")  # 0.75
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
#' # the same, directly from the model
#' auc(glmModel)
#'
#'
#' @export

auc <- function(...){
  UseMethod("auc")
}

#' @rdname auc
#' @export
auc.default <- function(actual, predicted, ..., event = NULL, weights = NULL,
                        na_rm = FALSE, direction = "higher", sorted = FALSE) {
  if (missing(predicted)) .need_predictions("auc", actual)
  .check_dots(...)
  if (!.flag(sorted)) stop("sorted must be a single logical value")
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  if (is.matrix(predicted) && length(predicted) != length(actual))
    stop("auc only works for binary outcomes at this time. Supply a score vector or use mauc().")
  d <- .scalar_inputs(actual, predicted, "score", event = event,
                      weights = weights, na_rm = na_rm)
  x <- if (direction == "lower") -d$predicted else d$predicted
  descending <- sorted && is.unsorted(x)
  if (descending && is.unsorted(-x)) stop("sorted = TRUE requires monotone scores")
  if (.undefined_input(d, ranking = TRUE)) return(NA_real_)
  .pair_auc(d$actual, x, d$weights)
}

# Expects positive-weight rows with both classes and higher scores for events.
.pair_auc <- function(actual, score, weights) {
  # Equal retained weights cancel from both sides of every pair.
  if (!is.null(weights) && !all(weights == weights[1L]))
    return(weighted_auc_(actual, score, weights))
  auc_(actual, score)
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
