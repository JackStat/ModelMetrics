#' @title Area Under the Curve
#'
#' @description Measures how often an event outranks a non-event.
#'
#' @param actual Observed binary labels in prediction order.
#' @param predicted Scores for the selected event.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. For text labels it is the second in sorted order.
#'   Name the event if capitals or the locale could change that order, and for
#'   other numeric codes.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param sorted For vectors, set TRUE to require nondecreasing or nonincreasing
#'   scores after missing and zero-weight rows are removed. Ties are allowed.
#'   The order does not change which scores favor the event.
#' @param direction Use "higher" for larger event scores or "lower" for smaller ones.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#'
#' @details The empirical AUC counts a tie as half a win. See
#'   \code{\link{hanleyMcNeil1982}} for grouped CT ratings and
#'   \code{\link{robin2011}} for two published score distributions.
#'   Ordered scores can be scanned directly. Other inputs use verified counts,
#'   ordered partitions or a full sort. Only exactly
#'   equal scores tie. Round scores explicitly if coarser ties are intended.
#'   With case weights, each pair has the product of its two weights.
#'   Zero mass is ignored. Both classes need positive mass or the result is
#'   \code{NA_real_} with a warning. See \code{\link{gini}} for binary Gini
#'   and Somers' D of score given outcome.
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

#' @rdname auc
#' @export
auc.default <- function(actual, predicted, ..., event = NULL, weights = NULL,
                        na_rm = FALSE, direction = "higher", sorted = FALSE) {
  if (missing(predicted)) .need_predictions("auc", actual)
  .check_dots(...)
  if (!.flag(sorted)) stop("sorted must be a single logical value")
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  if (is.matrix(predicted))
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
