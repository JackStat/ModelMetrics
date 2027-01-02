#' @title Brier Score
#' @description The average squared difference between predicted probabilities and
#'   0/1 outcomes. Lower is better.
#'
#' @param actual Observed binary outcomes, in the same order as \code{predicted}.
#' @param predicted Probabilities of the event, from 0 to 1.
#' @param event The label that counts as the event, for vector inputs. Defaults to 1,
#'   TRUE or the second factor level. For text labels it is the second in sorted
#'   order, but you have to name the event if capitals or the locale could change that
#'   order. Also required for other numeric codes, such as 1 and 2.
#' @param weights Optional case weights, one per row. They must be finite and not negative.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param \dots Passed to the method for vectors or for a fitted model. Name any
#'   options after the first two arguments.
#' @param modelObject A fitted model. See \code{\link{fitted_metrics}} for the
#'   supported models and the predictions that are scored.
#'
#' @details Brier's 1950 paper added the squared errors for both outcomes, event and
#'   non-event, which gives exactly twice this value. See \code{\link{brier1950}}.
#' @return A number from 0 to 1, or NA with a warning if there is nothing to score.
#' @examples
#' data(brier1950)
#' with(brier1950, brier(rain, probability))  # 0.095
#' with(brier1950, 2 * brier(rain, probability))  # 0.19 in the paper
#'
#' @export

brier <- function(...){
  UseMethod("brier")
}

#' @rdname brier
#' @export
brier.default <- function(actual, predicted, ..., event = NULL, weights = NULL, na_rm = FALSE) {
  if (missing(predicted)) .need_predictions("brier", actual)
  .check_dots(...)
  .residual_metrics(actual, predicted, "brier", weights, na_rm, event)[[1L]]
}

#' @rdname brier
#' @export
brier.glm <- function(modelObject, ...) {
  .fit_score("brier", .linear_rows(modelObject), ...)
}

#' @rdname brier
#' @export
brier.randomForest <- function(modelObject, ...) {
  .fit_score("brier", .forest_rows(modelObject), ...)
}

#' @rdname brier
#' @export
brier.glmerMod <- function(modelObject, ...) {
  .fit_score("brier", .mixed_rows(modelObject), ...)
}

#' @rdname brier
#' @export
brier.gbm <- function(modelObject, ...) {
  .fit_score("brier", .boost_rows(modelObject), ...)
}

#' @rdname brier
#' @export
brier.rpart <- function(modelObject, ...) {
  .fit_score("brier", .tree_rows(modelObject), ...)
}
