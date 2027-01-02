#' @title Brier Score
#' @description Calculates the Brier score
#'
#' @param actual Observed binary labels in prediction order.
#' @param predicted Probabilities of the selected event in [0, 1].
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. Character labels use factor order. Other numeric codes require an event.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param \dots Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#'
#' @details For binary outcomes the mean squared probability error counts
#'   the event category once. Brier (1950) included both complementary
#'   categories, doubling this value. See \code{\link{brier1950}}.
#' @return Mean squared error between the probability and the binary outcome.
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
  d <- .scalar_inputs(actual, predicted, "probability", event = event,
                      weights = weights, na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  if (is.null(weights)) return(brier_(d$actual, d$predicted))
  stats::weighted.mean((d$actual - d$predicted)^2, d$weights)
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
