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
#' @section Formula:
#' \deqn{\mathrm{BS} = \frac{1}{n} \sum_{i=1}^{n} (p_i - y_i)^2}{BS = mean((p - y)^2)}
#'   \eqn{p_i} is the predicted probability of the event, and \eqn{y_i} is 1 if it
#'   happened and 0 if not. With case weights, this is the weighted mean.
#' @references G. W. Brier (1950). Verification of Forecasts Expressed in Terms of Probability. Monthly
#'   Weather Review 78, 1-3.
#'   \href{https://journals.ametsoc.org/view/journals/mwre/78/1/1520-0493_1950_078_0001_vofeit_2_0_co_2.xml}{journals.ametsoc.org}.
#'
#'   A. H. Murphy (1973). A New Vector Partition of the Probability Score. Journal of Applied
#'   Meteorology 12, 595-600.
#'   \href{https://doi.org/10.1175/1520-0450(1973)012\%3C0595:ANVPOT\%3E2.0.CO\%3B2}{10.1175/1520-0450(1973)012<0595:ANVPOT>2.0.CO;2}.
#'
#'   T. Gneiting and A. E. Raftery (2007). Strictly Proper Scoring Rules, Prediction, and
#'   Estimation. Journal of the American Statistical Association 102, 359-378.
#'   \href{https://doi.org/10.1198/016214506000001437}{10.1198/016214506000001437}.
#' @seealso \code{\link{logLoss}}, \code{\link{calibration_table}} and \code{\link{auc}}.
#' @examples
#' brier(c(0, 1), c(.1, .8))  # (0.01 + 0.04) / 2 = 0.025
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
