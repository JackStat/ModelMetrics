#' @title Mean Squared Log Error
#' @description The average squared difference between \code{log(1 + actual)} and
#'   \code{log(1 + predicted)}.
#'
#' @param actual Observed values, zero or above.
#' @param weights Optional case weights, one per row. They must be finite and not negative.
#' @details A negative outcome or prediction causes an error. The logs are
#'   calculated in a way that stays accurate for very small values.
#' @return A number of at least 0, or NA with a warning if there are no rows or the
#'   weights add up to zero.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param predicted Predicted values, zero or above, in the same order as \code{actual}.
#' @param \dots Passed to the method for vectors or for a fitted model. Name any
#'   options after the first two arguments.
#' @param modelObject A fitted model. See \code{\link{fitted_metrics}} for the
#'   supported models and the predictions that are scored.
#'
#' @section Formula:
#' \deqn{\mathrm{MSLE} = \frac{1}{n} \sum_{i=1}^{n} \left[ \ln(1 + y_i) - \ln(1 + \hat y_i) \right]^2}{MSLE = mean((log(1 + actual) - log(1 + predicted))^2)}
#'   \eqn{y_i}{actual} is the observed value and \eqn{\hat y_i}{predicted} the
#'   prediction. The result depends on the units, because one is added to every
#'   value. With case weights, the mean is weighted.
#' @references G. E. P. Box and D. R. Cox (1964). An Analysis of Transformations. Journal of the Royal
#'   Statistical Society, Series B 26, 211-243.
#'   \href{https://doi.org/10.1111/j.2517-6161.1964.tb00553.x}{10.1111/j.2517-6161.1964.tb00553.x}.
#'
#'   Scikit-learn developers. Mean squared logarithmic error. User guide, shifted natural log
#'   formula.
#'   \href{https://scikit-learn.org/stable/modules/model_evaluation.html#mean-squared-logarithmic-error}{scikit-learn.org}.
#' @seealso \code{\link{rmsle}}, \code{\link{mse}} and \code{\link{fitted_metrics}}.
#' @examples
#' msle(c(0, 5, 20), c(1, 7, 15))  # 0.212
#' msle(0, 1)  # log(2)^2 = 0.480
#' @export

msle <- function(...){
  UseMethod("msle")
}

#' @rdname msle
#' @export
msle.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL) {
  .check_dots(...)
  .residual_metrics(actual, predicted, "msle", weights, na_rm)[[1L]]
}

#' @rdname msle
#' @export
msle.lm <- function(modelObject, ...) {
  .fit_score("msle", .linear_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.glm <- function(modelObject, ...) {
  .fit_score("msle", .linear_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.randomForest <- function(modelObject, ...) {
  .fit_score("msle", .forest_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.glmerMod <- function(modelObject, ...) {
  .fit_score("msle", .mixed_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.gbm <- function(modelObject, ...) {
  .fit_score("msle", .boost_rows(modelObject), ...)
}

#' @rdname msle
#' @export
msle.rpart <- function(modelObject, ...) {
  .fit_score("msle", .tree_rows(modelObject), ...)
}
