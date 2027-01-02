#' @title Binomial and Poisson log loss
#'
#' @description The average negative log probability that the predictions gave to
#'   what actually happened. Lower is better.
#' @param actual Observed binary outcomes, or counts for Poisson loss.
#' @param predicted Probabilities of the event, from 0 to 1, or predicted means for
#'   Poisson loss, zero or above. Use the same order as \code{actual}.
#' @param distribution Either "binomial" (the default) or "poisson". In vector calls
#'   it can be given as the third argument without its name.
#' @param event The label that counts as the event. Defaults to 1, TRUE or the
#'   second factor level. For text labels it is the second in sorted order, but
#'   you have to name the event if capitals or the locale could change that order.
#'   Also required for other numeric codes, such as 1 and 2.
#' @param na_rm If TRUE, drop rows with a missing outcome, prediction or weight. By
#'   default missing values cause an error.
#' @param weights Optional case weights, one per row. They must be finite and not
#'   negative. The total loss is divided by the sum of the weights, and rows with
#'   zero weight add nothing.
#' @param ... Passed to the method for vectors or for a fitted model. Name any
#'   options after the first three arguments.
#' @param modelObject A fitted model. See \code{\link{fitted_metrics}} for the
#'   supported models and the predictions that are scored.
#' @details
#' For binary outcomes, an event with probability p adds \code{-log(p)} and a
#' non-event adds \code{-log1p(-p)}. Probabilities are clipped to between 1e-15 and
#' 1 - 1e-15 first, so the loss is always finite. Values outside 0 to 1 are an
#' error.
#'
#' Poisson loss is \code{-dpois(actual, predicted, log = TRUE)}. The means aren't
#' clipped and can be above one. If the mean is zero, a count of zero adds nothing
#' and any other count makes the loss infinite.
#' @return The mean loss, in natural log units. If there are no rows or the weights
#'   add up to zero, the result is \code{NA_real_} with a warning.
#' @section Formula:
#' For binary outcomes,
#'   \deqn{L = -\frac{1}{n} \sum_{i=1}^{n} \left[ y_i \ln p_i + (1 - y_i) \ln(1 - p_i) \right]}{L = -mean(y log(p) + (1 - y) log(1 - p))}
#'   where \eqn{p_i} is the predicted probability and \eqn{y_i} is 1 for an event. For
#'   counts,
#'   \deqn{L = \frac{1}{n} \sum_{i=1}^{n} \left[ \lambda_i - y_i \ln \lambda_i + \ln(y_i!) \right]}{L = mean(lambda - y log(lambda) + log(y!))}
#'   where \eqn{\lambda_i}{lambda} is the predicted mean.
#' @references I. J. Good (1952). Rational Decisions. Journal of the Royal Statistical Society, Series B
#'   14, 107-114.
#'   \href{https://doi.org/10.1111/j.2517-6161.1952.tb00104.x}{10.1111/j.2517-6161.1952.tb00104.x}.
#'
#'   T. Gneiting and A. E. Raftery (2007). Strictly Proper Scoring Rules, Prediction, and
#'   Estimation. Journal of the American Statistical Association 102, 359-378.
#'   \href{https://doi.org/10.1198/016214506000001437}{10.1198/016214506000001437}.
#' @seealso \code{\link{brier}}, \code{\link{mlogLoss}} and \code{\link{calibration_table}}.
#' @examples
#' logLoss(0:1, c(0.1, 0.9))
#' logLoss(5, 5, "poisson")  # about 1.740302
#' logLoss(2, 0, "poisson")  # Inf
#' logLoss(c(2, 5), c(0, 5), "poisson", weights = c(0, 1))
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family = "binomial")
#' logLoss(glmModel)
#' @export
logLoss <- function(...) {
  UseMethod("logLoss")
}

#' @rdname logLoss
#' @export
logLoss.default <- function(actual, predicted, distribution = "binomial", ...,
                            event = NULL, na_rm = FALSE, weights = NULL) {
  if (missing(predicted)) .need_predictions("logLoss", actual)
  .check_dots(...)
  if (!identical(distribution, "binomial") && !identical(distribution, "poisson"))
    stop(paste(distribution, "is not defined. Please use binomial or poisson"))
  poisson <- distribution == "poisson"
  if (poisson && !is.null(event)) stop("event only applies to binary probabilities")
  kind <- if (poisson) "poisson" else "probability"
  d <- .metric_inputs(actual, predicted, kind, weights, event = event, na_rm = na_rm)
  if (.undefined_input(d)) return(NA_real_)
  log_loss_(d$actual, d$predicted, d$weights, d$keep, d$weight_sum, poisson)
}

#' @rdname logLoss
#' @export
logLoss.glm <- function(modelObject, ...) {
  .fit_score("logLoss", .linear_rows(modelObject), ...)
}

#' @importFrom stats predict
#' @rdname logLoss
#' @export
logLoss.randomForest <- function(modelObject, ...) {
  .fit_score("logLoss", .forest_rows(modelObject), ...)
}

#' @rdname logLoss
#' @export
logLoss.glmerMod <- function(modelObject, ...) {
  .fit_score("logLoss", .mixed_rows(modelObject), ...)
}

#' @rdname logLoss
#' @export
logLoss.gbm <- function(modelObject, ...) {
  .fit_score("logLoss", .boost_rows(modelObject), ...)
}

#' @rdname logLoss
#' @export
logLoss.rpart <- function(modelObject, ...) {
  .fit_score("logLoss", .tree_rows(modelObject), ...)
}
