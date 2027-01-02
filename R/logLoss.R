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
