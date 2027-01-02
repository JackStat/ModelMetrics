#' @title Binomial and Poisson log loss
#'
#' @description Mean negative log probability of the observed outcomes,
#'   optionally weighted by nonnegative case masses. Smaller is better.
#' @param actual Binary labels or nonnegative integer counts for Poisson loss.
#' @param predicted Event probabilities in [0, 1] or finite nonnegative Poisson
#'   means. Supply one prediction per outcome in the same order.
#' @param distribution Either "binomial" (default) or "poisson". The third
#'   positional argument selects the distribution for vector calls.
#' @param event Binary event label. Defaults to 1, TRUE or the second factor
#'   level. For text labels it is the second in sorted order. Name the event if
#'   capitals or the locale could change that order, and for other numeric codes. Supply probabilities for the selected event.
#' @param na_rm If TRUE, omit a row when its truth, prediction or weight
#'   is missing. Missing values raise an error by default.
#' @param weights Optional finite nonnegative weights, one per observation.
#'   The mean divides by retained weight. Zero-weight rows contribute no loss.
#' @param ... Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A supported fit. Forests use out-of-bag predictions.
#'   See \code{\link{fitted_metrics}} for families, fitted scales and row requirements.
#' @details
#' Binomial loss validates probabilities before clipping to the interval
#' from 1e-15 to 1 - 1e-15. For the clipped value p, the event contributes
#' \code{-log(p)} and the non-event contributes \code{-log1p(-p)}.
#' The clipping applies only to this loss.
#'
#' Poisson loss uses \code{-dpois(actual, predicted, log = TRUE)} on the
#' original means, including means greater than one. At mean zero, count
#' zero contributes zero and a positive count contributes positive infinity.
#' @return A numeric mean loss in natural log units. An empty sample or
#'   zero retained weight returns \code{NA_real_} with a warning.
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
