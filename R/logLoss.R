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
#'   level. Character labels use factor order. Other numeric codes require
#'   an explicit event. Supply probabilities for the selected event.
#' @param na_rm If TRUE, omit a row when its truth, prediction or weight
#'   is missing. Missing values raise an error by default.
#' @param weights Optional finite nonnegative weights, one per observation.
#'   The mean divides by retained weight. Zero-weight rows contribute no loss.
#' @param ... Arguments for method dispatch. Supply vector options by name.
#' @param modelObject A fitted model. A binomial or Poisson GLM uses its
#'   family, retained response and fitted means. Mixed models use conditional
#'   fitted means for those families. Bernoulli and Poisson gbm fits use
#'   response predictions at all fitted trees and require all training
#'   rows, retained data and no offsets. Use aligned vectors to specify
#'   evaluation weights or other options.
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

.loss_family <- function(modelObject) {
  family <- stats::family(modelObject)$family
  if (!family %in% c("binomial", "poisson"))
    stop("family: ", family, " is not currently supported")
  family
}

#' @rdname logLoss
#' @export
logLoss.glm <- function(modelObject, ...) {
  .check_dots(...)
  logLoss.default(modelObject$y, modelObject$fitted.values,
                  distribution = .loss_family(modelObject))
}

#' @importFrom stats predict
#' @rdname logLoss
#' @export
logLoss.randomForest <- function(modelObject, ...) {
  .check_dots(...)
  actual <- as.numeric(modelObject$y) - 1
  predicted <- predict(modelObject, type = 'prob')[,2]

  logLoss.default(actual, predicted)
}

#' @rdname logLoss
#' @export
logLoss.glmerMod <- function(modelObject, ...) {
  .check_dots(...)
  logLoss.default(modelObject@resp$y, modelObject@resp$mu,
                  distribution = .loss_family(modelObject))
}

#' @rdname logLoss
#' @export
logLoss.gbm <- function(modelObject, ...) {
  .check_dots(...)
  family <- modelObject$distribution$name
  if (!identical(family, "bernoulli") && !identical(family, "poisson"))
    stop("logLoss.gbm() requires Bernoulli or Poisson predictions")
  data <- modelObject[["data"]]
  if (is.null(data$y) || !isTRUE(modelObject$nTrain == length(data$y)))
    stop("logLoss.gbm() requires all training rows and keep.data = TRUE")
  if (!is.null(attr(modelObject$Terms, "offset")) || any(!is.na(data$offset)))
    stop("logLoss.gbm() does not support offsets")
  # Stored fits are on the link scale for both families.
  predicted <- predict(modelObject, n.trees = modelObject$n.trees, type = "response")
  distribution <- if (family == "bernoulli") "binomial" else "poisson"
  logLoss.default(data$y, predicted, distribution)
}

#' @rdname logLoss
#' @export
logLoss.rpart <- function(modelObject, ...) {
  .check_dots(...)
  actual <- modelObject$y
  predicted <- predict(modelObject)

  logLoss.default(actual, predicted)
}
