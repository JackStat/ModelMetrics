#' Classification error
#'
#' @description The fraction of incorrect decisions, optionally weighted.
#'   Two vectors are compared as literal labels by default, including
#'   multiclass labels. Factors use displayed labels. Supply a prediction
#'   type explicitly to turn binary scores or probabilities into decisions.
#' @param actual Numeric, character or factor class labels.
#' @param predicted Aligned decisions, scores or event probabilities.
#' @param type For vectors use "label" (default), "score" or "probability".
#'   Label mode rejects event, cutoff, inclusive and direction options.
#'   Probabilities and their cutoff must be in [0, 1] with direction "higher".
#' @inheritParams confusionMatrix
#' @param modelObject A supported binary classification fit with retained outcomes.
#' @param ... Arguments for method dispatch. Fitted methods take only the model.
#' @seealso \code{\link{fitted_metrics}} for the full support table and prediction sources.
#' @details
#' Fitted methods predict the event when its probability is strictly greater
#' than 0.5. A tie predicts the other class. The event is 1, TRUE or the
#' second factor level. Each retained observation counts once, regardless of
#' fitting weights. These are training or out-of-bag errors.
#' \itemize{
#'   \item \code{glm} uses binomial response probabilities and requires
#'     the model frame and response. Grouped trials are unsupported.
#'   \item \code{glmerMod} uses binomial probabilities conditional on the
#'     fitted random effects. Grouped trials are unsupported.
#'   \item \code{randomForest} uses normalized out-of-bag votes. Every
#'     retained observation must have votes.
#'   \item \code{gbm} uses Bernoulli training probabilities at all fitted
#'     trees. Keep the training data. Offsets and validation splits are
#'     unsupported.
#'   \item \code{rpart} uses the event probability from a classification
#'     tree with retained outcomes. For cost-sensitive decisions, supply
#'     your own class labels to the two-vector call.
#' }
#' Linear models, regression trees and multiclass fits have no supported
#' binary rule here. For a different cutoff or held-out evaluation,
#' supply aligned vectors and specify the prediction type.
#' @return A numeric error rate, or NA with a warning for empty or zero-mass inputs.
#' @examples
#' data(millerNicely1955)
#' with(millerNicely1955, ce(rep(as.integer(spoken), count),
#'                           rep(as.integer(heard), count)))
#'
#' d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
#' fit <- glm(y ~ x, data = d, family = binomial())
#' p <- predict(fit, type = "response")
#' ce(fit)                         # 0.25, wrong on rows 4 and 5
#' ce(d$y, as.integer(p > 0.5))     # 0.25
#' ce(d$y, as.integer(p > 0.8))     # 0.5
#' ce(d$y, p, type = "probability", cutoff = 0.8)
#' @export
ce <- function(...) {
  UseMethod("ce")
}

#' @rdname ce
#' @export
ce.default <- function(actual, predicted, ..., na_rm = FALSE, weights = NULL,
                       type = "label", event = NULL, cutoff = .5, inclusive = FALSE,
                       direction = "higher") {
  .check_dots(...)
  if (identical(type, "label")) {
    if (!missing(cutoff) || !missing(inclusive) || !missing(direction) || !missing(event))
      stop("Label mode does not accept cutoff, inclusive, direction or event")
    d <- .metric_inputs(actual, predicted, "labels", weights, na_rm = na_rm)
    if (.undefined_input(d)) return(NA_real_)
    return(d$wrong / d$weight_sum)
  }
  .decision("ce", actual, predicted, cutoff, event, na_rm, weights, inclusive, direction, type)
}

#' @rdname ce
#' @export
ce.lm <- function(modelObject, ...) {
  stop("ce() cannot classify an lm fit. Supply explicit class labels.")
}

#' @rdname ce
#' @export
ce.glm <- function(modelObject, ...) {
  .fit_score("ce", .linear_rows(modelObject), ...)
}

#' @rdname ce
#' @export
ce.randomForest <- function(modelObject, ...) {
  .fit_score("ce", .forest_rows(modelObject), ...)
}

#' @rdname ce
#' @export
ce.glmerMod <- function(modelObject, ...) {
  .fit_score("ce", .mixed_rows(modelObject), ...)
}

#' @rdname ce
#' @export
ce.gbm <- function(modelObject, ...) {
  .fit_score("ce", .boost_rows(modelObject), ...)
}

#' @rdname ce
#' @export
ce.rpart <- function(modelObject, ...) {
  .fit_score("ce", .tree_rows(modelObject), ...)
}
