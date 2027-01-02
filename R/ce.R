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

# All fitted methods supply one event probability per retained observation.
.ce_probability <- function(y, p, ...) {
  if (length(substitute(list(...))) > 1L)
    stop("Fitted ce() takes only the model. For a custom rule, supply explicit labels.")
  if (!is.numeric(y) || !is.null(dim(y)) || !length(y) || !all(y %in% 0:1))
    stop("ce() requires retained binary outcomes coded 0 and 1.")
  if (!is.numeric(p) || !is.null(dim(p)) || length(p) != length(y) ||
      (!is.null(names(y)) && !is.null(names(p)) && !identical(names(y), names(p))))
    stop("ce() requires one aligned probability per retained outcome.")
  if (any(!is.finite(p)) || any(p < 0 | p > 1))
    stop("ce() requires finite probabilities between 0 and 1.")
  ce.default(y, p, type = "probability")
}

# Inspect the original response before accepting a binomial fit. Proportions
# stored as 0 or 1 can still represent grouped successes and failures.
.ce_response <- function(frame) {
  if (!is.data.frame(frame)) stop("ce() requires the retained model frame.")
  y <- stats::model.response(frame)
  if (!is.null(dim(y))) stop("ce() does not support grouped binomial trials.")
  if (is.factor(y)) {
    if (nlevels(y) != 2L) stop("ce() requires a two-level response.")
    y <- y == levels(y)[2L]
  }
  if (is.logical(y)) y <- as.integer(y)
  if (!is.numeric(y) || !all(y %in% 0:1))
    stop("ce() requires individual Bernoulli outcomes.")
  names(y) <- rownames(frame)
  y
}

#' @rdname ce
#' @export
ce.lm <- function(modelObject, ...) {
  stop("ce() cannot classify an lm fit. Supply explicit class labels.")
}

#' @rdname ce
#' @export
ce.glm <- function(modelObject, ...) {
  if (!identical(modelObject$family$family, "binomial"))
    stop("ce.glm() requires a binomial model.")
  y <- .ce_response(modelObject[["model"]])
  p <- modelObject[["fitted.values"]]
  if (is.null(names(p))) stop("ce.glm() requires aligned fitted row names.")
  .ce_probability(y, p, ...)
}

#' @rdname ce
#' @export
ce.randomForest <- function(modelObject, ...) {
  y <- modelObject[["y"]]
  votes <- modelObject[["votes"]]
  n <- modelObject[["oob.times"]]
  if (!identical(modelObject$type, "classification") || !is.factor(y) ||
      nlevels(y) != 2L || !identical(levels(y), modelObject$classes))
    stop("ce.randomForest() requires a binary classification forest with retained classes.")
  if (!is.matrix(votes) || !is.numeric(votes) || ncol(votes) != 2L ||
      !setequal(colnames(votes), levels(y)) || nrow(votes) != length(y) ||
      !is.numeric(n) || length(n) != length(y) || any(!is.finite(n) | n <= 0) ||
      any(!is.finite(votes) | votes < 0))
    stop("ce.randomForest() requires named out-of-bag votes for every row.")
  total <- rowSums(votes)
  if (!all(abs(total - 1) < 1e-8) && !(all(total == n) && all(votes == floor(votes))))
    stop("Invalid out-of-bag vote totals.")
  event <- levels(y)[2L]
  truth <- as.integer(y == event)
  names(truth) <- names(y)
  .ce_probability(truth, votes[, event] / total, ...)
}

#' @rdname ce
#' @export
ce.glmerMod <- function(modelObject, ...) {
  if (!requireNamespace("lme4", quietly = TRUE))
    stop("ce.glmerMod() requires lme4.")
  if (!identical(stats::family(modelObject)$family, "binomial"))
    stop("ce.glmerMod() requires a binomial model.")
  y <- .ce_response(stats::model.frame(modelObject))
  .ce_probability(y, lme4::getME(modelObject, "mu"), ...)
}

#' @rdname ce
#' @export
ce.gbm <- function(modelObject, ...) {
  if (!is.list(modelObject$distribution) || !identical(modelObject$distribution$name, "bernoulli"))
    stop("ce.gbm() requires a Bernoulli model.")
  data <- modelObject[["data"]]
  if (is.null(data$y)) stop("ce.gbm() requires keep.data = TRUE.")
  if (!isTRUE(modelObject$nTrain == length(data$y)))
    stop("ce.gbm() requires all rows to be training rows.")
  if (!is.null(attr(modelObject$Terms, "offset")) || any(!is.na(data$offset)))
    stop("ce.gbm() does not support offsets.")
  if (!isTRUE(modelObject$n.trees == length(modelObject$trees)) ||
      !length(modelObject$trees) || !is.numeric(modelObject$fit) ||
      any(!is.finite(modelObject$fit)))
    stop("ce.gbm() requires finite fitted log odds at all fitted trees.")
  .ce_probability(data$y, stats::plogis(modelObject$fit), ...)
}

#' @rdname ce
#' @export
ce.rpart <- function(modelObject, ...) {
  classes <- attr(modelObject, "ylevels")
  if (!identical(modelObject$method, "class") || length(classes) != 2L)
    stop("ce.rpart() requires a binary classification tree.")
  y <- modelObject[["y"]]
  if (!is.numeric(y) || !all(y %in% 1:2) || length(y) != length(modelObject$where))
    stop("ce.rpart() requires retained class codes. Fit with y = TRUE.")
  if (!requireNamespace("rpart", quietly = TRUE))
    stop("ce.rpart() requires rpart.")
  p <- stats::predict(modelObject, type = "prob")
  if (!is.matrix(p) || ncol(p) != 2L || !setequal(colnames(p), classes))
    stop("ce.rpart() requires named probabilities for both classes.")
  names(y) <- names(modelObject$where)
  .ce_probability(y - 1L, p[, classes[2L]], ...)
}
