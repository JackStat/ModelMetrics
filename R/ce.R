#' Classification error
#'
#' @description The share of predicted labels that are wrong. By default two
#'   vectors are compared as labels, with any number of classes. To score binary
#'   probabilities or scores, set \code{type} and the cutoff is applied for you.
#' @param actual Observed classes, as numbers, text or a factor. Factors are
#'   compared by label.
#' @param predicted Predicted classes, or scores or event probabilities if
#'   \code{type} is set. Use the same order as \code{actual}.
#' @param type For vectors, one of "label" (the default), "score" or "probability".
#'   The event, cutoff, inclusive and direction options can't be used with "label".
#'   For "probability", predictions and cutoff must be between 0 and 1 and
#'   direction must be "higher".
#' @inheritParams confusionMatrix
#' @param modelObject A fitted binary classification model.
#' @param ... Passed to the method for vectors or for a fitted model. Methods for
#'   fitted models take no other arguments.
#' @details
#' Given a fitted model, \code{ce()} predicts the event when its probability is
#' above 0.5. A probability of exactly 0.5 predicts the other class. The event is
#' 1, TRUE or the second factor level. Every row counts once, even if the model was
#' fitted with weights. The result is the error on the training data, or on the
#' out-of-bag predictions for a random forest.
#' \itemize{
#'   \item \code{glm} uses the fitted probabilities of a binomial model. The model
#'     frame must be kept. Grouped trials aren't supported.
#'   \item \code{glmerMod} uses the fitted probabilities of a binomial model,
#'     including the random effects. Grouped trials aren't supported.
#'   \item \code{randomForest} uses the share of out-of-bag votes for the event.
#'     Every row must have at least one vote.
#'   \item \code{gbm} uses the training probabilities of a Bernoulli model with all
#'     of its trees. The training data must be kept. Offsets and validation splits
#'     aren't supported.
#'   \item \code{rpart} uses the event probability from a classification tree. If
#'     the tree was fitted with unequal costs, make the decisions yourself and pass
#'     them as labels.
#' }
#' Linear models, regression trees and models with more than two classes give an
#' error. To use a different cutoff or new data, pass two vectors and set
#' \code{type}.
#' @return A number from 0 to 1, or NA with a warning if there is nothing to score.
#' @section Formula:
#' \deqn{\mathrm{CE} = \frac{1}{n} \sum_{i=1}^{n} \mathbf{1}\{\hat y_i \ne y_i\}}{CE = mean(predicted != actual)}
#'   For binary decisions this is (FP + FN) / n, or one minus the
#'   \code{\link{accuracy}}. With case weights, it is the weight of the wrong rows
#'   divided by the total weight.
#' @references T. M. Cover and P. E. Hart (1967). Nearest neighbor pattern classification. IEEE
#'   Transactions on Information Theory 13, 21-27.
#'   \href{https://doi.org/10.1109/TIT.1967.1053964}{10.1109/TIT.1967.1053964}.
#'
#'   T. Hastie, R. Tibshirani and J. Friedman (2009). The Elements of Statistical Learning. 2nd
#'   edition, section 2.4, statistical decision theory.
#'   \href{https://doi.org/10.1007/978-0-387-84858-7}{10.1007/978-0-387-84858-7}.
#' @seealso \code{\link{fitted_metrics}} for every supported model and metric, and
#'   \code{\link{accuracy}} and \code{\link{confusionMatrix}}.
#' @examples
#' ce(c("a", "b", "c", "a"), c("a", "b", "b", "a"))  # 1 of 4 is wrong, 0.25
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
