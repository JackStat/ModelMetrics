#' Metrics for fitted models
#'
#' @name fitted_metrics
#' @description
#' A one-model call compares retained outcomes with fitted predictions.
#' Forests use out-of-bag predictions. Supply two aligned vectors for
#' held-out data, custom decisions or evaluation weights. Each retained
#' row contributes once, regardless of the weights used to fit the model.
#'
#' @details
#' \strong{Supported methods}
#'
#' Only the listed combinations are supported. Log-scale regression errors
#' require nonnegative observations and predictions.
#'
#' \tabular{lll}{
#'   Class \tab Family or task \tab Metrics \cr
#'   glm \tab Binomial \tab auc, brier, ce, gini, logLoss, mae, msle, rmsle, mse, rmse \cr
#'   glm \tab Poisson \tab logLoss, mae, msle, rmsle, mse, rmse \cr
#'   glm \tab Gaussian \tab mae, msle, rmsle, mse, rmse \cr
#'   lm \tab Linear \tab mse, rmse, msle, rmsle \cr
#'   glmerMod \tab Binomial \tab auc, brier, ce, gini, logLoss, mae, msle, rmsle \cr
#'   glmerMod \tab Poisson \tab logLoss, mae, msle, rmsle \cr
#'   gbm \tab Bernoulli \tab auc, brier, ce, gini, logLoss, mae, msle, rmsle \cr
#'   gbm \tab Poisson \tab logLoss, mae, msle, rmsle \cr
#'   gbm \tab Gaussian \tab mae, msle, rmsle \cr
#'   randomForest \tab Two classes \tab auc, brier, ce, gini, logLoss, mae, msle, rmsle \cr
#'   randomForest \tab Regression \tab mae, msle, rmsle \cr
#'   rpart \tab Two classes \tab auc, brier, ce, gini, logLoss, mae, msle, rmsle \cr
#'   rpart \tab Anova \tab mae, msle, rmsle
#' }
#'
#' \strong{Prediction sources and row order}
#' \itemize{
#'   \item \code{glm} and \code{lm} use the retained model frame and
#'     matching named fitted values on the response scale. Keep the model
#'     frame. Grouped trials and multiple responses are unsupported.
#'   \item \code{glmerMod} uses conditional response means including fitted
#'     random effects, in retained model-frame order.
#'   \item \code{gbm} uses stored training outcomes and the final fit at
#'     all trees, applying the inverse link once. Retain the data and use
#'     all rows for training. Offsets and validation splits are unsupported.
#'   \item \code{randomForest} uses the named event share of out-of-bag votes
#'     or the stored out-of-bag regression prediction. Every retained row
#'     must have out-of-bag predictions.
#'   \item \code{rpart} uses the named event probability or regression
#'     prediction for each retained leaf assignment. Keep \code{y = TRUE}.
#'     Tree offsets are unsupported because stored outcomes may be adjusted.
#'     For a cost-sensitive classification rule supply explicit decisions.
#' }
#' Binary metrics use individual outcomes. The event is 1, TRUE or the
#' second factor level. Only \code{ce} converts probabilities to decisions,
#' using a strict cutoff above 0.5. Regression errors compare 0/1 outcomes with
#' probabilities directly. Poisson fits use counts and response means,
#' including when all observed counts happen to be zero or one.
#'
#' Fitted methods accept only the fit. They reject missing or misaligned
#' predictions. Row identifiers must agree when both vectors carry them.
#' For unnamed internal arrays, preserve the original training order.
#' Recompute older reports that relied on link scores, positional class
#' columns, regression trees as classifiers or implicitly recycled rows.
#'
#' The source package includes the vector comparisons in
#' \code{tests/testthat/test-adapters.R} and the decision checks in
#' \code{tests/testthat/test-fitted-ce.R}.
#' @examples
#' d <- data.frame(x = rep(0:1, each = 4), y = c(0, 0, 0, 1, 0, 1, 1, 1))
#' fit <- glm(y ~ x, data = d, family = binomial())
#' p <- predict(fit, type = "response")
#' ce(fit)                         # 0.25
#' ce(d$y, as.integer(p > 0.5))     # 0.25
#' brier(fit)                      # 0.1875
#' brier(d$y, p)                    # 0.1875
#' @seealso \code{\link{ce}}, \code{\link{logLoss}}, \code{\link{auc}}
NULL

# The S3 methods choose the extractor. Only the vector methods score rows.
# Check options before forcing the extraction promise, even for incomplete fits.
.fit_score <- function(metric, rows, ...) {
  if (metric == "ce" && length(substitute(list(...))) > 1L)
    stop("Fitted ce() takes only the model. For a custom rule, supply explicit labels.")
  .check_dots(...)
  y <- rows$actual
  p <- rows$predicted
  family <- rows$family
  if (metric %in% c("auc", "brier", "ce", "gini") && family != "binomial")
    stop(metric, "() requires a binary classification fit (binomial or Bernoulli), got ", family, ".")
  if (metric == "logLoss" && !family %in% c("binomial", "poisson"))
    stop("This family is not currently supported by logLoss(). Use a Bernoulli or Poisson fit.")
  if (metric == "ce") return(ce.default(y, p, type = "probability"))
  if (metric == "logLoss") return(logLoss.default(y, p, distribution = family))
  score <- switch(metric, auc = auc.default, brier = brier.default, gini = gini.default,
                  mae = mae.default, mse = mse.default, rmse = rmse.default,
                  msle = msle.default, rmsle = rmsle.default)
  score(y, p)
}

# Some generic/class pairs have no registered method. Explain the missing
# prediction instead of letting a default method treat a fit as a vector.
.need_predictions <- function(metric, actual) {
  if (inherits(actual, c("lm", "gbm", "glmerMod", "randomForest", "rpart")))
    stop(metric, "() is not supported for ", class(actual)[1L],
         " fits. Supply aligned outcome and prediction vectors.")
  stop(metric, "() requires a predicted vector.")
}

.fit_rows <- function(y, p, family) {
  if (!.plain_numeric(y) || !length(y) || !.plain_numeric(p) ||
      length(p) != length(y) ||
      (!is.null(names(y)) && !is.null(names(p)) && !identical(names(y), names(p))))
    stop("Expected one aligned prediction per retained outcome.")
  if (family == "binomial") {
    if (!all(y %in% 0:1)) stop("Expected binary outcomes coded 0 and 1.")
    if (any(!is.finite(p) | p < 0 | p > 1))
      stop("Expected finite probabilities between 0 and 1.")
  } else {
    if (any(!is.finite(y)) || any(!is.finite(p))) stop("Expected finite outcomes and predictions.")
    if (family == "poisson" && (any(y < 0 | y != floor(y)) || any(p < 0)))
      stop("Expected nonnegative integer counts and nonnegative Poisson means.")
  }
  list(actual = y, predicted = p, family = family)
}

# Inspect the original response before accepting binomial outcomes.
# Stored proportions of 0 or 1 can still describe grouped trials.
.frame_rows <- function(frame, p, family) {
  if (!is.data.frame(frame)) stop("This metric requires the retained model frame.")
  y <- stats::model.response(frame)
  if (is.null(y) || !is.null(dim(y))) stop("A single response is required. No grouped binomial trials.")
  if (family == "binomial") {
    if (is.factor(y)) {
      if (nlevels(y) != 2L) stop("Expected a two-level response.")
      y <- y == levels(y)[2L]
    }
    if (is.logical(y)) y <- as.integer(y)
    if (!.plain_numeric(y) || !all(y %in% 0:1)) stop("Expected individual Bernoulli outcomes.")
  }
  names(y) <- rownames(frame)
  .fit_rows(y, p, family)
}

.linear_rows <- function(fit) {
  family <- if (inherits(fit, "glm")) fit$family$family else "gaussian"
  if (!is.character(family) || length(family) != 1L ||
      !family %in% c("binomial", "poisson", "gaussian"))
    stop("Unsupported fitted family: ", family)
  p <- fit[["fitted.values"]]
  if (is.null(names(p)) && is.null(dim(p))) stop("Expected aligned fitted row names.")
  .frame_rows(fit[["model"]], p, family)
}

.mixed_rows <- function(fit) {
  if (!requireNamespace("lme4", quietly = TRUE)) stop("Mixed models require lme4.")
  family <- stats::family(fit)$family
  if (!family %in% c("binomial", "poisson")) stop("Unsupported mixed model family: ", family)
  # mu is conditional on fitted random effects and follows the retained frame.
  .frame_rows(stats::model.frame(fit), lme4::getME(fit, "mu"), family)
}

.forest_rows <- function(fit) {
  y <- fit[["y"]]
  n <- fit[["oob.times"]]
  if (!.plain_numeric(n) || length(n) != length(y) ||
      any(!is.finite(n) | n <= 0 | n != floor(n)))
    stop("Expected out-of-bag predictions for every retained row.")
  if (identical(fit$type, "regression"))
    return(.fit_rows(y, fit[["predicted"]], "regression forest"))
  if (!identical(fit$type, "classification") || !is.factor(y) ||
      nlevels(y) != 2L || !identical(levels(y), fit$classes))
    stop("Expected a binary classification forest with retained classes.")
  votes <- fit[["votes"]]
  if (!is.matrix(votes) || !is.numeric(votes) || ncol(votes) != 2L ||
      !setequal(colnames(votes), levels(y)) || nrow(votes) != length(y) ||
      any(!is.finite(votes) | votes < 0))
    stop("Expected named out-of-bag votes for every row.")
  # Vote row names come from x, independently of names on y. An unnamed
  # predictor matrix leaves votes in training order even when y has names.
  ids <- names(y)
  if (is.null(ids)) ids <- names(fit[["predicted"]])
  vote_ids <- rownames(votes)
  if (!is.null(ids) && !is.null(vote_ids) && !identical(ids, vote_ids))
    stop("Expected out-of-bag votes aligned with the retained rows.")
  total <- rowSums(votes)
  if (!all(abs(total - 1) < 1e-8) && !(all(total == n) && all(votes == floor(votes))))
    stop("Invalid out-of-bag vote totals.")
  event <- levels(y)[2L]
  truth <- as.integer(y == event)
  names(truth) <- names(y)
  .fit_rows(truth, votes[, event] / total, "binomial")
}

.boost_rows <- function(fit) {
  dist <- fit$distribution
  if (!is.list(dist) || !is.character(dist$name) || length(dist$name) != 1L ||
      !dist$name %in% c("bernoulli", "poisson", "gaussian"))
    stop("Unsupported boosting distribution. Use Bernoulli, Poisson or Gaussian.")
  data <- fit[["data"]]
  if (is.null(data$y)) stop("Boosting requires keep.data = TRUE.")
  if (!isTRUE(fit$nTrain == length(data$y))) stop("All retained rows must be training rows.")
  if (!is.null(attr(fit$Terms, "offset")) || any(!is.na(data$offset)))
    stop("Boosting with offsets is unsupported.")
  link <- fit[["fit"]]
  if (!isTRUE(fit$n.trees == length(fit$trees)) || !length(fit$trees) ||
      !.plain_numeric(link) || any(!is.finite(link)))
    stop("Expected finite fitted values (log odds for Bernoulli) at all fitted trees.")
  # No validation split or offset. The stored final fit is in training order.
  p <- switch(dist$name, bernoulli = stats::plogis(link), poisson = exp(link), gaussian = link)
  .fit_rows(data$y, p, if (dist$name == "bernoulli") "binomial" else dist$name)
}

.tree_rows <- function(fit) {
  if (!requireNamespace("rpart", quietly = TRUE)) stop("Tree predictions require rpart.")
  if (!is.null(attr(fit$terms, "offset"))) stop("Tree offsets are unsupported.")
  y <- fit[["y"]]
  if (!.plain_numeric(y) || length(y) != length(fit$where))
    stop("Expected retained tree outcomes. Fit with y = TRUE.")
  # predict.rpart otherwise pads excluded rows back into its output.
  fit$na.action <- NULL
  if (identical(fit$method, "anova"))
    return(.fit_rows(y, stats::predict(fit, type = "vector"), "regression tree"))
  classes <- attr(fit, "ylevels")
  if (!identical(fit$method, "class") || length(classes) != 2L ||
      anyNA(classes) || anyDuplicated(classes) || !all(y %in% 1:2))
    stop("Expected a binary classification tree with retained class codes.")
  p <- stats::predict(fit, type = "prob")
  if (!is.matrix(p) || ncol(p) != 2L || !setequal(colnames(p), classes))
    stop("Expected named probabilities for both tree classes.")
  if (is.null(names(y))) names(y) <- names(fit$where)
  .fit_rows(y - 1L, p[, classes[2L]], "binomial")
}
