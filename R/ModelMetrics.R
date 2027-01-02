#' @useDynLib ModelMetrics
#' @importFrom Rcpp sourceCpp
NULL

#' Test data
#'
#' A small data set with a binary outcome, \code{y}, and some numeric predictors. The
#' examples and tests use it.
#'
#' @name testDF
#' @docType data
NULL

#' @title Multiclass Log Loss
#'
#' @description The average negative log of the probability given to the class that
#'   was observed. Lower is better.
#'
#' @param actual Observed classes, one per row, as numbers, text, logical values or a
#'   factor. Factors are matched by label.
#' @param predicted A matrix or data frame of probabilities, with one column for
#'   each class. Name the columns after the classes. Each row must add up to one,
#'   within 1e-6.
#' @param ... Not used. Options after this must be named.
#' @param classes All the classes, in order, including any that don't appear in
#'   \code{actual}. The default is the factor levels, or the observed labels in
#'   sorted order. Named columns are matched by name, so their order doesn't matter.
#'   If the columns have no names, give the classes in column order. Missing,
#'   repeated or unexpected column names cause an error.
#' @param na_rm If TRUE, drop rows with a missing outcome, prediction or weight. By
#'   default missing values cause an error.
#' @param weights Optional case weights, one per row. They must be finite and not
#'   negative.
#' @details Single-precision predictions are usually within the row-sum limit. With
#'   many hundreds of classes, divide each row by its sum first.
#'
#'   Probabilities are clipped to between 1e-15 and 1 - 1e-15 before taking
#'   the log, so a class that was given zero probability adds a large but finite
#'   loss. Every column is checked first, including in rows with zero weight.
#'
#'   \code{data.frame()} changes column names such as \code{1} to \code{X1}. Use
#'   \code{check.names = FALSE} to keep them. If your class codes have leading zeros,
#'   such as "01", store them as text.
#' @return The mean loss, in natural log units. It can be calculated even if some
#'   classes don't appear in \code{actual}. If there are no rows or the weights add
#'   up to zero, the result is NA with a warning.
#' @examples
#' y <- c("a", "b", "c")
#' p <- cbind(b = c(.1, .7, .1), a = c(.8, .2, .2), c = c(.1, .1, .7))
#' mlogLoss(y, p)
#' mlogLoss(y, unname(p), classes = c("b", "a", "c"))
#' @seealso \code{\link{mauc}}
#' @export

mlogLoss <- function(actual, predicted, ..., classes = NULL, na_rm = FALSE, weights = NULL) {
  .check_dots(...)
  d <- .class_inputs(actual, predicted, classes, na_rm, TRUE, weights)
  if (.undefined_input(d)) return(NA_real_)
  .observed_loss(d)
}

# The observed category is always the event. Reuse the compensated binary
# kernel on the selected probabilities, including its endpoint clipping.
.observed_loss <- function(d) {
  log_loss_(d$actual, d$predicted, d$weights, d$keep, d$weight_sum, FALSE)
}

#' @title Multiclass Area Under the Curve
#'
#' @description The AUC for each class against all the others, and the average of
#'   these.
#' @inheritParams mlogLoss
#' @param predicted A matrix or data frame of scores, with one column for each class.
#'   A higher score means the class is more likely. The scores don't have to be
#'   probabilities.
#' @param average Use "macro" (the default) to count every class equally in the
#'   average, or "prevalence" to weight each class by its share of the cases.
#' @return A list with \code{auc}, the AUC for each class, named and in class order,
#'   and \code{mauc}, their average. If a class doesn't appear in the data, or is the
#'   only one that does, its AUC can't be calculated. Its entry and the average are
#'   then NA, with a warning that names the class. The AUCs of the other classes are
#'   still returned.
#' @details For each class, its members are the events and everyone else is a
#'   non-event, and the AUC is calculated as in \code{\link{auc}}. With case weights,
#'   each pair counts as the product of its two weights. Rows with zero weight are
#'   ignored, so a class that only has zero weights counts as absent.
#'
#'   If \eqn{A_k} is the AUC for class \eqn{k} and \eqn{W_k} is the number of cases in
#'   the class, or their total weight, the prevalence average is
#'   \eqn{\sum_k W_k A_k / \sum_k W_k}. Changing \code{average} doesn't change the
#'   AUC of any class.
#' @examples
#' y <- c("a", "a", "b", "c")
#' p <- data.frame(c = 3:0, b = rep(1, 4), a = 3:0)
#' mauc(y, p)$auc  # a = 1, b = 0.5, c = 0
#' mauc(y, p[, c("a", "b", "c")])$mauc  # 0.5
#' mauc(y, p, average = "prevalence")$mauc  # (2 + 0.5 + 0) / 4 = 0.625
#' @seealso \code{\link{mlogLoss}}
#' @export
mauc <- function(actual, predicted, ..., classes = NULL, na_rm = FALSE,
                 weights = NULL, average = "macro") {
  .check_dots(...)
  .check_average(average)
  d <- .class_inputs(actual, predicted, classes, na_rm, FALSE, weights)
  areas <- .class_areas(d)
  if (anyNA(areas$auc)) {
    reason <- if (!d$n_retained) "empty inputs" else if (!d$weight_sum) "zero_weight" else
      paste("one_class in", paste(d$classes[is.na(areas$auc)], collapse = ", "))
    warning("Metric undefined for ", reason, call. = FALSE)
  }
  list(mauc = .mean_area(areas, average), auc = areas$auc)
}

.check_average <- function(average) {
  if (!identical(average, "macro") && !identical(average, "prevalence"))
    stop('average must be "macro" or "prevalence"')
}

# One-vs-rest areas and class masses in class order. AUC consumes one score
# column at a time. Keep the physical order and a shared row index instead of
# copying a second score matrix.
.class_areas <- function(d, rows = .group_rows(d)[[1L]]) {
  w <- .take(d$weights, rows)
  if (!is.null(w)) {
    if (any(w == 0)) {
      rows <- if (is.null(rows)) which(w > 0) else rows[w > 0]
      w <- w[w > 0]
    }
    # Equal positive weights cancel from all pairs and class shares.
    if (all(w == w[1L])) w <- NULL
  }
  actual <- .take(d$index, rows)
  mass <- tabulate(actual, nbins = length(d$classes))
  values <- rep.int(NA_real_, length(mass))
  names(values) <- d$classes
  for (j in which(mass > 0 & mass < length(actual))) {
    member <- actual == j
    column <- d$columns[j]
    score <- if (is.data.frame(d$scores)) .take(d$scores[[column]], rows) else
      if (is.null(rows)) d$scores[, column] else d$scores[rows, column]
    if (is.null(w)) {
      values[j] <- auc_(member, score)
    } else {
      values[j] <- weighted_auc_(member, score, w)
      mass[j] <- sum(w[member])
    }
  }
  list(auc = values, mass = mass)
}

.mean_area <- function(areas, average) {
  if (anyNA(areas$auc)) return(NA_real_)
  if (average == "macro") return(mean(areas$auc))
  # Scale first so even subnormal class weights can contribute to the mean.
  shares <- areas$mass / max(areas$mass)
  sum(shares * areas$auc) / sum(shares)
}

#' @title Confusion Matrix
#' @description Count the correct and incorrect predictions of each kind at a cutoff.
#'   With case weights, the cells hold the total weight instead.
#' @return A 2 by 2 matrix with predictions in rows and observed outcomes in columns.
#'   Non-events come first in both. The first row holds the true negatives and false
#'   negatives, and the second the false positives and true positives. With no data,
#'   all four cells are zero.
#'
#' @param actual Observed binary outcomes.
#' @param ... Not used. Options after this must be named.
#' @param event The label that counts as the event. Defaults to 1, TRUE or the
#'   second factor level. For text labels it is the second in sorted order, but
#'   you have to name the event if capitals or the locale could change that order.
#'   Also required for other numeric codes, such as 1 and 2.
#' @param na_rm If TRUE, drop rows with a missing value in any input. By default
#'   missing values cause an error.
#' @param predicted Scores or probabilities for the event, in the same order as
#'   \code{actual}.
#' @param cutoff A single number. Scores above it predict the event. By default a
#'   score equal to the cutoff predicts the non-event.
#' @param weights Optional case weights, one per row. They must be finite and not
#'   negative.
#' @param inclusive Set TRUE if a score equal to the cutoff should predict the event.
#' @param direction Use "higher" to predict the event above the cutoff, or "lower" to
#'   predict it below.
#' @param type Use "score" (the default) for any numeric scores. With "probability",
#'   predictions and cutoff must be between 0 and 1 and direction must be "higher".
#' @param use_names If \code{TRUE}, label the rows and columns of the matrix.
#'
#' @examples
#' data(altmanBland1994)
#' with(altmanBland1994, confusionMatrix(actual, predicted, use_names = TRUE))
#'
#' actual <- c(0, 0, 1)
#' predicted <- c(1, 0, 1)
#'
#' confusionMatrix(actual, predicted)
#'
#' confusionMatrix(actual, predicted, use_names = TRUE)
#' confusionMatrix(0:1, c(.5, .9))
#' confusionMatrix(0:1, c(.5, .9), inclusive = TRUE)
#'
#' @export

confusionMatrix <- function(actual, predicted, cutoff = .5, use_names = FALSE, ...,
                            event = NULL, na_rm = FALSE, weights = NULL,
                            inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("matrix", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type, use_names = use_names)
}

#' @title Positive Predictive Value
#'
#' @description Of the cases predicted to be events, the share that were. Also called
#'   precision. TP / (TP + FP).
#'
#' @aliases precision
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' ppv(testDF$y, Preds, cutoff = 0.5)
#' precision(testDF$y, Preds, cutoff = 0.5)
#'
#' @export

ppv <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("precision", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @export

precision <- ppv

#' @title Negative Predictive Value
#'
#' @description Of the cases predicted to be non-events, the share that were.
#'   TN / (TN + FN).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' npv(testDF$y, Preds, cutoff = 0.5)
#'
#' @export

npv <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("npv", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @title Recall, Sensitivity, True Positive Rate
#'
#' @aliases sensitivity tpr
#'
#' @description Of the events, the share that were predicted. The three names are the
#'   same function. TP / (TP + FN).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' recall(testDF$y, Preds, cutoff = 0.5)
#' sensitivity(testDF$y, Preds, cutoff = 0.5)
#' tpr(testDF$y, Preds, cutoff = 0.5)
#'
#' @export

recall <- function(actual, predicted, cutoff = .5, ...,
                   event = NULL, na_rm = FALSE, weights = NULL,
                   inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("sensitivity", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @export
sensitivity <- recall

#' @export
tpr <- recall

#' @title Specificity, True Negative Rate
#'
#' @aliases specificity tnr
#'
#' @description Of the non-events, the share that were predicted to be non-events. The
#'   two names are the same function. TN / (TN + FP).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' tnr(testDF$y, Preds, cutoff = 0.5)
#' specificity(testDF$y, Preds, cutoff = 0.5)
#'
#' @export

tnr <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("specificity", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @export
specificity <- tnr

#' @title F1 Score
#' @description The harmonic mean of precision and recall, 2TP / (2TP + FP + FN).
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @export

f1Score <- function(actual, predicted, cutoff = .5, ...,
                    event = NULL, na_rm = FALSE, weights = NULL,
                    inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("f1", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @title F Score
#' @description A weighted harmonic mean of precision and recall. \code{beta} sets the
#'   balance between them. A beta of 1 gives the \code{\link{f1Score}}.
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#' @param beta A positive number. Values above 1 favor recall, and values below 1
#'   favor precision.
#'
#' @export

fScore <- function(actual, predicted, cutoff = .5, beta = 1, ...,
                   event = NULL, na_rm = FALSE, weights = NULL,
                   inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("f1", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type, beta = beta)
}

#' @title Matthews Correlation Coefficient
#' @description The correlation between the observed and predicted classes, from -1
#'   to 1. Perfect predictions give 1.
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @examples
#' data(chiccoJurman2020)
#' with(subset(chiccoJurman2020, scenario == "A1"), mcc(actual, predicted, 0.5))
#'
#' @export

mcc <- function(actual, predicted, cutoff, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("mcc", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @title Cohen's Kappa
#'
#' @description Agreement between the observed and predicted classes, compared with
#'   the agreement expected by chance. Perfect agreement gives 1 and chance-level
#'   agreement gives 0.
#'
#' @inheritParams confusionMatrix
#' @return One number. If the denominator is zero, the result is NA with a warning.
#'
#' @export

kappa <- function(actual, predicted, cutoff = .5, ...,
                  event = NULL, na_rm = FALSE, weights = NULL,
                  inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("kappa", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}
