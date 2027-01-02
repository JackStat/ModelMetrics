#' @useDynLib ModelMetrics
#' @importFrom Rcpp sourceCpp
NULL

#' Test data
#'
#' @name testDF
#' @docType data
NULL

#' @title Multiclass Log Loss
#'
#' @description Mean negative log probability of the observed class.
#'
#' @param actual Numeric, logical, character or factor labels, one per row.
#'   Numeric labels are class values. Factors use their displayed labels.
#' @param predicted A numeric matrix or data frame of probabilities in [0, 1].
#'   Each row must sum to one within 1e-6. Name one column per class.
#' @param ... Reserved. Supply options by name.
#' @param classes Complete class order, including any absent classes. Defaults
#'   to factor levels or sorted observed labels. For unnamed predictions,
#'   supply the labels in physical column order. Named columns always match
#'   by label, even if the order differs. Duplicate, missing, empty and
#'   extra names are errors. Preserve numeric names with \code{check.names = FALSE}
#'   when constructing data frames. Use character labels for literal codes
#'   such as "01" or numbers that lose precision when printed.
#' @param na_rm If TRUE, omit rows missing the outcome or any prediction
#'   or weight after resolving the class order. The default raises an error.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @details Single-precision predictions usually meet the row-sum limit. With many
#'   hundreds of classes, divide each row by its sum first.
#'
#'   All columns are validated before clipping the observed probabilities.
#'   Case weights affect the mean. Zero-weight rows still undergo validation.
#' @return Mean negative log probability of the observed class, clipped to
#'   [1e-15, 1 - 1e-15] before taking its logarithm. An absent class does
#'   not prevent scoring. Empty or zero-weight inputs return NA with a warning.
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
#' @description Compute one-vs-rest AUC for each class and average the results.
#' @inheritParams mlogLoss
#' @param predicted Numeric matrix or data frame of finite scores with one
#'   column per class. Higher scores indicate stronger evidence for the class.
#' @param na_rm If TRUE, omit a row for all classes when its outcome, any
#'   score or its weight is missing. Resolve the class order before omission.
#' @param weights Optional finite nonnegative case weights, one per row.
#'   Zero-weight rows contribute to neither comparisons nor prevalence.
#' @param average Use \code{"macro"} (default) for equal class weights or
#'   \code{"prevalence"} for shares of retained case weight by true class.
#' @return A list with \code{mauc}, the requested average, and \code{auc},
#'   a named numeric vector in class order. If a class has no positive or
#'   no negative weight, its AUC and either aggregate are \code{NA}. One
#'   warning identifies undefined classes. Other class AUCs remain available.
#' @details Each class uses the binary \code{\link{auc}} calculation with
#'   members of that class as events and all other rows as non-events.
#'   Each pair receives the product of its case weights. Ties earn half
#'   credit. The \code{average} option changes only the final mean.
#'   For class areas \eqn{A_k} and class weights \eqn{W_k}, the prevalence
#'   average is \eqn{\sum_k W_k A_k / \sum_k W_k}. Without case weights,
#'   \eqn{W_k} is the number of observations in class \eqn{k}.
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
.class_areas <- function(d, rows = which(d$keep)) {
  w <- d$weights[rows]
  if (!is.null(w)) {
    rows <- rows[w > 0]
    w <- w[w > 0]
    # Equal positive weights cancel from all pairs and class shares.
    if (all(w == w[1L])) w <- NULL
  }
  actual <- d$index[rows]
  mass <- tabulate(actual, nbins = length(d$classes))
  values <- rep.int(NA_real_, length(mass))
  names(values) <- d$classes
  for (j in which(mass > 0 & mass < length(actual))) {
    member <- actual == j
    column <- d$columns[j]
    score <- if (is.data.frame(d$scores)) d$scores[[column]][rows] else d$scores[rows, column]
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
#' @description Sum the four decision counts or case weights at one cutoff.
#' @return A double matrix with predictions in rows and truth in columns.
#'   Non-events come first on both axes. The first row contains TN and FN,
#'   the second FP and TP. An empty sample gives four zeros.
#'
#' @param actual A vector of the labels
#' @param ... Reserved. Supply options by name.
#' @param event Binary event label for vector inputs. Defaults to 1, TRUE or the second
#'   factor level. For text labels it is the second in sorted order.
#'   Name the event if capitals or the locale could change that order, and for
#'   other numeric codes.
#' @param na_rm If TRUE, omit rows missing any required input in vector or matrix calls.
#'   The default raises an error on missing values.
#' @param predicted Finite scores or event probabilities.
#' @param cutoff One finite threshold. Equality predicts the non-event by default.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param inclusive Set TRUE to count equality as a positive prediction.
#' @param direction With "higher", predict the event above the cutoff.
#'   With "lower", predict it below the cutoff.
#' @param type Use "score" for arbitrary scores or "probability" for event
#'   probabilities and a cutoff in [0, 1]. Probabilities require "higher".
#' @param use_names If \code{TRUE}, the dimnames of the output matrix will be labelled to indicate
#'   which axes show the actual and predicted classes.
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
#' @description True Positives / (True Positives + False Positives)
#'
#' @aliases precision
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' ppv(testDF$y, Preds, cutoff = 0)
#' precision(testDF$y, Preds, cutoff = 0)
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
#' @description True Negatives / (True Negatives + False Negatives)
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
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

#' @title Recall, Sensitivity, tpr
#'
#' @aliases sensitivity tpr
#'
#' @description True Positives / (True Positives + False Negatives)
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' recall(testDF$y, Preds, cutoff = 0)
#' sensitivity(testDF$y, Preds, cutoff = 0)
#' tpr(testDF$y, Preds, cutoff = 0)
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

#' @title Specificity, True negative rate
#'
#' @aliases specificity tnr
#'
#' @description True Negatives / (True Negatives + False Positives)
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
#'
#' @examples
#' data(testDF)
#' glmModel <- glm(y ~ ., data = testDF, family="binomial")
#' Preds <- predict(glmModel, type = 'response')
#'
#' tnr(testDF$y, Preds, cutoff = 0)
#' specificity(testDF$y, Preds, cutoff = 0)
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
#' @description Calculates the f1 score
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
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
#' @description Calculates the F score and allows different specifications of the beta value (F0.5)
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
#' @param beta A finite positive number. Values above one give more weight to recall.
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
#' @description Calculates the Matthews Correlation Coefficient
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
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

#' @title kappa statistic
#'
#' @description Cohen's kappa for binary decisions.
#'
#' @inheritParams confusionMatrix
#' @return A numeric rate or NA with a warning for an undefined denominator.
#'
#' @export

kappa <- function(actual, predicted, cutoff = .5, ...,
                  event = NULL, na_rm = FALSE, weights = NULL,
                  inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("kappa", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}
