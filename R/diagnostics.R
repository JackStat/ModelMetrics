#' Accuracy and other threshold diagnostics
#'
#' @description Each function applies a cutoff in the same way as
#'   \code{\link{confusionMatrix}} and returns one number. By default a score equal
#'   to the cutoff predicts the non-event.
#' @inheritParams confusionMatrix
#' @details In these formulas TP, FP, FN and TN are the four counts from the
#'   confusion matrix, R is sensitivity and S is specificity.
#'   \describe{
#'     \item{accuracy}{(TP + TN) / (TP + FP + FN + TN)}
#'     \item{balancedAccuracy}{(R + S) / 2}
#'     \item{youdenJ}{R + S - 1}
#'     \item{fpr}{False positive rate, FP / (FP + TN)}
#'     \item{fnr}{False negative rate, FN / (FN + TP)}
#'     \item{jaccard}{TP / (TP + FP + FN)}
#'     \item{lrPlus}{Positive likelihood ratio, R / FPR}
#'     \item{lrMinus}{Negative likelihood ratio, FNR / S}
#'     \item{diagnosticOdds}{(TP * TN) / (FP * FN)}
#'   }
#' @return One number. If the denominator is zero, or there is nothing to score, the
#'   result is \code{NA_real_} with a warning. If only one class is present,
#'   accuracy can still be calculated, but balanced accuracy, Youden's J, the
#'   likelihood ratios and the diagnostic odds can't.
#' @examples
#' y <- c(0, 0, 0, 1, 1, 1, 1)
#' p <- c(.2, .5, .9, .3, .7, .8, .9)
#' accuracy(y, p)
#' balancedAccuracy(y, p, inclusive = TRUE)
#' diagnosticOdds(y, p)
#' @name threshold_diagnostics
NULL

#' @rdname threshold_diagnostics
#' @export
accuracy <- function(actual, predicted, cutoff = .5, ...,
                     event = NULL, na_rm = FALSE, weights = NULL,
                     inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("accuracy", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
balancedAccuracy <- function(actual, predicted, cutoff = .5, ...,
                             event = NULL, na_rm = FALSE, weights = NULL,
                             inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("balanced_accuracy", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
fpr <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("fpr", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
fnr <- function(actual, predicted, cutoff = .5, ...,
                event = NULL, na_rm = FALSE, weights = NULL,
                inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("fnr", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
youdenJ <- function(actual, predicted, cutoff = .5, ...,
                    event = NULL, na_rm = FALSE, weights = NULL,
                    inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("youden_j", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
jaccard <- function(actual, predicted, cutoff = .5, ...,
                    event = NULL, na_rm = FALSE, weights = NULL,
                    inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("jaccard", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
lrPlus <- function(actual, predicted, cutoff = .5, ...,
                   event = NULL, na_rm = FALSE, weights = NULL,
                   inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("lr_plus", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
lrMinus <- function(actual, predicted, cutoff = .5, ...,
                    event = NULL, na_rm = FALSE, weights = NULL,
                    inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("lr_minus", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}

#' @rdname threshold_diagnostics
#' @export
diagnosticOdds <- function(actual, predicted, cutoff = .5, ...,
                           event = NULL, na_rm = FALSE, weights = NULL,
                           inclusive = FALSE, direction = "higher", type = "score") {
  .check_dots(...)
  .decision("diagnostic_odds", actual, predicted, cutoff, event, na_rm, weights,
            inclusive, direction, type)
}
