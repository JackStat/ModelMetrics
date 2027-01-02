#' Binary threshold diagnostics
#'
#' @description Compute one diagnostic from the same weighted decisions as
#'   \code{\link{confusionMatrix}}. By default scores equal to the cutoff
#'   predict the non-event.
#' @inheritParams confusionMatrix
#' @details Let TP, FP, FN and TN be the four weighted counts, R sensitivity
#'   and S specificity. Accuracy is the fraction correct, balanced accuracy
#'   is (R + S) / 2 and Youden's J is R + S - 1. The false positive rate
#'   (FPR) is FP / (FP + TN) and the false negative rate (FNR) is FN / (FN + TP).
#'   Jaccard is TP / (TP + FP + FN). Positive and negative likelihood ratios
#'   are R / FPR and FNR / S. Diagnostic odds are (TP * TN) / (FP * FN).
#' @return A numeric scalar. An empty sample, zero total weight or a zero
#'   denominator gives \code{NA_real_} and one warning. Each statistic uses
#'   its own denominators, so accuracy can be defined for a single class.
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
