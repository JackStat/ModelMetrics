#' Accuracy and other threshold diagnostics
#'
#' @description Each function applies a cutoff in the same way as
#'   \code{\link{confusionMatrix}} and returns one number. By default a score equal
#'   to the cutoff predicts the non-event.
#' @inheritParams confusionMatrix
#' @section Formula:
#'   TP, FP, FN and TN are the four cells of the \code{\link{confusionMatrix}}, or their
#'   total weights. \eqn{R = \mathrm{TP}/(\mathrm{TP}+\mathrm{FN})}{R = TP/(TP + FN)} is
#'   the recall and \eqn{S = \mathrm{TN}/(\mathrm{TN}+\mathrm{FP})}{S = TN/(TN + FP)} is
#'   the specificity.
#'   \describe{
#'     \item{accuracy}{\eqn{(\mathrm{TP}+\mathrm{TN})/(\mathrm{TP}+\mathrm{FP}+\mathrm{FN}+\mathrm{TN})}{(TP + TN)/(TP + FP + FN + TN)},
#'       the share of correct decisions.}
#'     \item{balancedAccuracy}{\eqn{(R+S)/2}{(R + S)/2}}
#'     \item{youdenJ}{\eqn{R+S-1}{R + S - 1}}
#'     \item{fpr}{\eqn{\mathrm{FP}/(\mathrm{FP}+\mathrm{TN})}{FP/(FP + TN)}, the false positive rate.}
#'     \item{fnr}{\eqn{\mathrm{FN}/(\mathrm{FN}+\mathrm{TP})}{FN/(FN + TP)}, the false negative rate.}
#'     \item{jaccard}{\eqn{\mathrm{TP}/(\mathrm{TP}+\mathrm{FP}+\mathrm{FN})}{TP/(TP + FP + FN)}}
#'     \item{lrPlus}{\eqn{R/(1-S)}{R/(1 - S)}, the positive likelihood ratio.}
#'     \item{lrMinus}{\eqn{(1-R)/S}{(1 - R)/S}, the negative likelihood ratio.}
#'     \item{diagnosticOdds}{\eqn{(\mathrm{TP}\cdot\mathrm{TN})/(\mathrm{FP}\cdot\mathrm{FN})}{(TP * TN)/(FP * FN)}}
#'   }
#' @return One number. If the denominator is zero, or there is nothing to score, the
#'   result is \code{NA_real_} with a warning. If only one class is present,
#'   accuracy can still be calculated, but balanced accuracy, Youden's J, the
#'   likelihood ratios and the diagnostic odds can't.
#' @references W. J. Youden (1950). Index for rating diagnostic tests. Cancer 3, 32-35.
#'   \href{https://acsjournals.onlinelibrary.wiley.com/doi/10.1002/1097-0142\%281950\%293\%3A1\%3C32\%3A\%3AAID-CNCR2820030106\%3E3.0.CO\%3B2-3}{acsjournals.onlinelibrary.wiley.com}.
#'
#'   T. Fawcett (2006). An introduction to ROC analysis. Pattern Recognition Letters 27,
#'   861-874.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}.
#'
#'   D. G. Altman and J. M. Bland (1994). Diagnostic tests 1. Sensitivity and specificity. BMJ
#'   308, 1552. \href{https://doi.org/10.1136/bmj.308.6943.1552}{10.1136/bmj.308.6943.1552}.
#' @seealso \code{\link{confusionMatrix}}, \code{\link{recall}}, \code{\link{tnr}} and \code{\link{modelMetrics}}.
#' @examples
#' y <- c(0, 0, 0, 1, 1, 1, 1)
#' p <- c(.2, .5, .9, .3, .7, .8, .9)
#' confusionMatrix(y, p)     # TN 2, FN 1, FP 1, TP 3
#' accuracy(y, p)            # 5/7
#' balancedAccuracy(y, p)    # (3/4 + 2/3) / 2 = 17/24
#' diagnosticOdds(y, p)      # (3 * 2) / (1 * 1) = 6
#' # A score of 0.5 is flagged too, which adds a false positive
#' balancedAccuracy(y, p, inclusive = TRUE)  # (3/4 + 1/3) / 2 = 13/24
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
