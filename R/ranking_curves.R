#' ROC and precision-recall curves
#'
#' @description Calculate the points on the ROC and precision-recall curves at every
#'   cutoff, along with the areas and other summaries. Pass vectors of outcomes and
#'   scores.
#' @inheritParams auc
#' @param ... Not used. Options after this must be named.
#' @param fpr_range The lowest and highest false positive rate to include in the
#'   partial area, both between 0 and 1. The default covers the whole curve.
#' @return A list.
#' \describe{
#'   \item{points}{A data frame with a starting row and then one row for each
#'     distinct score. It has the \code{threshold}, the number (or total weight) of
#'     events and non-events selected so far (\code{tp}, \code{fp}), \code{fpr},
#'     \code{tpr}, \code{recall}, which is the same as \code{tpr}, and
#'     \code{precision}.}
#'   \item{auc, pauc, fpr_range}{The area under the whole ROC curve, the area within
#'     \code{fpr_range}, and the range itself. The partial area isn't rescaled.}
#'   \item{ks, ks_signed, ks_threshold}{The Kolmogorov-Smirnov statistic, which is
#'     the largest gap between TPR and FPR. \code{ks_signed} keeps the sign of the
#'     gap, and \code{ks_threshold} is the first threshold that reaches it.}
#'   \item{average_precision, pr_auc_trapezoid}{Two ways to summarize the
#'     precision-recall curve, described below.}
#'   \item{direction, n_input, n_retained, weight_sum, reason}{The score direction,
#'     the number of rows before and after dropping missing values, the total
#'     weight, and a code that says why the result is undefined. \code{reason} is
#'     \code{NA_character_} if all went well.}
#' }
#' @details Each point counts every case with a score at or above its threshold, so
#'   tied scores are added together. The first threshold is \code{Inf}, where nothing
#'   is selected. With \code{direction = "lower"}, the first threshold is \code{-Inf}
#'   and each point counts scores at or below the threshold. To get the same counts
#'   from \code{\link{confusionMatrix}}, use \code{inclusive = TRUE}. Rows with zero
#'   weight don't add points.
#'
#'   The ROC curve runs from (0, 0) to (1, 1) in straight lines. If
#'   \code{fpr_range} starts or ends between two points, the curve is interpolated
#'   there. KS is \eqn{\max_i |TPR_i - FPR_i|}. If \code{ks_signed} is negative, the
#'   largest gap is at a point where FPR is above TPR.
#'
#'   The precision-recall curve starts at recall 0, where precision is set to 1 by
#'   convention, and ends at recall 1, where precision is the share of events in the
#'   data. With recall \eqn{R_i} and precision \eqn{P_i} at each point, average
#'   precision is \eqn{\sum_i (R_i - R_{i-1}) P_i}. The trapezoid version joins the
#'   points with straight lines, which replaces \eqn{P_i} by
#'   \eqn{(P_i + P_{i-1})/2}. The two can give different answers.
#'
#'   If either class is missing or has zero weight, the function warns, returns no
#'   points and missing summaries, and sets \code{reason} to \code{"empty"},
#'   \code{"zero_weight"} or \code{"one_class"}.
#'
#'   The scores are sorted once, which takes \eqn{O(n \log n)} time and \eqn{O(n)}
#'   extra memory. If you only need the area, \code{\link{auc}} is simpler.
#' @references Fawcett (2006), An introduction to ROC analysis.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}.
#' @examples
#' z <- ranking_curves(c(1, 0, 1), c(.9, .5, .1))
#' z$points
#' z$average_precision  # (1 + 2/3) / 2 = 5/6
#' z$pr_auc_trapezoid   # 1/2 + (1/2 + 2/3) / 4 = 19/24
#' ranking_curves(c(0, 0, 1, 1), c(.1, .7, .6, .9),
#'                fpr_range = c(.25, .75))$pauc  # 3/8
#' # With only ties, every summary takes its value for random scores.
#' ties <- ranking_curves(c(0, 0, 1, 1), rep(.35, 4))
#' unlist(ties[c("auc", "ks", "average_precision")])  # 0.5, 0, 0.5
#' @seealso \code{\link{auc}}, \code{\link{gains_table}} and \code{\link{modelMetrics}}.
#' @export
ranking_curves <- function(actual, predicted, ..., event = NULL, weights = NULL,
                           na_rm = FALSE, direction = "higher", fpr_range = c(0, 1)) {
  .check_dots(...)
  .check_fpr_range(fpr_range)
  d <- .ranking_data(actual, predicted, event, weights, na_rm, direction)
  if (is.na(d$info$reason)) {
    result <- .curve_summary(d$blocks, direction, fpr_range)
  } else {
    warning("Ranking curves undefined for ", d$info$reason, call. = FALSE)
    result <- .empty_curve()
  }
  c(result, list(fpr_range = as.numeric(fpr_range)), d$info)
}

.check_fpr_range <- function(fpr_range) {
  if (!.plain_numeric(fpr_range) || length(fpr_range) != 2L ||
      any(!is.finite(fpr_range)) || fpr_range[1L] < 0 || fpr_range[2L] > 1 ||
      fpr_range[1L] >= fpr_range[2L])
    stop("fpr_range must contain two increasing rates in [0, 1]")
}

.empty_curve <- function() {
  empty <- numeric()
  list(points = data.frame(threshold = empty, tp = empty, fp = empty,
                           fpr = empty, tpr = empty, recall = empty, precision = empty),
       auc = NA_real_, pauc = NA_real_, ks = NA_real_, ks_signed = NA_real_,
       ks_threshold = NA_real_, average_precision = NA_real_, pr_auc_trapezoid = NA_real_)
}

# Request only the score blocks and optional raw counts needed by the caller.
.ranking_data <- function(actual, predicted, event, weights, na_rm, direction,
                          keep_counts = FALSE) {
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  d <- .metric_inputs(actual, predicted, "score", weights, event = event, na_rm = na_rm)
  reason <- if (!d$n_retained) "empty" else if (!d$weight_sum) "zero_weight" else
    if (!d$positive || !d$negative) "one_class" else NA_character_
  blocks <- NULL
  if (is.na(reason))
    blocks <- .order_scores(.arrange(d), direction == "lower", keep_counts = keep_counts)$blocks[[1L]]
  info <- list(direction = direction, n_input = length(actual), n_retained = d$n_retained,
               weight_sum = d$weight_sum, reason = reason)
  list(blocks = blocks, info = info)
}

# One ordering per group of arranged rows serves the score blocks, any fixed
# cutoffs and, given a range, one row of curve results per group.
.order_scores <- function(d, lower, cutoff = numeric(), inclusive = TRUE, keep_blocks = TRUE,
                          keep_counts = FALSE, range = NULL, threads = 1L) {
  threshold_counts_(d$actual, d$predicted, d$weights, d$ends, cutoff, inclusive,
                    keep_blocks, keep_counts, lower, range, threads)
}

# Also accepts a single group's score, negative and positive columns from
# .threshold_sweep(..., keep_blocks = TRUE) without sorting again.
.curve_summary <- function(blocks, direction, fpr_range) {
  z <- curve_points_(blocks, fpr_range[1L], fpr_range[2L])
  start <- if (direction == "lower") -Inf else Inf
  list(points = .frame(list(threshold = c(start, blocks[, 1L]), tp = z$tp, fp = z$fp,
                            fpr = z$fpr, tpr = z$tpr, recall = z$tpr, precision = z$precision)),
       auc = z$auc, pauc = z$pauc, ks = abs(z$ks_signed), ks_signed = z$ks_signed,
       ks_threshold = if (z$ks_row == 1L) start else blocks[[z$ks_row - 1L, 1L]],
       average_precision = z$average_precision, pr_auc_trapezoid = z$pr_auc_trapezoid)
}
