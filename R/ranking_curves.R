#' ROC and precision-recall curves for binary scores
#'
#' @description Sweep complete score ties once to compare discrimination,
#'   separation and precision across thresholds. Supply vectors, including
#'   aligned predictions extracted from a fitted model.
#' @inheritParams auc
#' @param ... Reserved. Supply options by name.
#' @param fpr_range Two strictly increasing false positive rates in
#'   \eqn{[0,1]}. Defaults to the entire ROC curve.
#' @return A list with the following components.
#' \describe{
#'   \item{points}{A data frame with one starting row and one row per distinct
#'     positive-mass score. Columns are \code{threshold}, cumulative event
#'     and non-event mass (\code{tp}, \code{fp}), \code{fpr}, \code{tpr},
#'     \code{recall} (equal to TPR) and \code{precision}.}
#'   \item{auc, pauc, fpr_range}{The full ROC area, raw ROC area over the
#'     requested FPR interval and the interval itself. No standardization.}
#'   \item{ks, ks_signed, ks_threshold}{Largest absolute TPR minus FPR gap,
#'     the signed gap and threshold at the first maximum in sweep order.}
#'   \item{average_precision, pr_auc_trapezoid}{Recall-weighted precision
#'     after each block and the area joining successive PR points linearly.}
#'   \item{direction, n_input, n_retained, weight_sum, reason}{Score direction,
#'     input rows, rows after omission (including zero weights), total weight
#'     and an undefined-result code, or \code{NA_character_} on success.}
#' }
#' @details For \code{direction = "higher"}, the initial threshold is
#'   \code{Inf} and a row enters when its score is at least the threshold.
#'   For \code{"lower"}, start at \code{-Inf} and use scores at most the
#'   threshold. These inclusive points describe the state after a tie block.
#'   To reproduce one at a finite threshold use \code{inclusive = TRUE} in
#'   \code{\link{confusionMatrix}}. Zero-weight cases add no points.
#'
#'   ROC starts at (0, 0) and ends at (1, 1). Partial area uses linear
#'   interpolation at interval boundaries. Vertical steps add zero area.
#'   KS is \eqn{\max_i |TPR_i - FPR_i|}. A negative signed gap indicates
#'   that non-events have accumulated faster than events.
#'
#'   PR starts at recall zero and precision one by convention. It ends at
#'   recall one and the weighted event prevalence. With recall \eqn{R_i}
#'   and precision \eqn{P_i}, average precision is
#'   \eqn{\sum_i (R_i - R_{i-1}) P_i}. Trapezoidal PR area replaces
#'   \eqn{P_i} by \eqn{(P_i + P_{i-1})/2}. The two areas can differ.
#'   Larger ROC area and average precision indicate better ranking.
#'
#'   Both classes need positive mass. Otherwise the function warns once,
#'   returns empty points and missing summaries, and sets \code{reason} to
#'   \code{"empty"}, \code{"zero_weight"} or \code{"one_class"}.
#'   One serial sort takes \eqn{O(n \log n)} time and \eqn{O(n)} extra space.
#'   Use \code{\link{auc}} for the area alone.
#' @references Fawcett (2006), An introduction to ROC analysis.
#'   \href{https://doi.org/10.1016/j.patrec.2005.10.010}{10.1016/j.patrec.2005.10.010}.
#' @examples
#' z <- ranking_curves(c(1, 0, 1), c(.9, .5, .1))
#' z$points
#' z$average_precision  # (1 + 2/3) / 2 = 5/6
#' z$pr_auc_trapezoid   # 1/2 + (1/2 + 2/3) / 4 = 19/24
#' ranking_curves(c(0, 0, 1, 1), c(.1, .7, .6, .9),
#'                fpr_range = c(.25, .75))$pauc  # 3/8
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
    blocks <- .order_scores(d, direction == "lower", keep_counts = keep_counts)$blocks[[1L]]
  info <- list(direction = direction, n_input = length(actual), n_retained = d$n_retained,
               weight_sum = d$weight_sum, reason = reason)
  list(blocks = blocks, info = info)
}

# One ordering per group serves the score blocks and any fixed cutoffs.
.order_scores <- function(d, lower, cutoff = numeric(), inclusive = TRUE,
                          keep_blocks = TRUE, keep_counts = FALSE, rows = .group_rows(d)) {
  weights <- if (is.null(d$weights)) rep.int(1, length(d$actual)) else d$weights
  orient <- function(x) if (lower) -x else x
  raw <- threshold_counts_(as.integer(d$actual), orient(d$predicted), weights,
                           rows, orient(cutoff), inclusive, keep_blocks, keep_counts)
  blocks <- raw$blocks
  if (lower) blocks <- lapply(blocks, function(x) {
    x[, 1L] <- -x[, 1L]
    x
  })
  list(counts = raw$counts, blocks = blocks)
}

# Also accepts a single group's score, negative and positive columns from
# .threshold_sweep(..., keep_blocks = TRUE) without sorting again.
.curve_summary <- function(blocks, direction, fpr_range) {
  z <- curve_points_(blocks, fpr_range[1L], fpr_range[2L])
  thresholds <- c(if (direction == "lower") -Inf else Inf, blocks[, 1L])
  points <- data.frame(threshold = thresholds, tp = z$tp, fp = z$fp,
                       fpr = z$fpr, tpr = z$tpr, recall = z$tpr, precision = z$precision)
  list(points = points, auc = z$auc, pauc = z$pauc, ks = abs(z$ks_signed),
       ks_signed = z$ks_signed, ks_threshold = thresholds[z$ks_row],
       average_precision = z$average_precision, pr_auc_trapezoid = z$pr_auc_trapezoid)
}
