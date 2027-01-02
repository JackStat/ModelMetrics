#' Calibration by probability bin
#'
#' @description Compare forecast probabilities with observed event rates inside
#'   fixed bins. Also return the expected calibration error and the ratio of
#'   observed to expected events.
#' @param actual Binary outcomes, one per row.
#' @param predicted Probabilities of the event in [0, 1], one per row. For a
#'   fitted model, supply its predicted probabilities.
#' @param ... Reserved. Supply options by name.
#' @param bins Increasing bin edges that start at 0 and end at 1. The default
#'   gives ten equal bins.
#' @param event Event label. Defaults to 1, TRUE or the second factor level.
#'   For text labels it is the second in sorted order. Name the event if
#'   capitals or the locale could change that order, and for other numeric codes.
#' @param weights Optional finite nonnegative case weights, one per row.
#' @param na_rm If TRUE, omit rows with a missing outcome, probability or
#'   weight. The default raises an error.
#' @return A list with the bin table, two scalars and input diagnostics.
#' \describe{
#'   \item{bins}{One row per bin, including empty bins. \code{lower} and
#'     \code{upper} are its edges. \code{n} and \code{events} count
#'     positive-weight rows, \code{weight} is their total weight and
#'     \code{share} its fraction of all weight. \code{mean_predicted} and
#'     \code{event_rate} are weighted means, and \code{gap} is the event rate
#'     minus the mean forecast.}
#'   \item{ece}{Expected calibration error, \code{sum(share * abs(gap))} over
#'     the bins that hold cases.}
#'   \item{oe}{Observed-to-expected ratio, the weighted number of events
#'     divided by the weighted sum of the forecasts. Above 1, more events
#'     happened than were forecast.}
#'   \item{n_input, n_retained, weight_sum, reason}{Original and retained row
#'     counts, retained weight and an undefined result code, or
#'     \code{NA_character_} on success.}
#' }
#' @details Each bin includes its lower edge and excludes its upper edge. The
#'   last bin also includes 1. Edges are compared exactly, and
#'   \code{seq(0, 1, .1)[4]} is slightly above 0.3. Divide whole numbers, as in
#'   \code{0:10 / 10}, to get the edge you would type.
#'
#'   The bins do not depend on the data, so results from different samples or
#'   models can be compared bin by bin. ECE does depend on the edges. Use the
#'   same ones for every model. Errors of opposite sign within a bin
#'   cancel, and a model that gives everyone the average event rate has an ECE
#'   of zero. Read it beside a ranking metric and the \code{\link{brier}} score.
#'   The ratio uses no bins and can equal 1 while individual bins are far off.
#'
#'   Forecasts are never clipped. An empty bin has zero weight, missing
#'   means and no effect on ECE. Zero-weight rows count only in
#'   \code{n_retained}. One outcome class is enough.
#'
#'   Without any retained weight, the function warns once, returns \code{NA}
#'   scalars beside the empty bins and sets \code{reason} to \code{"empty"} or
#'   \code{"zero_weight"}. If every forecast is zero, only \code{oe} is undefined
#'   and \code{reason} is \code{"zero_denominator"}.
#' @seealso \code{\link{modelMetrics}} to report calibration by group and beside
#'   other metrics, and \code{\link{brier}} and \code{\link{logLoss}} for losses.
#' @section Formula:
#' \deqn{\mathrm{ECE} = \sum_{b} \frac{W_b}{W} \left| \bar y_b - \bar p_b \right| \qquad \mathrm{O/E} = \frac{\sum_i w_i y_i}{\sum_i w_i p_i}}{ECE = sum(share * |event_rate - mean_predicted|), O/E = sum(w y) / sum(w p)}
#'   Bin \eqn{b} holds the share \eqn{W_b / W}{share} of the weight, with event rate
#'   \eqn{\bar y_b}{event_rate} and mean forecast \eqn{\bar p_b}{mean_predicted}.
#' @references C. Guo, G. Pleiss, Y. Sun and K. Q. Weinberger (2017). On Calibration of Modern Neural
#'   Networks. Proceedings of Machine Learning Research 70, 1321-1330.
#'   \href{https://proceedings.mlr.press/v70/guo17a.html}{proceedings.mlr.press}.
#'
#'   A. H. Murphy (1973). A New Vector Partition of the Probability Score. Journal of Applied
#'   Meteorology 12, 595-600.
#'   \href{https://doi.org/10.1175/1520-0450(1973)012\%3C0595:ANVPOT\%3E2.0.CO\%3B2}{10.1175/1520-0450(1973)012<0595:ANVPOT>2.0.CO;2}.
#' @examples
#' y <- c(0, 1, 0, 1)
#' p <- c(.1, .3, .8, 1)
#' z <- calibration_table(y, p, bins = c(0, .5, 1))
#' z$bins  # both event rates are 0.5, against mean forecasts of 0.2 and 0.9
#' z$ece   # (0.3 + 0.4) / 2 = 0.35
#' z$oe    # 2 events / 2.2 expected = 0.909
#' @export
calibration_table <- function(actual, predicted, ..., bins = 0:10 / 10, event = NULL,
                              weights = NULL, na_rm = FALSE) {
  if (missing(predicted)) .need_predictions("calibration_table", actual)
  .check_dots(...)
  .check_bins(bins)
  d <- .metric_inputs(actual, predicted, "probability", weights, event = event, na_rm = na_rm)
  reason <- .row_reason(d)
  z <- .calibration(.arrange(d), bins)
  if (!is.na(reason)) {
    warning("Calibration undefined for ", reason, call. = FALSE)
  } else if (is.na(z$oe)) {
    reason <- "zero_denominator"
    warning("Observed-to-expected ratio undefined for zero_denominator", call. = FALSE)
  }
  c(z, list(n_input = length(actual), n_retained = d$n_retained, weight_sum = d$weight_sum,
            reason = reason))
}

.check_bins <- function(bins) {
  if (!.plain_numeric(bins) || length(bins) < 2L || any(!is.finite(bins)) ||
      bins[1L] != 0 || bins[length(bins)] != 1 || any(diff(bins) <= 0))
    stop("bins must contain increasing edges from 0 to 1, such as c(0, .5, 1)")
}

# One pass per group of arranged rows. The table stacks the bins of each group
# in order.
.calibration <- function(d, bins, table = TRUE, threads = 1L) {
  z <- calibration_bins_(d$actual, d$predicted, d$weights, d$ends, as.numeric(bins), table, threads)
  if (!table) return(z[c("ece", "oe")])
  size <- length(bins) - 1L
  groups <- length(d$ends)
  x <- z$bins
  z$bins <- data.frame(bin = rep.int(seq_len(size), groups),
                       lower = rep.int(as.numeric(bins[-(size + 1L)]), groups),
                       upper = rep.int(as.numeric(bins[-1L]), groups),
                       n = as.integer(x[, 1L]), events = as.integer(x[, 2L]), weight = x[, 3L],
                       share = x[, 4L], mean_predicted = x[, 5L], event_rate = x[, 6L],
                       gap = x[, 6L] - x[, 5L])
  z
}
