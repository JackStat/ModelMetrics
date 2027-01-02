#' Cumulative gains, capture and lift by score and decile
#'
#' @description Starting with the most event-like scores, measure how much
#'   of the population is selected and what fraction of events it contains.
#'   Supply vectors of outcomes and scores, including predictions from a fit.
#' @inheritParams ranking_curves
#' @return A list containing two data frames and input diagnostics.
#' \describe{
#'   \item{points}{One cumulative row per distinct positive-mass score.
#'     \code{threshold} includes the entire score group. \code{n} and
#'     \code{events} are unweighted counts of selected positive-weight rows
#'     and events. \code{weight} and \code{event_weight} give their masses.
#'     \code{depth}, \code{capture}, \code{event_rate} and \code{lift}
#'     describe the cumulative selection.}
#'   \item{deciles}{Ten rows with \code{decile}, \code{target_depth}, all
#'     cumulative columns from \code{points}, and the same measures with
#'     prefix \code{band_} for cases added since the previous target.
#'     \code{band_depth} and \code{band_capture} are shares of the whole
#'     population and all events, respectively.}
#'   \item{direction, n_input, n_retained, weight_sum, reason}{Score direction,
#'     original and retained row counts, retained weight and an undefined
#'     result code, or \code{NA_character_} on success.}
#' }
#' @details With the default direction, select scores greater than or equal
#'   to the threshold. Use \code{direction = "lower"} to select scores less
#'   than or equal to it. Each decile includes the complete score group that
#'   first reaches its target weighted population share. To allow for
#'   rounding when weights are rescaled, depths within four times machine
#'   epsilon relative to a target below 100% count as reaching it.
#'   A tie or a heavy case can cross several targets.
#'   Repeated thresholds then have zero new
#'   cases and missing band rate and lift. Use the realized \code{depth}
#'   to estimate workload. The last target always includes all cases.
#'
#'   For selected weight \eqn{w} and selected event weight \eqn{e} out of
#'   totals \eqn{W} and \eqn{E}, depth is \eqn{w/W}, cumulative gain
#'   (capture) is \eqn{e/E}, and the event rate is \eqn{e/w}. Lift is
#'   \eqn{(e/w)/(E/W)}. A lift of two means twice the population event rate.
#'   The same formulas apply to each band using only newly selected cases.
#'   The final cumulative capture and lift equal one.
#'
#'   Missing values raise an error unless \code{na_rm = TRUE}. Retained
#'   counts include zero-weight rows, which never enter the selection.
#'   Both classes need positive mass. Otherwise the function warns once,
#'   returns empty tables and sets \code{reason} to \code{"empty"},
#'   \code{"zero_weight"} or \code{"one_class"}.
#'   One serial sort takes \eqn{O(n \log n)} time and \eqn{O(n)} extra space.
#' @seealso \code{\link{ranking_curves}} for ROC and precision-recall points.
#' @examples
#' y <- c(0, 0, 0, 1, 1, 1, 1)
#' x <- c(.2, .5, .9, .3, .7, .8, .9)
#' z <- gains_table(y, x)
#' z$deciles[1:2, c("target_depth", "depth", "band_n")]  # both select 2/7
#' z$points$lift[3]  # (3/4) / (4/7) = 1.3125 at threshold 0.7
#' @export
gains_table <- function(actual, predicted, ..., event = NULL, weights = NULL,
                        na_rm = FALSE, direction = "higher") {
  .check_dots(...)
  d <- .ranking_data(actual, predicted, event, weights, na_rm, direction, keep_counts = TRUE)
  if (!is.na(d$info$reason))
    warning("Gains undefined for ", d$info$reason, call. = FALSE)
  c(.gains_summary(d$blocks), d$info)
}

# The same five columns can come from a grouped threshold sweep with
# keep_blocks and keep_counts both enabled. No second sort is needed.
.gains_summary <- function(blocks) {
  if (is.null(blocks)) {
    blocks <- matrix(numeric(), 0L, 5L)
    z <- list(points = matrix(numeric(), 0L, 6L), bands = matrix(numeric(), 0L, 6L),
              index = integer())
  } else {
    z <- gains_points_(blocks)
  }
  measures <- c("weight", "event_weight", "depth", "capture", "event_rate", "lift")
  colnames(z$points) <- measures
  colnames(z$bands) <- paste0("band_", measures)
  points <- data.frame(threshold = blocks[, 1L], n = cumsum(as.integer(blocks[, 4L])),
                       events = cumsum(as.integer(blocks[, 5L])), z$points, row.names = NULL)
  at <- points[z$index, , drop = FALSE]
  target <- seq_along(z$index)
  deciles <- data.frame(decile = target, target_depth = target / 10, at,
                        band_n = diff(c(0L, at$n)), band_events = diff(c(0L, at$events)),
                        z$bands, row.names = NULL)
  list(points = points, deciles = deciles)
}
