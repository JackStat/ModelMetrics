#' Cumulative gains, capture and lift by score and decile
#'
#' @description Work down a list of cases from the highest score to the lowest and
#'   see what share of the cases, and what share of the events, you have covered at
#'   each point. Pass vectors of outcomes and scores.
#' @inheritParams ranking_curves
#' @return A list with two data frames and some information about the input.
#' \describe{
#'   \item{points}{One row for each distinct score, covering every case down to and
#'     including that score (\code{threshold}). \code{n} and \code{events} are
#'     counts of cases and events, and \code{weight} and \code{event_weight} are
#'     their total weights. \code{depth}, \code{capture}, \code{event_rate} and
#'     \code{lift} are defined below.}
#'   \item{deciles}{Ten rows, one for each tenth of the population. They have
#'     \code{decile}, \code{target_depth} and the columns from \code{points}.
#'     Columns starting with \code{band_} cover only the cases added since the
#'     previous decile. \code{band_depth} is their share of all cases and
#'     \code{band_capture} is their share of all events.}
#'   \item{direction, n_input, n_retained, weight_sum, reason}{The score direction,
#'     the number of rows before and after dropping missing values, the total
#'     weight, and a code that says why the result is undefined. \code{reason} is
#'     \code{NA_character_} if all went well.}
#' }
#' @details If the selected cases have total weight \eqn{w} out of \eqn{W}, and the
#'   events among them have weight \eqn{e} out of \eqn{E}, then
#'   \itemize{
#'     \item depth is \eqn{w/W}, the share of cases selected.
#'     \item capture is \eqn{e/E}, the share of events found, also called
#'       cumulative gain.
#'     \item the event rate is \eqn{e/w}.
#'     \item lift is \eqn{(e/w)/(E/W)}. A lift of two means the selected cases have
#'       twice the overall event rate.
#'   }
#'   Without weights, every case counts as one.
#'
#'   Cases with the same score are always selected together, so a decile can hold more
#'   than a tenth of the cases. Check \code{depth} or \code{n} for the number you
#'   would really have to review. A large group of ties, or one case with a large
#'   weight, can cover several deciles. The later ones then add no new cases, and
#'   their band rate and lift are missing. The last decile always includes everyone.
#'   A small tolerance, four times machine epsilon, stops rounding of the weights
#'   from pushing a case into the next decile.
#'
#'   Selection starts from the highest scores. Use \code{direction = "lower"} to
#'   start from the lowest. Rows with zero weight count toward \code{n_retained} but
#'   are never selected. If either class is missing or has zero weight, the function
#'   warns, returns empty tables and sets \code{reason} to \code{"empty"},
#'   \code{"zero_weight"} or \code{"one_class"}.
#'
#'   The scores are sorted once, which takes \eqn{O(n \log n)} time and \eqn{O(n)}
#'   extra memory.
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
