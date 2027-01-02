# Normalize labels before partitioning. The selected event always denotes
# the supplied score column; changing event does not complement a probability.
.binary_truth <- function(y, event) {
  if (!.label_vector(y)) stop("actual must be a binary label vector")
  text <- is.factor(y) || is.character(y)
  if (!is.null(event)) {
    if (!.label_vector(event) || length(event) != 1L || is.na(event) ||
        text != (is.character(event) || is.factor(event)) ||
        (!text && !is.finite(event))) stop("Supply one event matching the label type")
    if (is.factor(event)) event <- as.character(event)
  }
  if (!text && is.null(event)) return(y) # Validate 0/1 in the shared scan.
  if (!text && any(is.infinite(y))) stop("actual must be finite")
  vocabulary <- if (is.factor(y)) levels(y) else if (is.character(y))
    levels(factor(y)) else if (is.logical(y)) c(FALSE, TRUE) else unique(y[!is.na(y)])
  if (length(vocabulary) > 2L || anyNA(vocabulary))
    stop("Expected binary labels with at most two nonmissing levels")
  if (is.null(event)) {
    if (length(vocabulary) != 2L) stop("Supply event for a singleton vocabulary")
    event <- vocabulary[2L]
  }
  if (length(vocabulary) == 2L && !event %in% vocabulary)
    stop("Unknown event for the binary labels")
  if (is.factor(y)) y <- as.character(y)
  as.integer(y == event)
}
