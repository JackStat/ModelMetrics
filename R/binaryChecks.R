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
    if (is.character(y)) .check_text_order(vocabulary)
    event <- vocabulary[2L]
  }
  if (length(vocabulary) == 2L && !event %in% vocabulary)
    stop("Unknown event for the binary labels")
  if (is.factor(y)) y <- as.character(y)
  as.integer(y == event)
}

# factor() sorts text by the locale, so the same labels could select a different
# event on another computer. Accept the default only if byte order agrees.
# Ignoring capitals as well rejects "Good" and "bad" in every locale.
.check_text_order <- function(labels) {
  lower <- chartr(paste(LETTERS, collapse = ""), paste(letters, collapse = ""), labels)
  if (!identical(labels, sort(labels, method = "radix")) || lower[1L] == lower[2L] ||
      !identical(lower, sort(lower, method = "radix")))
    stop("Supply event. The order of \"", labels[1L], "\" and \"", labels[2L],
         "\" can depend on the locale")
}
