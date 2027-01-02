# Test-only references for aligned, finite, binary data. Keep these independent
# of the package's input handling, sorting and native scoring code.
ranking_inputs <- function(y, x, w = NULL) {
  stopifnot(is.numeric(y) || is.logical(y), is.null(dim(y)), all(y %in% 0:1),
            is.numeric(x), is.null(dim(x)), length(x) == length(y), all(is.finite(x)))
  if (is.null(w)) w <- rep(1, length(y))
  stopifnot(is.numeric(w), is.null(dim(w)), length(w) == length(y),
            all(is.finite(w)), all(w >= 0), is.finite(sum(w)))
  keep <- w > 0
  list(y = y[keep] == 1, x = as.double(x[keep]), w = as.double(w[keep]))
}

# Enumerate event/non-event pairs directly. Normalizing separately keeps the
# product of two large finite weights from overflowing.
auc_pairs <- function(y, x, w = NULL) {
  d <- ranking_inputs(y, x, w)
  yes <- d$y
  event <- d$x[yes]
  other <- d$x[!yes]
  if (!length(event) || !length(other)) return(NA_real_)
  if (as.double(length(event)) * length(other) > 1e6)
    stop("Pair enumeration is limited to one million comparisons")
  credit <- outer(event, other, ">") + 0.5 * outer(event, other, "==")
  # The sum of half-integer credits is exact at this size.
  if (is.null(w)) return(sum(credit) / length(credit))
  p <- d$w[yes]
  q <- d$w[!yes]
  sum(credit * outer(p / sum(p), q / sum(q)))
}

# Mann-Whitney rank sum. For small integer weights the caller can explicitly
# replicate rows before invoking this unweighted reference.
auc_ranks <- function(y, x) {
  d <- ranking_inputs(y, x)
  events <- as.double(sum(d$y))
  others <- length(d$x) - events
  if (!events || !others) return(NA_real_)
  ranks <- rank(d$x, ties.method = "average")
  (sum(ranks[d$y]) - events * (events + 1) / 2) / (events * others)
}

# Descending ROC sweep. Break ties by original position, then expose only
# complete blocks. Equality is tested on the scores themselves, without
# rounding, formatting or subtracting potentially extreme values.
ranking_blocks <- function(y, x, w = NULL) {
  d <- ranking_inputs(y, x, w)
  i <- order(-d$x, seq_along(d$x), method = "shell")
  score <- d$x[i]
  end <- cumsum(rle(score)$lengths)
  data.frame(score = score[end], rows = end,
             tp = cumsum(d$w[i] * d$y[i])[end],
             fp = cumsum(d$w[i] * !d$y[i])[end])
}

auc_blocks <- function(y, x, w = NULL) {
  b <- ranking_blocks(y, x, w)
  last <- nrow(b)
  if (!last || !b$tp[last] || !b$fp[last]) return(NA_real_)
  tpr <- c(0, b$tp / b$tp[last])
  fpr <- c(0, b$fp / b$fp[last])
  sum(diff(fpr) * (tpr[-1L] + tpr[-length(tpr)]) / 2)
}
