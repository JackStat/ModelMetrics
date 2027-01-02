# Resolve the vocabulary and row mask once for every cutoff and group.
.threshold_sweep <- function(truth, score, cutoff, weights = NULL, group = NULL,
                             inclusive = FALSE, na_rm = FALSE, direction = "higher",
                             keep_blocks = FALSE, event = NULL, type = "score") {
  if (!.flag(inclusive) || !.flag(keep_blocks))
    stop("inclusive and keep_blocks must be single logical values")
  if (!identical(type, "score") && !identical(type, "probability"))
    stop("type must be score or probability")
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  if (!.plain_numeric(cutoff) || !length(cutoff) || any(!is.finite(cutoff)))
    stop("cutoff must be a nonempty vector of finite values")
  if (type == "probability" && (direction == "lower" || any(cutoff < 0 | cutoff > 1)))
    stop("Probability cutoffs require higher direction and values in [0,1]")
  d <- .metric_inputs(truth, score, type, weights, group, event, na_rm)
  keys <- d$keys
  ng <- nrow(keys)
  keep <- which(d$keep)
  if (is.null(group)) {
    rows <- list(keep)
    sizes <- length(truth)
  } else {
    rows <- split(keep, structure(d$id[keep], levels = as.character(seq_len(ng)), class = "factor"))
    sizes <- tabulate(d$id, nbins = ng)
  }
  if (is.null(weights)) weights <- rep.int(1, length(truth))
  lower <- direction == "lower"
  raw <- threshold_counts_(as.integer(d$actual), if (lower) -score else score, weights, rows,
                           if (lower) -cutoff else cutoff, inclusive, keep_blocks)
  counts <- raw$counts
  colnames(counts) <- c("tp", "fp", "fn", "tn")
  weight_sum <- d$weight_sum
  info <- data.frame(n_input = sizes, n_retained = d$n_retained,
                     n_dropped = sizes - d$n_retained, weight_sum = weight_sum,
                     score_sorts = raw$sorts, row.names = NULL)
  index <- rep(seq_len(ng), each = length(cutoff))
  stats <- .threshold_measures(as.data.frame(counts))
  table <- data.frame(group_id = index, cutoff = rep(cutoff, ng), counts, stats,
                      row.names = NULL)
  undefined <- which(is.na(as.matrix(stats)), arr.ind = TRUE)
  i <- undefined[, 1L]
  g <- index[i]
  single <- counts[i, 1L] + counts[i, 3L] == 0 | counts[i, 2L] + counts[i, 4L] == 0
  reason <- rep("zero_denominator", length(i))
  reason[single] <- "one_class"
  reason[weight_sum[g] == 0] <- "zero_weight"
  reason[info$n_retained[g] == 0] <- "empty"
  diagnostics <- data.frame(row = i, metric = names(stats)[undefined[, 2L]],
                            reason = reason, stringsAsFactors = FALSE, row.names = NULL)
  blocks <- lapply(raw$blocks, function(x) {
    if (lower) x[, 1L] <- -x[, 1L]
    colnames(x) <- c("score", "negative", "positive")
    x
  })
  list(keys = keys, groups = info, missing_keys = sum(is.na(d$id)), thresholds = table,
       diagnostics = diagnostics, blocks = blocks)
}

.threshold_measures <- function(counts) {
  ratio <- function(x, y) {
    y[y == 0] <- NA_real_
    x / y
  }
  # Ratios are scale invariant. Scale first to avoid overflowing products.
  s <- do.call(pmax, counts)
  s[s == 0] <- 1
  a <- counts$tp / s
  b <- counts$fp / s
  c <- counts$fn / s
  d <- counts$tn / s
  total <- a + b + c + d
  recall <- ratio(a, a + c)
  specificity <- ratio(d, b + d)
  fpr <- ratio(b, b + d)
  fnr <- ratio(c, a + c)
  # A tiny positive margin can occur twice. Multiplying before taking
  # square roots would turn a valid MCC denominator into zero.
  mcc_denom <- sqrt(a + b) * sqrt(a + c) * sqrt(d + b) * sqrt(d + c)
  data.frame(sensitivity = recall, specificity = specificity,
             precision = ratio(a, a + b), npv = ratio(d, c + d),
             accuracy = ratio(a + d, total), ce = ratio(b + c, total),
             f1 = ratio(2 * a, 2 * a + b + c),
             kappa = ratio(2 * (a * d - b * c), (a + b) * (b + d) + (a + c) * (c + d)),
             balanced_accuracy = (recall + specificity) / 2,
             youden_j = recall + specificity - 1, fpr = fpr, fnr = fnr,
             jaccard = ratio(a, a + b + c), lr_plus = ratio(recall, fpr),
             lr_minus = ratio(fnr, specificity), diagnostic_odds = ratio(a * d, b * c),
             mcc = ratio(a * d - b * c, mcc_denom))
}
