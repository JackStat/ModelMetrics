# Resolve the vocabulary and row mask once for every cutoff and group.
.threshold_sweep <- function(truth, score, cutoff, weights = NULL, group = NULL,
                             inclusive = FALSE, na_rm = FALSE, direction = "higher",
                             keep_blocks = FALSE, event = NULL, type = "score",
                             keep_counts = FALSE) {
  if (!.flag(keep_blocks)) stop("keep_blocks must be a single logical value")
  if (!.flag(keep_counts) || (keep_counts && !keep_blocks))
    stop("keep_counts must be logical and requires keep_blocks")
  .check_decision(cutoff, inclusive, direction, type)
  stream <- length(cutoff) == 1L && !keep_blocks
  lower <- direction == "lower"
  d <- .metric_inputs(truth, score, type, weights, group, event, na_rm,
                      if (stream) cutoff else NA_real_, inclusive, lower)
  keys <- d$keys
  ng <- nrow(keys)
  sizes <- if (is.null(group)) length(truth) else tabulate(d$id, nbins = ng)
  if (stream) {
    raw <- list(counts = d$cells, sorts = integer(ng), blocks = list())
  } else {
    keep <- which(d$keep)
    rows <- if (is.null(group)) list(keep) else
      split(keep, structure(d$id[keep], levels = as.character(seq_len(ng)), class = "factor"))
    if (is.null(weights)) weights <- rep.int(1, length(truth))
    raw <- threshold_counts_(as.integer(d$actual), if (lower) -score else score, weights, rows,
                             if (lower) -cutoff else cutoff, inclusive, keep_blocks, keep_counts)
  }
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
    colnames(x) <- c("score", "negative", "positive", if (keep_counts) c("n", "events"))
    x
  })
  list(keys = keys, groups = info, missing_keys = sum(is.na(d$id)), thresholds = table,
       diagnostics = diagnostics, blocks = blocks)
}

.threshold_measures <- function(counts) {
  metric <- function(name) .cell_metric(name, counts$tp, counts$fp, counts$fn, counts$tn)
  # Ratios are scale invariant. Scale first to avoid overflowing products.
  s <- do.call(pmax, counts)
  s[s == 0] <- 1
  a <- counts$tp / s
  b <- counts$fp / s
  c <- counts$fn / s
  d <- counts$tn / s
  total <- a + b + c + d
  recall <- metric("sensitivity")
  specificity <- metric("specificity")
  fpr <- .ratio(counts$fp, counts$fp + counts$tn)
  fnr <- .ratio(counts$fn, counts$fn + counts$tp)
  data.frame(sensitivity = recall, specificity = specificity,
             precision = metric("precision"), npv = metric("npv"),
             accuracy = .ratio(a + d, total), ce = metric("ce"),
             f1 = metric("f1"), kappa = metric("kappa"),
             balanced_accuracy = (recall + specificity) / 2,
             youden_j = recall + specificity - 1, fpr = fpr, fnr = fnr,
             jaccard = .ratio(a, a + b + c), lr_plus = .ratio(recall, fpr),
             lr_minus = .ratio(fnr, specificity), diagnostic_odds = .ratio(a * d, b * c),
             mcc = metric("mcc"))
}
