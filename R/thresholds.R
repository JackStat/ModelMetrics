# Internal input for the combined evaluator. The caller resolves the event
# globally and supplies binary indicators and scores on the selected scale.
.threshold_sweep <- function(truth, score, cutoff, weights = NULL, group = NULL,
                             inclusive = FALSE, na_rm = FALSE, direction = "higher",
                             keep_blocks = FALSE) {
  flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
  if (!flag(inclusive) || !flag(na_rm) || !flag(keep_blocks))
    stop("inclusive, na_rm and keep_blocks must be single logical values")
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  vector_ok <- function(x) is.numeric(x) && is.null(dim(x))
  if (!vector_ok(cutoff) || !length(cutoff) || any(!is.finite(cutoff)))
    stop("cutoff must be a nonempty vector of finite values")
  n <- length(truth)
  unit_weights <- is.null(weights)
  if (unit_weights) weights <- rep.int(1, n)
  if (!(is.logical(truth) || is.numeric(truth)) || !is.null(dim(truth)) ||
      !vector_ok(score) || !vector_ok(weights) || length(score) != n || length(weights) != n)
    stop("truth, score and weights must be aligned vectors")
  if (any(!is.na(truth) & !truth %in% 0:1)) stop("truth must be encoded as 0 or 1")
  if (any(is.infinite(score))) stop("score must be finite")
  if (!unit_weights && (any(is.infinite(weights)) || any(weights < 0, na.rm = TRUE)))
    stop("weights must be finite and nonnegative")

  missing_rows <- function(x, field) {
    if (!anyNA(x)) return(FALSE)
    bad <- is.na(x)
    if (!na_rm) stop("Missing ", field, " at row ", which(bad)[1L])
    bad
  }
  omit <- missing_rows(truth, "truth") | missing_rows(score, "score")
  if (!unit_weights) omit <- omit | missing_rows(weights, "weights")
  if (is.null(group)) {
    id <- rep.int(1L, n)
    keys <- data.frame(row.names = 1L)
  } else {
    if (!is.data.frame(group) || !ncol(group) || nrow(group) != n ||
        !all(vapply(group, function(x) is.atomic(x) && is.null(dim(x)), logical(1))))
      stop("group must be a row-aligned data frame of atomic keys")
    # Encode each key separately so delimiters and rounded numeric strings
    # cannot merge distinct combinations. Keep keys even if all scores failed.
    absent <- rep.int(FALSE, n)
    key <- numeric(n)
    capacity <- 1
    for (j in seq_along(group)) {
      x <- group[[j]]
      absent <- absent | missing_rows(x, names(group)[j])
      values <- unique(x)
      if (length(values) < 2L) next
      radix <- length(values)
      code <- match(x, values) - 1
      # Keep the composite key exact even for many high-cardinality fields.
      if (capacity * radix > 2^53) {
        pairs <- paste(match(key, unique(key)), code)
        key <- match(pairs, unique(pairs)) - 1
        capacity <- n
      } else {
        key <- key * radix + code
        capacity <- capacity * radix
      }
    }
    key[absent] <- NA_real_
    first <- !absent & !duplicated(key)
    keys <- group[first, , drop = FALSE]
    id <- match(key, key[first])
  }
  ng <- nrow(keys)
  keep <- if (identical(omit, FALSE) && !anyNA(id)) seq_len(n) else which(!omit & !is.na(id))
  rows <- split(keep, structure(id[keep], levels = as.character(seq_len(ng)), class = "factor"))
  lower <- direction == "lower"
  raw <- threshold_counts_(as.integer(truth), if (lower) -score else score, weights, rows,
                           if (lower) -cutoff else cutoff, inclusive, keep_blocks)
  counts <- raw$counts
  colnames(counts) <- c("tp", "fp", "fn", "tn")
  weight_sum <- if (unit_weights) as.double(lengths(rows)) else
    vapply(rows, function(i) sum(weights[i]), numeric(1))
  if (any(!is.finite(weight_sum))) stop("Group weight sum overflow")
  info <- data.frame(n_input = tabulate(id, nbins = ng), n_retained = lengths(rows),
                     weight_sum = weight_sum, score_sorts = raw$sorts, row.names = NULL)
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
  list(keys = keys, groups = info, missing_keys = sum(is.na(id)), thresholds = table,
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
