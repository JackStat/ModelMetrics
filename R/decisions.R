# All fixed-cutoff calls accumulate during validation, including grouped calls.
.check_decision <- function(cutoff, inclusive, direction, type) {
  if (!.flag(inclusive)) stop("inclusive must be a single logical value")
  .check_type(type)
  if (!identical(direction, "higher") && !identical(direction, "lower"))
    stop("direction must be higher or lower")
  if (!.plain_numeric(cutoff) || !length(cutoff) || any(!is.finite(cutoff)))
    stop("cutoff must be a nonempty vector of finite values")
  if (type == "probability" && (direction == "lower" || any(cutoff < 0 | cutoff > 1)))
    stop("Probability cutoffs require higher direction and values in [0,1]")
}

.decision <- function(metric, actual, predicted, cutoff, event, na_rm, weights,
                      inclusive, direction, type, beta = 1, use_names = FALSE) {
  .check_decision(cutoff, inclusive, direction, type)
  if (length(cutoff) != 1L) stop("Supply one cutoff")
  .check_beta(beta)
  if (!.flag(use_names)) stop("use_names must be logical")
  d <- .metric_inputs(actual, predicted, type, weights, event = event, na_rm = na_rm,
                      cutoff = cutoff, inclusive = inclusive, lower = direction == "lower")
  x <- d$cells
  if (metric == "matrix") return(.cell_matrix(x, use_names))
  if (.undefined_input(d)) return(NA_real_)
  value <- .cell_metric(metric, x[1L], x[2L], x[3L], x[4L], beta)
  if (is.na(value)) {
    reason <- if (!d$positive || !d$negative) "one_class" else "zero_denominator"
    warning(if (metric == "f1") "F-score" else metric, " undefined for ", reason, call. = FALSE)
    return(NA_real_)
  }
  value
}

.check_type <- function(type) {
  if (!identical(type, "score") && !identical(type, "probability"))
    stop("type must be score or probability")
}

.check_beta <- function(beta) {
  if (!.plain_numeric(beta) || length(beta) != 1L || !is.finite(beta) || beta <= 0)
    stop("beta must be one finite positive number")
}

# Cells arrive as TP, FP, FN, TN. Predictions go in rows, non-event first.
.cell_matrix <- function(cells, use_names) {
  labels <- if (use_names) list(c("predicted_0", "predicted_1"), c("actual_0", "actual_1"))
  matrix(cells[c(4L, 2L, 3L, 1L)], 2L, dimnames = labels)
}

.ratio <- function(x, y) {
  y[y == 0] <- NA_real_
  x / y
}

# Shared by scalars and sweeps. Only the selected expression is evaluated.
.cell_metric <- function(metric, tp, fp, fn, tn, beta = 1) {
  switch(metric,
    accuracy = .ratio(tp + tn, tp + fp + fn + tn),
    balanced_accuracy = (.ratio(tp, tp + fn) + .ratio(tn, tn + fp)) / 2,
    youden_j = .ratio(tp, tp + fn) + .ratio(tn, tn + fp) - 1,
    fpr = .ratio(fp, fp + tn),
    fnr = .ratio(fn, fn + tp),
    jaccard = .ratio(tp, tp + fp + fn),
    lr_plus = .product_ratio(tp, fp + tn, fp, tp + fn),
    lr_minus = .product_ratio(fn, fp + tn, tn, tp + fn),
    diagnostic_odds = .product_ratio(tp, tn, fp, fn),
    precision = .ratio(tp, tp + fp),
    npv = .ratio(tn, tn + fn),
    sensitivity = .ratio(tp, tp + fn),
    specificity = .ratio(tn, tn + fp),
    ce = .ratio(fp + fn, tp + fp + fn + tn),
    f1 = {
      # Divide through by 1 + beta^2, avoiding overflow at either extreme.
      scale <- min(beta, 1 / beta)
      # Apply the smaller factor twice. Its square alone may round to zero.
      pen_fp <- if (beta > 1) scale * (scale * fp) else fp
      pen_fn <- if (beta > 1) fn else scale * (scale * fn)
      unit <- pmax(tp, pen_fp, pen_fn)
      unit[unit == 0] <- 1
      benefit <- (tp / unit) * (1 + scale^2)
      value <- .ratio(benefit, benefit + pen_fp / unit + pen_fn / unit)
      value[tp == 0 & (fp > 0 | fn > 0)] <- 0
      value
    },
    mcc = {
      # Factor the two products into conditional rates. This also handles
      # positive margins whose product would overflow or underflow.
      aligned <- sqrt(.ratio(tp, tp + fp)) * sqrt(.ratio(tp, tp + fn)) *
        sqrt(.ratio(tn, tn + fp)) * sqrt(.ratio(tn, tn + fn))
      crossed <- sqrt(.ratio(fp, tp + fp)) * sqrt(.ratio(fp, tn + fp)) *
        sqrt(.ratio(fn, tp + fn)) * sqrt(.ratio(fn, tn + fn))
      aligned - crossed
    },
    kappa = {
      # Cancel the common total before multiplication, scaling the larger
      # factor first so a small nonzero margin survives.
      # Bring subnormal totals into the normal range before cancellation.
      boost <- c(1, 2^512)[1L + (tp + fp + fn + tn < .Machine$double.xmin * 4)]
      tp <- tp * boost
      fp <- fp * boost
      fn <- fn * boost
      tn <- tn * boost
      total <- tp + fp + fn + tn
      product <- function(x, y) .ratio(pmax(x, y), total) * pmin(x, y)
      2 * .ratio(product(tp, tn) - product(fp, fn),
                 product(tp + fp, tn + fp) + product(tp + fn, tn + fn))
    })
}

# Pair the larger factors and the smaller factors before division. A direct
# product can underflow even when the final ratio is close to one.
.product_ratio <- function(a, b, c, d) {
  result <- .ratio(pmax(a, b), pmax(c, d)) * .ratio(pmin(a, b), pmin(c, d))
  # Fall back to log units if extreme weight ratios overflow or underflow
  # before cancellation. Keep zero counts and undefined cases exact.
  defined <- c > 0 & d > 0
  zero <- a == 0 | b == 0
  retry <- defined & !zero & (!is.finite(result) | result == 0)
  if (any(retry))
    result[retry] <- exp((log(a[retry]) - log(c[retry])) +
                         (log(b[retry]) - log(d[retry])))
  result[zero] <- 0
  result[!defined] <- NA_real_
  result
}
