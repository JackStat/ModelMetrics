# Brute force, one independent decision per observation and cutoff.
direct_counts <- function(y, x, cut, w, inclusive = FALSE, lower = FALSE) {
  yes <- if (lower) x < cut else x > cut
  if (inclusive) yes <- yes | x == cut
  c(tp = sum(w[yes & y == 1]), fp = sum(w[yes & y == 0]),
    fn = sum(w[!yes & y == 1]), tn = sum(w[!yes & y == 0]))
}

direct_stats <- function(cell) {
  tp <- cell[[1L]]
  fp <- cell[[2L]]
  fn <- cell[[3L]]
  tn <- cell[[4L]]
  div <- function(x, y) if (is.na(y) || y == 0) NA_real_ else x / y
  n <- sum(cell)
  r <- div(tp, tp + fn)
  s <- div(tn, tn + fp)
  chance <- (tp + fp) * (tp + fn) + (tn + fn) * (tn + fp)
  c(sensitivity = r, specificity = s, precision = div(tp, tp + fp),
    npv = div(tn, tn + fn), accuracy = div(tp + tn, n), ce = div(fp + fn, n),
    f1 = div(2 * tp, 2 * tp + fp + fn),
    kappa = div((tp + tn) * n - chance, n^2 - chance),
    balanced_accuracy = mean(c(r, s)), youden_j = r + s - 1,
    fpr = 1 - s, fnr = 1 - r, jaccard = div(tp, tp + fp + fn),
    lr_plus = div(r, 1 - s), lr_minus = div(1 - r, s),
    diagnostic_odds = div(tp * tn, fp * fn),
    mcc = div(tp * tn - fp * fn, sqrt((tp + fp) * (tp + fn) * (tn + fp) * (tn + fn))))
}

direct_table <- function(y, x, cuts, w = rep(1, length(y)), inclusive = FALSE, lower = FALSE) {
  t(vapply(cuts, function(cut) {
    cells <- direct_counts(y, x, cut, w, inclusive, lower)
    c(cells, direct_stats(cells))
  }, numeric(21)))
}
