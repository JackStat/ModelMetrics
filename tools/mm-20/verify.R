# Run from the root after building and installing the source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
same <- function(a, b, tol = 1e-12) stopifnot(isTRUE(all.equal(a, b, tolerance = tol)))

# Contract fixtures. Ask for every expected scalar in one call.
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")
fixtures <- Filter(function(f) is.null(f$input$family) && is.null(f$input$bins), fixtures)
public <- c(averagePrecision = "average_precision", prAucTrapezoid = "pr_auc_trapezoid")
cells <- list(tn = c(1, 1), fp = c(2, 1), fn = c(1, 2), tp = c(2, 2))
checked <- 0L
for (f in fixtures) {
  # The grouped targets belong to MM-21. The pooled value applies here.
  want <- f$expected[!names(f$expected) %in% c("auc_A", "auc_B")]
  want <- vapply(want, function(x) if (is.null(x)) NA_real_ else as.numeric(x), 0)
  count <- names(want) %in% names(cells)
  ask <- names(want)[!count]
  ask[ask %in% names(public)] <- public[ask[ask %in% names(public)]]
  args <- list(unlist(f$input$y), unlist(f$input$x), ask, details = if (any(count)) "confusion" else character())
  args$weights <- unlist(f$input$w)
  args$cutoff <- f$input$cutoff
  args$inclusive <- f$input$inclusive
  args$fpr_range <- unlist(f$input$interval)
  if (any(ask %in% c("brier", "logLoss"))) args$type <- "probability"
  z <- do.call(modelMetrics, args)
  same(unname(unlist(z$summary[ask])), unname(want[!count]))
  for (name in names(want)[count])
    same(z$details$confusion[cells[[name]][1], cells[[name]][2]], want[[name]])
  stopifnot(setequal(z$diagnostics$undefined$metric, ask[is.na(want[!count])]))
  checked <- checked + length(want)
}
cat(length(fixtures), "binary fixtures matched on", checked, "expected values\n")

# The MM-02 omission example without its group key. Rows 3 and 5 are
# incomplete and row 4 carries no weight.
y <- c(0, 1, 1, 0, 1, 1)
p <- c(.1, .8, NA, .2, .6, .7)
w <- c(1, 2, 3, 0, NA, 1)
z <- modelMetrics(y, p, c("brier", "auc"), weights = w, na_rm = TRUE, type = "probability")
same(z$summary, data.frame(n_input = 6, n_retained = 4, weight_sum = 4,
                           brier = (.01 + 2 * .04 + .09) / 4, auc = 1))
cat("joint omission kept one mask for the loss and the ranking\n")

# Independent references written against the raw rows. Decisions, pairs and
# curves use separate base R calculations, not the package helpers.
source("tests/testthat/helper-ranking.R")
source("tests/testthat/helper-thresholds.R")
internal <- c(accuracy = "accuracy", balancedAccuracy = "balanced_accuracy", ce = "ce",
              precision = "precision", ppv = "precision", npv = "npv", recall = "sensitivity",
              sensitivity = "sensitivity", tpr = "sensitivity", specificity = "specificity",
              tnr = "specificity", fpr = "fpr", fnr = "fnr", f1Score = "f1", mcc = "mcc",
              kappa = "kappa", youdenJ = "youden_j", jaccard = "jaccard", lrPlus = "lr_plus",
              lrMinus = "lr_minus", diagnosticOdds = "diagnostic_odds")
ranking <- c("auc", "gini", "somers_d", "ks", "average_precision")
set.seed(2001)
scalars <- rows <- gaps <- 0L
for (trial in 1:200) {
  n <- sample(4:50, 1)
  y <- sample(c(0, 1, NA), n, TRUE, c(6, 4, 1))
  p <- sample(c(0:20 / 20, NA), n, TRUE)
  w <- sample(c(0, .5, 1, 2, 7, NA), n, TRUE, c(1, 2, 4, 2, 1, .5))
  lower <- trial %% 4 == 0
  inclusive <- trial %% 3 == 0
  cuts <- sample(0:20 / 20, 4, TRUE)
  cut <- cuts[1]
  loss <- if (!lower) c("brier", "logLoss")
  ask <- sample(c(names(internal), ranking, loss))
  z <- modelMetrics(y, p, ask, weights = w, na_rm = TRUE, cutoff = cut, thresholds = cuts,
                    inclusive = inclusive, direction = if (lower) "lower" else "higher",
                    type = if (lower) "score" else "probability", details = c("confusion", "curves"))
  keep <- !is.na(y) & !is.na(p) & !is.na(w)
  a <- y[keep]
  b <- p[keep]
  m <- w[keep]
  stopifnot(identical(names(z$summary), c("n_input", "n_retained", "weight_sum", ask)),
            z$summary$n_input == n, z$summary$n_retained == sum(keep))
  same(z$summary$weight_sum, sum(m))
  table <- direct_table(a, b, cuts, m, inclusive, lower)
  want <- setNames(rep(NA_real_, length(ask)), ask)
  want[names(internal)] <- table[1, internal]
  up <- if (lower) -b else b
  want["auc"] <- auc_pairs(a, up, m)
  want[c("gini", "somers_d")] <- 2 * want["auc"] - 1
  if (!is.na(want["auc"])) {
    s <- ranking_blocks(a, up, m)
    tpr <- s$tp / max(s$tp)
    fpr <- s$fp / max(s$fp)
    want["ks"] <- max(abs(tpr - fpr))
    want["average_precision"] <- sum(diff(c(0, tpr)) * s$tp / (s$tp + s$fp))
    same(z$details$curves$tpr[-1], tpr)
    same(z$details$curves$fpr[-1], fpr)
  }
  if (!lower && sum(m) > 0) {
    q <- pmin(pmax(b, 1e-15), 1 - 1e-15)
    want["brier"] <- sum(m * (a - b)^2) / sum(m)
    want["logLoss"] <- -sum(m * ifelse(a == 1, log(q), log1p(-q))) / sum(m)
  }
  got <- unlist(z$summary[ask])
  stopifnot(identical(is.na(got), is.na(want)))
  same(got, want, 1e-10)
  same(unname(c(z$details$confusion)), unname(table[1, c("tn", "fp", "fn", "tp")]))
  sweep <- z$details$thresholds
  stopifnot(identical(sweep$cutoff, cuts))
  decisions <- intersect(ask, names(internal))
  expected <- table[, c("tp", "fp", "fn", "tn", internal[decisions])]
  observed <- as.matrix(sweep[-1])
  stopifnot(identical(unname(is.na(observed)), unname(is.na(expected))))
  same(unname(observed), unname(expected), 1e-10)
  # Every missing value has exactly one reason in the right place.
  holes <- z$diagnostics$undefined
  stopifnot(sum(holes$table == "summary") == sum(is.na(want)),
            sum(holes$table == "thresholds") == sum(is.na(expected)))
  reason <- if (!length(a)) "empty" else if (!sum(m)) "zero_weight" else
    if (length(unique(a[m > 0])) < 2L) "one_class" else "zero_denominator"
  stopifnot(all(holes$reason == reason))
  scalars <- scalars + length(ask)
  rows <- rows + length(cuts)
  gaps <- gaps + nrow(holes)
}
cat("200 mixed requests matched", scalars, "independent scalars and", rows, "threshold rows\n")
cat(gaps, "undefined values each had one correct reason\n")

# Multiclass. Start from the contract fixture in every column order.
fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
f <- fixtures[[which(vapply(fixtures, function(x) x$id == "named_classes", NA))]]
p <- do.call(rbind, lapply(f$input$x, unlist))
colnames(p) <- unlist(f$input$classes)
for (order in list(1:3, c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), 3:1)) {
  z <- modelMetrics(unlist(f$input$y), p[, order], c("mauc", "mlogLoss"), type = "probability")
  same(unlist(z$summary[4:5]), c(mauc = f$expected$mauc, mlogLoss = f$expected$mlogLoss))
}
cat("named_classes matched both metrics in six column orders\n")

# Work in label coordinates. Enumerate every pair and read each observed
# probability by name, without the package's class map or row mask.
set.seed(2003)
areas <- holes <- 0L
for (trial in 1:200) {
  k <- sample(2:6, 1)
  n <- sample(6:40, 1)
  labels <- paste0("class-", sample.int(50, k))
  absent <- if (trial %% 4 == 0) labels[1]
  y <- sample(c(setdiff(labels, absent), NA), n, TRUE, c(rep(5, k - length(absent)), 1))
  raw <- matrix(sample(1:5, n * k, TRUE), n, dimnames = list(NULL, sample(labels)))
  p <- raw / rowSums(raw)
  p[sample(length(p), 1)] <- NA
  w <- if (trial %% 3) sample(c(0, .5, 1, 2, 7, NA), n, TRUE, c(2, 2, 4, 2, 1, .5))
  if (trial %% 25 == 0) w <- rep(0, n)
  average <- sample(c("macro", "prevalence"), 1)
  z <- modelMetrics(factor(y, levels = labels), if (trial %% 2) p else as.data.frame(p, check.names = FALSE),
                    c("mlogLoss", "mauc"), type = "probability", weights = w, na_rm = TRUE,
                    average = average, details = "by_class")
  mass <- if (is.null(w)) rep(1, n) else w
  keep <- !is.na(y) & !is.na(mass) & !apply(is.na(p), 1, any)
  a <- y[keep]
  q <- p[keep, , drop = FALSE]
  m <- mass[keep]
  by_class <- vapply(labels, function(name) {
    yes <- which(a == name & m > 0)
    no <- which(a != name & m > 0)
    if (!length(yes) || !length(no)) return(NA_real_)
    credit <- outer(q[yes, name], q[no, name], ">") + outer(q[yes, name], q[no, name], "==") / 2
    sum(credit * outer(m[yes], m[no])) / (sum(m[yes]) * sum(m[no]))
  }, 0)
  share <- vapply(labels, function(name) sum(m[a == name]), 0)
  loss <- if (sum(m) > 0) -sum(m * log(mapply(function(i, name) q[i, name], seq_along(a), a))) / sum(m) else NA_real_
  want <- c(mlogLoss = loss, mauc = if (average == "macro") mean(by_class) else sum(share * by_class) / sum(share))
  stopifnot(identical(is.na(unlist(z$summary[4:5])), is.na(want)))
  same(unlist(z$summary[4:5]), ifelse(is.na(want), NA_real_, want))
  table <- z$details$by_class
  stopifnot(identical(table$class, labels),
            identical(table$n_retained, vapply(labels, function(name) sum(a == name), 0L, USE.NAMES = FALSE)),
            z$diagnostics$rows$n_dropped == sum(!keep))
  same(table$weight_sum, unname(share))
  same(table$auc, unname(by_class))
  gap <- z$diagnostics$undefined
  reason <- if (!length(a)) "empty" else if (!sum(m)) "zero_weight" else "one_class"
  stopifnot(all(gap$reason == reason), identical(gap$metric[gap$table == "summary"], names(want)[is.na(want)]),
            identical(gap$row[gap$table == "by_class"], unname(which(is.na(by_class)))))
  areas <- areas + k
  holes <- holes + nrow(gap)
}
cat("200 multiclass requests matched", areas, "direct pair areas and 400 summary values\n")
cat(holes, "undefined multiclass values each had one correct reason\n")
