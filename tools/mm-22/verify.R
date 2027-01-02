# Run from the root after building and installing the source archive.
lib <- normalizePath("artifacts/library", mustWork = TRUE)
library(ModelMetrics, lib.loc = lib, warn.conflicts = FALSE)
stopifnot(normalizePath(find.package("ModelMetrics")) == file.path(lib, "ModelMetrics"))
same <- function(a, b, tol = 1e-12)
  stopifnot(identical(unname(is.na(a)), unname(is.na(b))),
            isTRUE(all.equal(unname(a[!is.na(a)]), unname(b[!is.na(b)]), tolerance = tol)))

fixtures <- jsonlite::read_json("tools/mm-02/fixtures.json")
names(fixtures) <- vapply(fixtures, function(f) f$id, "")
f <- fixtures$bins
y <- unlist(f$input$y)
p <- unlist(f$input$x)
edges <- unlist(f$input$bins)
one <- calibration_table(y, p, bins = edges)
both <- modelMetrics(y, p, c("ece", "oe"), type = "probability", bins = edges, details = "calibration")
for (z in list(one, both$summary)) same(c(z$ece, z$oe), c(f$expected$ece, f$expected$oe))
stopifnot(identical(one$bins, both$details$calibration))
same(one$bins$mean_predicted, c(.2, .9))
same(one$bins$event_rate, c(.5, .5))
cat("bins: ECE", one$ece, "and O/E 10/11 from both calls\n")

# Reference: cut() assigns the bins, then plain sums over rows.
reference <- function(y, p, w, edges) {
  keep <- w > 0
  bin <- cut(p[keep], edges, right = FALSE, include.lowest = TRUE, labels = FALSE)
  add <- function(v) vapply(seq_len(length(edges) - 1L), function(b) sum(v[bin == b]), 0)
  mass <- add(w[keep])
  expected <- add((w * p)[keep])
  observed <- add((w * y)[keep])
  total <- sum(mass)
  ratio <- function(a, b) a / ifelse(b > 0, b, NA_real_)
  list(table = cbind(n = add(rep(1, sum(keep))), events = add(y[keep]), weight = mass,
                     share = ratio(mass, total), mean_predicted = ratio(expected, mass),
                     event_rate = ratio(observed, mass), gap = ratio(observed - expected, mass)),
       ece = if (total > 0) sum(abs(observed - expected)) / total else NA_real_,
       oe = ratio(sum(observed), sum(expected)))
}
set.seed(2202)
counts <- c(groups = 0, bins = 0, empty = 0, edge = 0, undefined = 0)
for (trial in 1:200) {
  n <- sample(8:80, 1)
  # Small binary fractions make many forecasts land exactly on an edge.
  edges <- c(0, sort(sample(1:15 / 16, sample(0:6, 1))), 1)
  y <- sample(c(0, 1, NA), n, TRUE, c(6, 4, .5))
  p <- sample(c(0:16 / 16, runif(4), NA), n, TRUE)
  if (trial %% 10 == 0) p[!is.na(p)] <- 0
  w <- sample(c(0, .5, 1, 4, NA), n, TRUE, c(1, 2, 4, 1, .3))
  key <- data.frame(a = sample(c("u", "v", "w", NA), n, TRUE, c(4, 2, .3, .3)), stringsAsFactors = FALSE)
  z <- modelMetrics(y, p, c("oe", "ece"), type = "probability", weights = w, na_rm = TRUE, bins = edges,
                    group_by = key, details = c("calibration", "overall"))
  keep <- !is.na(y) & !is.na(p) & !is.na(w) & !is.na(key$a)
  order <- unique(key$a[!is.na(key$a)])
  stopifnot(identical(z$summary$a, order))
  check <- function(i, got, table, reason) {
    want <- reference(y[i], p[i], w[i], edges)
    same(c(got$ece, got$oe), c(want$ece, want$oe))
    if (!is.null(table)) same(as.matrix(table[colnames(want$table)]), want$table)
    expected <- if (!any(i)) "empty" else if (!any(w[i] > 0)) "zero_weight" else "zero_denominator"
    stopifnot(all(reason == expected), length(reason) == is.na(want$ece) + is.na(want$oe))
  }
  gap <- z$diagnostics$undefined
  for (g in seq_along(order)) {
    i <- keep & key$a %in% order[g]
    table <- z$details$calibration[z$details$calibration$a == order[g], ]
    check(i, z$summary[g, ], table, gap$reason[gap$table == "summary" & gap$row == g])
    alone <- suppressWarnings(calibration_table(y[i], p[i], bins = edges, weights = w[i]))
    stopifnot(isTRUE(all.equal(alone$bins, table[-1L], check.attributes = FALSE)))
    counts <- counts + c(1, nrow(table), sum(table$n == 0), sum(p[i & w > 0] %in% edges), 0)
  }
  check(keep, z$details$overall[1, ], NULL, gap$reason[gap$table == "overall" & gap$row == 1])
  counts[["undefined"]] <- counts[["undefined"]] + nrow(gap)
}
cat("200 grouped requests matched direct sums in", counts[["bins"]], "bins across", counts[["groups"]], "groups\n")
cat(counts[["empty"]], "bins were empty and", counts[["edge"]], "forecasts sat exactly on an edge\n")
cat(counts[["undefined"]], "undefined values each had one correct reason\n")

# Groups, rankings, losses, decisions and calibration in one report. Each
# value must equal the separate function on the rows of its group.
n <- 400
key <- data.frame(vintage = rep(c("2024Q1", "2024Q2"), each = n / 2), channel = rep(c("web", "branch"), n / 2),
                  stringsAsFactors = FALSE)
p <- round(runif(n), 2)
y <- rbinom(n, 1, p^ifelse(key$vintage == "2024Q2", 2, 1))
w <- sample(c(.5, 1, 2), n, TRUE)
z <- modelMetrics(y, p, c("auc", "brier", "recall", "ece", "oe"), type = "probability", weights = w, cutoff = .4,
                  group_by = key, details = c("calibration", "curves", "overall"), thresholds = c(.2, .8))
for (g in 1:4) {
  i <- key$vintage == z$summary$vintage[g] & key$channel == z$summary$channel[g]
  cal <- calibration_table(y[i], p[i], weights = w[i])
  same(unlist(z$summary[g, c("auc", "brier", "recall", "ece", "oe")]),
       c(auc(y[i], p[i], weights = w[i]), brier(y[i], p[i], weights = w[i]),
         recall(y[i], p[i], cutoff = .4, weights = w[i]), cal$ece, cal$oe))
}
pooled <- calibration_table(y, p, weights = w)
same(unlist(z$details$overall[1, c("ece", "oe")]), c(pooled$ece, pooled$oe))
stopifnot(nrow(z$details$calibration) == 40L, nrow(z$diagnostics$undefined) == 0L)
cat("one report with groups, calibration, curves and cutoffs matched every separate function\n")
